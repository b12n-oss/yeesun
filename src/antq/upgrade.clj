(ns ^:no-doc antq.upgrade
  (:require
   [antq.constant.github-action :as const.gh-action]
   [antq.dep.github-action :as dep.gh-action]
   [antq.download :as download]
   [antq.log :as log]
   [antq.report :as report]
   [antq.util.exception :as u.ex]
   [antq.util.file :as u.file]
   [antq.util.report :as u.report]
   [clojure.string :as str]))

(defmulti upgrader
  (fn [version-checked-dep]
    (:project version-checked-dep)))

(defmethod upgrader :default
  [dep]
  (log/error
   (format "%s: Not supported yet."
           (name (:project dep)))))

(defn- confirm
  [dep force?]
  (cond
    (and (:latest-version dep)
         force?)
    true

    (:latest-version dep)
    (do (print (format "Do you want to upgrade %s '%s' to '%s' in %s (y/n): "
                       (:name dep)
                       (:version dep)
                       (:latest-version dep)
                       (u.file/text-friendly-path (:file dep))))
        (flush)
        (contains? #{'y 'Y 'yes 'Yes 'YES} (read)))

    :else
    false))

(defn- normalize-version
  [dep]
  (cond
    ;; For github-action workflows, upgrade to `v2` from `v1` in the latest version named `v2.3.4`
    ;; because `v1` does not contain any dots.
    (and (= :github-action (:project dep))
         (= :github-tag (:type dep))
         (some? (:version dep))
         (some? (:latest-version dep))
         (= "uses" (dep.gh-action/get-type dep))
         (not (str/includes? (str (:version dep)) ".")))
    (update dep :latest-version #(first (str/split % #"\.")))

    :else
    dep))

(defn- apply-cooldown
  "With `:cooldown`, upgrades to `:cooldown-version` instead of `:latest-version` (no upgrade
  when it is nil) and logs the newer version that is skipped, unless the reporter prints nothing."
  [{:as dep :keys [cooldown cooldown-version latest-version latest-released-at]} options]
  (if cooldown
    (do (when (and (not= cooldown-version latest-version)
                   (not= report/no-output-reporter (:reporter options)))
          (log/info (format "Skipped %s %s (%s, cooldown %s)"
                            (:name dep) latest-version
                            (if latest-released-at
                              (str (u.report/age latest-released-at) " old")
                              "no release date")
                            cooldown)))
        (assoc dep :latest-version cooldown-version))
    dep))

(defn jolt-upgradable?
  "True for the deps `--jolt` may change: Jolt pins in GitHub Actions workflows
  and tagged git deps."
  [dep]
  (boolean
   (case (:project dep)
     :github-action (and (= const.gh-action/jolt-name (:name dep))
                         (contains? #{const.gh-action/setup-jolt-type
                                      const.gh-action/jolt-env-pin-type}
                                    (dep.gh-action/get-type dep)))
     :clojure (= :git-tag-and-sha (:type dep))
     false)))

(defn- duplicate-key
  "What makes two deps the same occurrence of one pin, for `::duplicate?`."
  [dep]
  (select-keys dep [:project :file :name :type :version :latest-version :extra]))

(defn upgrade!
  "Return a map as follows.
  {true [upgraded-deps] false [non-upgraded deps]}
  An upgrader gets the dep with `::duplicate? true` when an identical dep was
  upgraded earlier in this run, so it may find its lines already rewritten."
  [deps options]
  (let [force? (or (:force options) false)
        download? (or (:download options) false)
        version-checked-deps (->> deps
                                  (map #(apply-cooldown % options))
                                  (filter (comp (complement u.ex/ex-timeout?)
                                                :latest-version))
                                  (map normalize-version))]
    (when (and (seq version-checked-deps)
               (not force?))
      ;; print a blank line before prompting user
      (println ""))

    (let [upgraded (volatile! #{})
          upgrade-result (group-by
                          (fn [dep]
                            (if (and (or (not (:jolt options))
                                         (jolt-upgradable? dep))
                                     (confirm dep force?))
                              (let [k (duplicate-key dep)
                                    dep' (cond-> dep
                                           (contains? @upgraded k) (assoc ::duplicate? true))]
                                (if-let [upgraded-content (upgrader dep')]
                                  (do (report/upgraded-dep dep options)
                                      (spit (:file dep) upgraded-content)
                                      (vswap! upgraded conj k)
                                      true)
                                  false))
                              false))
                          version-checked-deps)]
      (when download?
        (download/download! (get upgrade-result true)))
      upgrade-result)))
