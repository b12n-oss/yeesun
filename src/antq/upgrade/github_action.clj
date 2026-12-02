(ns ^:no-doc antq.upgrade.github-action
  (:require
   [antq.constant.github-action :as const.gh-action]
   [antq.dep.github-action :as dep.gh-action]
   [antq.log :as log]
   [antq.upgrade :as upgrade]
   [antq.util.git :as u.git]
   [antq.util.jolt-pin :as u.jolt-pin]
   [antq.util.zip :as u.zip]
   [clojure.string :as str]
   [clojure.zip :as zip]
   [rewrite-indented.zip :as ri.zip])
  (:import
   (java.util.regex Pattern)))

(defn- update-action-version
  [new-version]
  (fn [using-line]
    (str/replace using-line #"@[^\s]+" (str "@" new-version))))

(defn- update-version-comment
  [new-version]
  (fn [using-line]
    (str/replace using-line #"(#\s*)\S+" (str "$1" new-version))))

(defn- latest-sha
  [{:keys [latest-version extra]}]
  (-> (u.git/tag-sha-by-ls-remote (:url extra) latest-version)
      (subs 0 (count (:sha extra)))))

(defn- current-ref
  [dep]
  (get-in dep [:extra :sha] (:version dep)))

(defn- update-uses-line
  [dep]
  (if (get-in dep [:extra :sha])
    (comp (update-version-comment (:latest-version dep))
          (update-action-version (latest-sha dep)))
    (update-action-version (:latest-version dep))))

(defn- update-value
  [new-value]
  (fn [line]
    (str/replace line #"([^:]+\s*:\s*['\"]?)[^\s'\"]+(['\"]?)"
                 (str "$1" new-value "$2"))))

(defn- action?
  [action-name & [version]]
  (let [version' (some-> version
                         (str/replace "." "\\."))
        re (re-pattern (if version'
                         (str "uses\\s*:\\s*" action-name "@" version')
                         (str "uses\\s*:\\s*" action-name)))]
    #(some? (re-seq re %))))

(defmulti upgrade-dep
  (fn [_loc version-checked-dep]
    (dep.gh-action/get-type version-checked-dep)))

(defmethod upgrade-dep :default
  [_ version-checked-dep]
  (throw (ex-info (format "%s: Not supported for GitHub action upgrade."
                          (:name version-checked-dep)) {})))

(defmethod upgrade-dep "uses"
  [loc version-checked-dep]
  (loop [loc loc]
    (if-let [loc (ri.zip/find-next-string loc (action? (:name version-checked-dep)
                                                       (current-ref version-checked-dep)))]
      (recur (cond-> loc
               (some? (ri.zip/find-ancestor-string loc #(= "steps:" %)))
               (ri.zip/update (update-uses-line version-checked-dep))

               :always
               (ri.zip/next)))
      (ri.zip/move-to-root loc))))

(defmethod upgrade-dep "DeLaGuardo/setup-clojure"
  [loc version-checked-dep]
  (let [target-re (condp = (:name version-checked-dep)
                    const.gh-action/setup-clojure-name #"cli\s*:"
                    const.gh-action/setup-leiningen-name #"lein\s*:"
                    const.gh-action/setup-boot-name #"boot\s*:"
                    const.gh-action/setup-babashka-name #"bb\s*:"
                    const.gh-action/setup-clj-kondo-name #"clj-kondo\s*:"
                    const.gh-action/setup-cljfmt-name #"cljfmt\s*:"
                    const.gh-action/setup-cljstyle-name #"cljstyle\s*:"
                    const.gh-action/setup-zprint-name #"zprint\s*:"
                    nil)]
    (if-not target-re
      (log/error (format "%s: Unexpected name for setup-clojure GitHub action"
                         (:name version-checked-dep)))
      (loop [loc loc]
        (if-let [loc (ri.zip/find-next-string loc #(re-seq target-re %))]
          (recur (cond-> loc
                   (some? (ri.zip/find-previous-string loc (action? "DeLaGuardo/setup-clojure")))
                   (ri.zip/update (update-value (:latest-version version-checked-dep)))

                   :always
                   (ri.zip/next)))
          (ri.zip/move-to-root loc))))))

(defmethod upgrade-dep "DeLaGuardo/setup-clj-kondo"
  [loc version-checked-dep]
  (loop [loc loc]
    (if-let [loc (ri.zip/find-next-string loc #(re-seq #"version\s*:" %))]
      (recur (cond-> loc
               (some? (ri.zip/find-previous-string loc (action? "DeLaGuardo/setup-clj-kondo")))
               (ri.zip/update (update-value (:latest-version version-checked-dep)))

               :always
               (ri.zip/next)))
      (ri.zip/move-to-root loc))))

;; True only when the nearest previous `uses:` line is a setup-jolt step.
(defn- setup-jolt-step?
  [loc]
  (when-let [uses-loc (ri.zip/find-previous-string loc #(re-seq #"uses\s*:" %))]
    ((action? const.gh-action/setup-jolt-type) (first (zip/node uses-loc)))))

;; True only when the direct parent line of `loc` is an `env:` line, so that matrix
;; entries, `with:` maps and the like are never rewritten.
(defn- env-child?
  [loc]
  (let [parent-line (some-> loc zip/up zip/up zip/up zip/node first)]
    (and (string? parent-line)
         (some? (re-seq #"^\s*env\s*:\s*(?:#.*)?$" parent-line)))))

(defn- rewrite-jolt-pins
  "Rewrites `current` to `new-pin` on every line found by `find-re` that passes `pin-line?`.
  Returns the root loc, or nil after logging an error when no line was rewritten.
  When no line holds `current` but a matching line already holds `new-pin`, that counts
  as done only for a duplicate dep (`::upgrade/duplicate?`), whose earlier identical dep
  did the rewrite. Otherwise a line already at `new-pin` says nothing about the pin
  this dep was detected from."
  [loc dep find-re pin-line?]
  (let [current (:version dep)
        new-pin (u.jolt-pin/format-pin current (:latest-version dep))
        rewritten? (atom false)
        already-done? (atom false)
        root (loop [loc loc]
               (if-let [loc (ri.zip/find-next-string loc #(re-seq find-re %))]
                 (let [line (zip/node loc)
                       pin? (pin-line? loc)
                       rewrite? (and pin? (u.jolt-pin/contains-literal? line current))]
                   (when (and pin? (u.jolt-pin/contains-literal? line new-pin))
                     (reset! already-done? true))
                   (when rewrite?
                     (reset! rewritten? true))
                   (recur (cond-> loc
                            rewrite?
                            (ri.zip/update #(u.jolt-pin/replace-literal % current new-pin))

                            :always
                            (ri.zip/next))))
                 (ri.zip/move-to-root loc)))]
    (if (or @rewritten? (and @already-done? (::upgrade/duplicate? dep)))
      root
      (log/error (format "%s: Could not rewrite the pin '%s' in %s. The form is not supported, so update it by hand."
                         (:name dep) current (:file dep))))))

(defmethod upgrade-dep "jlt-commons/setup-jolt"
  [loc version-checked-dep]
  (rewrite-jolt-pins loc version-checked-dep #"^\s*version\s*:" setup-jolt-step?))

(defmethod upgrade-dep "jolt-env-pin"
  [loc version-checked-dep]
  (let [key-re (re-pattern (str "^\\s*" (Pattern/quote (get-in version-checked-dep [:extra :env-key])) "\\s*:"))]
    (rewrite-jolt-pins loc version-checked-dep key-re env-child?)))

(defmethod upgrade-dep "DeLaGuardo/setup-graalvm"
  [loc version-checked-dep]
  (loop [loc loc]
    (if-let [loc (or (ri.zip/find-next-string loc #(re-seq #"graalvm\s*:" %))
                     (ri.zip/find-next-string loc #(re-seq #"graalvm-version\s*:" %)))]
      (recur (cond-> loc
               (some? (ri.zip/find-previous-string loc (action? "DeLaGuardo/setup-graalvm")))
               (ri.zip/update (update-value (:latest-version version-checked-dep)))

               :always
               (ri.zip/next)))
      (ri.zip/move-to-root loc))))

(defmethod upgrade-dep "0918nobita/setup-cljstyle"
  [loc version-checked-dep]
  (loop [loc loc]
    (if-let [loc (ri.zip/find-next-string loc #(re-seq #"cljstyle-version\s*:" %))]
      (recur (cond-> loc
               (some? (ri.zip/find-previous-string loc (action? "0918nobita/setup-cljstyle")))
               (ri.zip/update (update-value (:latest-version version-checked-dep)))

               :always
               (ri.zip/next)))
      (ri.zip/move-to-root loc))))

(defmethod upgrade/upgrader :github-action
  [version-checked-dep]
  (some-> (:file version-checked-dep)
          (u.zip/of-indented-file)
          (upgrade-dep version-checked-dep)
          (u.zip/root-indented-string)))
