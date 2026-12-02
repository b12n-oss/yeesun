(ns ^:no-doc antq.dep.github-action
  (:require
   [antq.constant.github-action :as const.gh-action]
   [antq.dep.github-action.jolt-env :as d.gha.jolt-env]
   [antq.dep.github-action.matrix :as d.gha.matrix]
   [antq.dep.github-action.third-party :as d.gha.third-party]
   [antq.dep.github-action.uses :as d.gha.uses]
   [antq.util.dep :as u.dep]
   [antq.util.file :as u.file]
   [clj-yaml.core :as yaml]
   [clojure.walk :as walk]))

(def ^:private detect-functions
  [d.gha.uses/detect
   d.gha.third-party/detect])

(defn- detect-deps
  [form]
  (reduce
   (fn [accm f]
     (concat accm (f form)))
   []
   detect-functions))

(defn- complete-dep
  [dep file-path file-content-str]
  (-> dep
      (d.gha.uses/with-version-comment file-content-str)
      (assoc :project :github-action
             :file file-path)))

(defn get-type
  [dep]
  (get-in dep [:extra const.gh-action/type-key]))

(defn- env-maps
  "The `env:` maps that count as Jolt pins: workflow, job and step level, and the
  steps of a composite action. Matrix entries, `with:` maps and the like do not."
  [parsed]
  (let [step-envs (fn [body] (keep :env (:steps body)))]
    (concat (keep :env [parsed])
            (mapcat (fn [[_ job]] (concat (keep :env [job]) (step-envs job)))
                    (:jobs parsed))
            (step-envs (:runs parsed)))))

(defn extract-deps
  [file-path file-content-str]
  (let [deps (atom [])
        parsed (yaml/parse-string file-content-str)]
    ;; workflow
    (doseq [[job-name job-body] (:jobs parsed)]
      (walk/prewalk (fn [form]
                      (when-let [deps* (seq (detect-deps form))]
                        (->> deps*
                             (d.gha.matrix/expand-matrix-value parsed job-name)
                             (swap! deps concat)))
                      form)
                    job-body))
    ;; workflow-level env
    (walk/prewalk (fn [form]
                    (when-let [deps* (seq (detect-deps form))]
                      (swap! deps concat deps*))
                    form)
                  (:env parsed))
    ;; composite action
    (walk/prewalk (fn [form]
                    (when-let [deps* (seq (detect-deps form))]
                      (swap! deps concat deps*))
                    form)
                  (:runs parsed))
    ;; Jolt env pins
    (doseq [env (env-maps parsed)]
      (swap! deps concat (d.gha.jolt-env/detect env)))
    (map #(complete-dep % file-path file-content-str)
         @deps)))

(defn discover-files
  [options]
  (u.dep/project-files
   options {:project-type :github-action
            :default-files [{:root-dir ".github/workflows" :file-pat #".*\.ya?ml"}
                            {:root-dir ".github/actions"   :file-pat #"action\.ya?ml"}]}))

(defn load-deps
  [file]
  (extract-deps (u.file/data-friendly-path file)
                (slurp file)))
