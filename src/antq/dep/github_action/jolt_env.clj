(ns ^:no-doc antq.dep.github-action.jolt-env
  (:require
   [antq.constant.github-action :as const.gh-action]
   [antq.record :as r]
   [antq.util.jolt-pin :as u.jolt-pin]))

(defn detect
  [form]
  (when (map? form)
    (keep (fn [[k v]]
            (let [env-key (when (or (keyword? k) (string? k)) (name k))]
              (when (and env-key (re-matches #"(.*_)?JOLT_VERSION" env-key))
                (when-some [literal (u.jolt-pin/env-value->literal (some-> v str))]
                  (r/map->Dependency
                   {:name const.gh-action/jolt-name
                    :version literal
                    :type :github-tag
                    :extra {const.gh-action/type-key const.gh-action/jolt-env-pin-type
                            :env-key env-key}})))))
          form)))
