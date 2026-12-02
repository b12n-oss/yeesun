(ns ^:no-doc antq.util.jolt-pin
  (:require
   [clojure.string :as str])
  (:import
   (java.util.regex Pattern)))

(defn literal?
  "True for a concrete version such as `0.8.27` or `v0.8.25`."
  [s]
  (boolean (and (string? s)
                (re-matches #"v?\d+(?:\.\d+)*" s))))

(defn format-pin
  "Returns `latest` without its leading `v`, with `v` prepended iff `current` starts with `v`."
  [current latest]
  (let [bare (str/replace latest #"^v" "")]
    (if (str/starts-with? current "v")
      (str "v" bare)
      bare)))

(defn replace-literal
  "Replaces the first standalone occurrence of `current` after the first `:` in `line`."
  [line current new]
  (let [colon (str/index-of line ":")]
    (if-not colon
      line
      (let [head (subs line 0 (inc colon))
            tail (subs line (inc colon))
            re (re-pattern (str "(?<![\\w.])" (Pattern/quote current) "(?![\\w.])"))
            m (re-matcher re tail)]
        (if (.find m)
          (str head
               (subs tail 0 (.start m))
               new
               (subs tail (.end m)))
          line)))))

(defn env-value->literal
  "Returns the version literal of a workflow env value, or nil.
  Accepts a bare literal or a `${{ ... || 'literal' }}` expression."
  [s]
  (when (string? s)
    (let [trimmed (str/trim s)]
      (if (re-matches #"v?\d+\.\d+\.\d+" trimmed)
        trimmed
        (second (re-matches #"\$\{\{\s*(?:inputs|vars)\.[\w-]+\s*\|\|\s*'(v?\d+\.\d+\.\d+)'\s*\}\}" trimmed))))))
