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

(defn- literal-matcher
  "Matcher for the first standalone occurrence of `literal` after the first `:` in `line`.
  Returns [head tail matcher] or nil when the line has no colon."
  [line literal]
  (when-let [colon (str/index-of line ":")]
    (let [tail (subs line (inc colon))
          re (re-pattern (str "(?<![\\w.])" (Pattern/quote literal) "(?![\\w.])"))]
      [(subs line 0 (inc colon)) tail (re-matcher re tail)])))

(defn contains-literal?
  "True when `line` holds `literal` as a standalone token after its first `:`."
  [line literal]
  (if-let [[_ _ m] (literal-matcher line literal)]
    (.find ^java.util.regex.Matcher m)
    false))

(defn replace-literal
  "Replaces the first standalone occurrence of `current` after the first `:` in `line`."
  [line current new]
  (if-let [[head tail m] (literal-matcher line current)]
    (if (.find ^java.util.regex.Matcher m)
      (str head
           (subs tail 0 (.start ^java.util.regex.Matcher m))
           new
           (subs tail (.end ^java.util.regex.Matcher m)))
      line)
    line))

(defn env-value->literal
  "Returns the version literal of a workflow env value, or nil.
  Accepts a bare literal or a `${{ ... || 'literal' }}` expression."
  [s]
  (when (string? s)
    (let [trimmed (str/trim s)]
      (if (re-matches #"v?\d+\.\d+\.\d+" trimmed)
        trimmed
        (second (re-matches #"\$\{\{\s*(?:inputs|vars)\.[\w-]+\s*\|\|\s*'(v?\d+\.\d+\.\d+)'\s*\}\}" trimmed))))))
