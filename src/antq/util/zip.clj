(ns ^:no-doc antq.util.zip
  (:require
   [antq.log :as log]
   [antq.util.file :as u.file]
   [antq.util.os :as os]
   [clojure.string :as str]
   [clojure.zip :as zip]
   [rewrite-clj.zip :as z]
   [rewrite-indented.zip :as ri.zip]))

(defn move-to-root
  [loc]
  (loop [loc loc]
    (if-let [loc' (z/up loc)]
      (recur loc')
      loc)))

(defn find-next
  ([loc pred]
   (find-next loc pred zip/next))
  ([loc pred next-fn]
   (loop [loc loc]
     (if (or (nil? loc)
             (zip/end? loc))
       nil
       (if (pred loc)
         loc
         (recur (next-fn loc)))))))

(defn of-edn-file
  "rewrite-clj does not preserve OS-specific line endings, save the original line
  ending as metadata for later restoration in [[root-edn-string]]."
  [f]
  (let [orig-eol (u.file/first-eol f)
        z (z/of-file* f)]
    (with-meta z (-> z meta (assoc :antq/orig-eol orig-eol)))))

(defn root-edn-string
  [loc]
  (let [orig-eol (-> loc move-to-root meta :antq/orig-eol)
        s (z/root-string loc)
        new-eol (when s (re-find #"\r\n|\r|\n" s))]
    (if (and orig-eol new-eol (not= orig-eol new-eol))
      (str/replace s new-eol orig-eol)
      s)))

(defn of-indented-file
  "rewrite-indented does not preserve OS-specific line endings, nor does it
  parse files with windows line-endings very well, nor does it emit line-endings
  on windows consistently. This wrapper compensates.
  Line ending is retored in [[root-indented-string]]"
  [f]
  (let [content (slurp f)
        orig-eol (when content (re-find #"\r\n|\r|\n" content))
        ;; rewrite-indented does not handle windows eols well, pre-convert to linux-style
        content (if (= "\r\n" orig-eol)
                  (str/replace content "\r\n" "\n")
                  content)
        z (ri.zip/of-string content)]
    (with-meta z (-> z meta (assoc :antq/orig-eol orig-eol
                                   :antq/orig-content content
                                   :antq/file (str f))))))

(defn- lines [s] (str/split s #"\n" -1))

(defn- lf
  "rewrite-indented emits \\r\\n on Windows. Compare and rebuild with \\n
  only; root-indented-string restores the file's own ending afterwards."
  [s]
  (str/replace s "\r\n" "\n"))

(defn- indented-round-trip [s] (lf (ri.zip/root-string (ri.zip/of-string s))))

(defn- align
  "For each line of the parser's round trip, the index of the original line
  it came from, or nil when one can't be matched. The round trip keeps a
  subsequence of the lines in order, with trailing whitespace dropped."
  [base orig]
  (loop [[b & bs :as all] base, j 0, acc []]
    (cond
      (empty? all) acc
      (>= j (count orig)) nil
      (= (str/trimr b) (str/trimr (nth orig j))) (recur bs (inc j) (conj acc j))
      :else (recur all (inc j) acc))))

(defn- reconcile
  "rewrite-indented drops lines that dedent only part way after a deeper line
  (a shell `\\` continuation in a `run:` block, say) and strips trailing
  whitespace. Upgraders replace lines one for one, so carry each changed line
  of `s` back onto `orig` and keep every other original line as it was.
  Returns nil after logging an error when that can't be done safely: the
  line counts differ, the lines can't be aligned, or the result doesn't parse
  back to `s`."
  [orig s file]
  (let [s    (lf s)
        base (lines (indented-round-trip orig))
        new  (lines s)
        idx  (when (= (count base) (count new)) (align base (lines orig)))
        out  (when idx
               (str/join "\n" (reduce (fn [out [i j]]
                                        (if (= (nth base i) (nth new i)) out (assoc out j (nth new i))))
                                      (lines orig)
                                      (map-indexed vector idx))))]
    (if (and out (= s (indented-round-trip out)))
      out
      (log/error (format "%s: Could not rewrite it without losing lines the YAML parser can't read, so it was left unchanged. Update it by hand."
                         file)))))

(defn root-indented-string
  [loc]
  (let [{:antq/keys [orig-eol orig-content file]} (-> loc move-to-root meta)
        s (ri.zip/root-string loc)
        s (if (and s orig-content) (reconcile orig-content s file) s)
        new-eol (when s (re-find #"\r\n|\r|\n" s))]
    (cond
      (and orig-eol new-eol (os/windows?))
      ;; rewrite-indented ouputs a \r\n and and a terminating \n on windows, compensate
      (str/replace s #"\r\n|\r|\n" orig-eol)

      (and orig-eol new-eol (not= orig-eol new-eol))
      (str/replace s new-eol orig-eol)

      :else
      s)))
