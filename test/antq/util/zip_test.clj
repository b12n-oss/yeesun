(ns antq.util.zip-test
  (:require
   [antq.test-helper :as h]
   [antq.test-report]
   [antq.util.zip :as sut]
   [babashka.fs :as fs]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :as t]
   [matcher-combinators.test]
   [rewrite-clj.zip :as z]
   [rewrite-indented.zip :as ri.zip]))

(t/deftest move-to-root-test
  (let [loc (z/of-string "(foo (bar (baz)))")
        loc' (-> loc
                 (z/next)
                 (z/next)
                 (sut/move-to-root))]
    (t/is (= (z/sexpr loc)
             (z/sexpr loc')))))

(t/deftest find-next-test
  (t/is (= '(foo (hello (baz)))
           (-> (z/of-string "(foo (bar (baz)))")
               (sut/find-next #(= 'bar (and (z/sexpr-able? %)
                                            (z/sexpr %))))
               (z/edit (constantly 'hello))
               (sut/move-to-root)
               (z/sexpr))))

  (t/is (nil? (-> (z/of-string "(foo (bar (baz)))")
                  (sut/find-next #(= 'unknown (and (z/sexpr-able? %)
                                                   (z/sexpr %))))))))

(t/deftest edn-update-preserves-line-endings-test
  (doseq [content ["{:deps {foo/bar {:mvn/version \"1.2.3\"}}\r\n}\r\n"
                   "{:deps {foo/bar {:mvn/version \"1.2.3\"}}\n}\n"]]
    (fs/with-temp-dir [d]
      (let [f (fs/file d "shadow-cljs.edn")]
        (spit f content)
        (t/is (match? content
                      (-> f
                          sut/of-edn-file
                          z/down z/down z/right
                          sut/root-edn-string))
              (str "content:" content))))))

(t/deftest indented-update-preserves-windows-line-endings-test
  (doseq [content ["foo\r\n  hello\r\n    bar\r\n"
                   "foo\n  hello\n    bar\n"]]
    (fs/with-temp-dir [d]
      (let [f (fs/file d "shadow-cljs.edn")]
        (spit f content)
        (t/is (match? content
                      (-> f
                          sut/of-indented-file
                          z/down z/down
                          sut/root-indented-string))
              (pr-str content))))))

(t/deftest indented-round-trip-keeps-lines-after-a-partial-dedent-test
  (let [content (slurp (io/resource "dep/test_github_action_jolt_partial_dedent.yml"))]
    (fs/with-temp-dir [d]
      (let [f (fs/file d "ci.yml")]
        (spit f content)
        (t/testing "lines that dedent part way after a deeper continuation line survive, trailing spaces too"
          (t/is (= content (sut/root-indented-string (sut/of-indented-file f)))))
        (t/testing "an edit through the zipper changes only the edited line"
          (let [loc (-> (sut/of-indented-file f)
                        (ri.zip/find-next-string #(re-find #"JOLT_VERSION" %))
                        (ri.zip/update #(str/replace % "0.8.24" "0.8.32")))]
            (t/is (= (str/replace content "'0.8.24'" "'0.8.32'")
                     (sut/root-indented-string loc)))))))))

(t/deftest indented-edit-that-adds-lines-is-refused-test
  (let [content (slurp (io/resource "dep/test_github_action_jolt_partial_dedent.yml"))]
    (fs/with-temp-dir [d]
      (let [f (fs/file d "ci.yml")]
        (spit f content)
        (t/testing "an edit the original text can't take line for line returns nil and logs, instead of writing lossy output"
          (let [loc (-> (sut/of-indented-file f)
                        (ri.zip/find-next-string #(re-find #"JOLT_VERSION" %))
                        (ri.zip/update #(str % "\n  EXTRA: 1")))
                {:keys [ret logged]} (h/with-log-capture (sut/root-indented-string loc))]
            (t/is (nil? ret))
            (t/is (= [:error] (map :level logged)))
            (t/is (str/includes? (:msg (first logged)) "ci.yml"))))))))
