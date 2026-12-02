(ns antq.upgrade-test
  (:require
   [antq.constant.github-action :as const.gh-action]
   [antq.dep.github-action :as dep.gha]
   [antq.record :as r]
   [antq.report :as report]
   [antq.test-helper :as h]
   [antq.test-report]
   [antq.upgrade :as sut]
   [antq.util.exception :as u.ex]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def temp-files
  (repeatedly 3 #(io/file (str "." (gensym)))))

(defn- create-temp-file
  []
  (dotimes [n (count temp-files)]
    (spit (nth temp-files n) (str "before" n))))

(defn- delete-temp-file
  []
  (doseq [^java.io.File f temp-files]
    (when (.exists f)
      (.delete f))))

(defn temp-file-fixture
  [f]
  (create-temp-file)
  (f)
  (delete-temp-file))

(t/use-fixtures :each temp-file-fixture)

(defmethod sut/upgrader ::test
  [dep]
  (str "after" (:latest-version dep)))

(t/deftest upgrade!-test
  (let [[temp1 temp2 temp3] temp-files
        dep1 (r/map->Dependency {:project ::test
                                 :name "dep1"
                                 :version "1.0.0"
                                 :latest-version "LATEST"
                                 :file temp1})
        ;; should be skipped because latest-version is nil
        dep2 (r/map->Dependency {:project ::test
                                 :name "dep2"
                                 :latest-version nil
                                 :file temp2})
        ;; should be skipped because latest-version is ex-timeout
        dep3 (r/map->Dependency {:project ::test
                                 :name "dep3"
                                 :latest-version (u.ex/ex-timeout "test")
                                 :file temp3})]
    (t/is (every? #(= 0 (str/index-of % "before"))
                  (map slurp temp-files)))

    (t/is (match?
           {:logged [{:level :info :msg (format "Upgraded dep1 '1.0.0' to 'LATEST' in %s." temp1)}]}
           (h/with-log-capture (sut/upgrade! [dep1 dep2 dep3] {:force true}))))

    (t/is (= "afterLATEST" (slurp temp1)))
    (t/is (= "before1" (slurp temp2)))
    (t/is (= "before2" (slurp temp3)))))

(t/deftest upgrade!-cooldown-test
  (let [[temp1 temp2 temp3] temp-files
        two-days-ago (str (.minus (java.time.Instant/now) (java.time.Duration/ofDays 2)))
        dep {:project ::test :name "foo" :version "1" :latest-version "3" :cooldown "7d"}]
    (t/is (match? {:logged [{:level :info :msg "Skipped foo 3 (2d old, cooldown 7d)"}
                            {:level :info :msg "Skipped bar 3 (no release date, cooldown 7d)"}
                            {:level :info :msg (format "Upgraded foo '1' to '2' in %s." temp1)}
                            {:level :info :msg (format "Upgraded baz '1' to '3' in %s." temp3)}]}
                  (h/with-log-capture
                   (sut/upgrade! [(r/map->Dependency (assoc dep :file temp1 :cooldown-version "2"
                                                            :latest-released-at two-days-ago))
                                  (r/map->Dependency (assoc dep :file temp2 :name "bar" :cooldown-version nil))
                                  (r/map->Dependency (assoc dep :file temp3 :name "baz" :cooldown-version "3"))]
                                 {:force true}))))
    (t/is (= "after2" (slurp temp1)))
    (t/is (= "before1" (slurp temp2)))
    (t/is (= "after3" (slurp temp3)))
    (t/testing "nothing is printed with the no-output reporter (antq.api)"
      (t/is (= "" (with-out-str
                    (sut/upgrade! [(r/map->Dependency (assoc dep :file temp2 :name "bar" :cooldown-version nil))]
                                  {:force true :reporter report/no-output-reporter})))))))

(t/deftest upgrade!-unsupported-test
  (let [[temp1] temp-files
        dep (r/map->Dependency {:project ::unknown
                                :latest-version "LATEST"
                                :file temp1})]
    (t/is (= "before0" (slurp temp1)))

    (let [sw (java.io.StringWriter.)
          err-str (binding [*err* sw]
                    (sut/upgrade! [dep] {:force true})
                    (str sw))]
      (t/is (not= nil (str/index-of err-str "Not supported"))))

    (t/is (= "before0" (slurp temp1)))))

(t/deftest upgrade!-confirm-test
  (let [[temp1] temp-files
        dep (r/map->Dependency {:project ::test
                                :name "somedep"
                                :version "1.0.0"
                                :latest-version "LATEST"
                                :file temp1})]
    (t/is (= "before0" (slurp temp1)))

    (t/testing "input no"
      (t/is (match? {:ret {:out (m/via str/trim
                                       (format "Do you want to upgrade somedep '1.0.0' to 'LATEST' in %s (y/n):"
                                               temp1))
                           :err m/absent}
                     :logged []}
                    (h/with-log-capture
                     (h/with-output-captured
                      (with-redefs [read (constantly 'n)]
                        (sut/upgrade! [dep] {:force false}))))))
      (t/is (= "before0" (slurp temp1))))

    (t/testing "input yes"
      (t/is (match? {:ret {:out (m/via str/trim
                                       (format "Do you want to upgrade somedep '1.0.0' to 'LATEST' in %s (y/n):"
                                               temp1))
                           :err m/absent}
                     :logged [{:level :info :msg (format "Upgraded somedep '1.0.0' to 'LATEST' in %s."
                                                         temp1)}]}
                    (h/with-log-capture
                     (h/with-output-captured
                      (with-redefs [read (constantly 'y)]
                        (sut/upgrade! [dep] {:force false}))))))

      (t/is (= "afterLATEST" (slurp temp1))))))

(t/deftest jolt-upgradable?-test
  (t/are [expected dep] (= expected (sut/jolt-upgradable? dep))
    true {:project :github-action :name "jolt-lang/jolt"
          :extra {const.gh-action/type-key "jolt-env-pin"}}
    true {:project :github-action :name "jolt-lang/jolt"
          :extra {const.gh-action/type-key "jlt-commons/setup-jolt"}}
    false {:project :github-action :name "jolt-lang/jolt"
           :extra {const.gh-action/type-key "uses"}}
    true {:project :clojure :type :git-tag-and-sha}
    false {:project :clojure :type :git-sha}
    false {:project :clojure :type :java}
    false {:project :github-action :type :java :name "clj-kondo/clj-kondo"
           :extra {const.gh-action/type-key "DeLaGuardo/setup-clj-kondo"}}))

(t/deftest upgrade-jolt-option-test
  (let [java-dep (r/map->Dependency {:project :clojure :type :java :name "java-dep"
                                     :version "1" :latest-version "2" :file (first temp-files)})
        tagged-git-dep (r/map->Dependency {:project :clojure :type :git-tag-and-sha :name "tagged-git-dep"
                                           :version "v1" :latest-version "v2" :file (second temp-files)})
        names (fn [result k] (set (map :name (get result k))))]
    (with-redefs [sut/upgrader (fn [_] "x")
                  spit (fn [& _])]
      (t/testing "with :jolt, non-Jolt deps are held back"
        (let [result (sut/upgrade! [java-dep tagged-git-dep] {:jolt true :force true :reporter "edn"})]
          (t/is (= #{"tagged-git-dep"} (names result true)))
          (t/is (= #{"java-dep"} (names result false)))))
      (t/testing "without :jolt, both are upgraded"
        (let [result (sut/upgrade! [java-dep tagged-git-dep] {:force true :reporter "edn"})]
          (t/is (= #{"java-dep" "tagged-git-dep"} (names result true)))
          (t/is (= #{} (names result false))))))))

(defn- jolt-fixture-deps
  [file-path content]
  (->> (dep.gha/extract-deps file-path content)
       (filter #(= "jolt-lang/jolt" (:name %)))
       (map #(assoc % :latest-version "v0.8.32"))))

(t/deftest upgrade-duplicate-jolt-pins-test
  (let [content (slurp (io/resource "dep/test_github_action_jolt_duplicates.yml"))]
    (h/with-temp-file
     [temp-file content]
     (let [deps (jolt-fixture-deps (str temp-file) content)
           {:keys [ret logged]} (h/with-log-capture
                                 (h/with-output-captured
                                  (sut/upgrade! deps {:force true :reporter "edn"})))
           result (:ret ret)]
       (t/is (= 5 (count deps)))
       (t/testing "every occurrence counts as upgraded, none as a no-op failure"
         (t/is (= 5 (count (get result true))))
         (t/is (empty? (get result false)))
         (t/is (empty? (filter #(= :error (:level %)) logged))))
       (t/is (= (-> content
                    (str/replace "\"0.8.24\"" "\"0.8.32\"")
                    (str/replace "\"0.8.27\"" "\"0.8.32\""))
                (slurp temp-file)))))))

(t/deftest upgrade-unrewritable-jolt-pins-not-claimed-test
  (let [content (slurp (io/resource "dep/test_github_action_jolt_unrewritable.yml"))]
    (h/with-temp-file
     [temp-file content]
     (let [deps (jolt-fixture-deps (str temp-file) content)
           {:keys [ret logged]} (h/with-log-capture
                                 (h/with-output-captured
                                  (sut/upgrade! deps {:force true :reporter "edn"})))
           result (:ret ret)]
       (t/is (= 5 (count deps)))
       (t/is (empty? (get result true)))
       (t/is (= 5 (count (get result false))))
       (t/is (= 5 (count (filter #(= :error (:level %)) logged))))
       (t/is (= content (slurp temp-file)))
       (t/is (not (str/includes? (str (:out ret)) "Upgraded")))))))
