(ns antq.upgrade.github-action-test
  (:require
   [antq.constant.github-action :as const.gh-action]
   [antq.dep.github-action :as dep.gha]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [antq.upgrade :as upgrade]
   [antq.upgrade.github-action]
   [antq.util.git :as u.git]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private dummy-dep
  (r/map->Dependency {:project :github-action
                      :type :github-tag
                      :name "foo/bar"
                      :version "v1.0.0"
                      :latest-version "v9.0.0"
                      :file (io/resource "dep/test_github_action.yml")
                      :extra {const.gh-action/type-key "uses"}}))

(def ^:private dummy-pinned-dep
  (r/map->Dependency {:project :github-action
                      :type :git-tag-and-sha
                      :name "git/sha-with-version"
                      :version "v1.2.3"
                      :latest-version "v9.0.0"
                      :file (io/resource "dep/test_github_action.yml")
                      :extra {:url "https://github.com/git/sha-with-version.git"
                              :sha "8be09192b01d78912b03852f5d6141e8c48f4179"
                              const.gh-action/type-key "uses"}}))

(def ^:private dummy-not-supported-dep
  (r/map->Dependency {:project :github-action
                      :type :github-tag
                      :name "bar/baz"
                      :latest-version "v9.0.0"
                      :file (io/resource "dep/test_github_action.yml")}))

(def ^:private dummy-clj-kondo-dep
  (r/map->Dependency {:project :github-action
                      :type :java
                      :name "clj-kondo/clj-kondo"
                      :latest-version "9.0.0"
                      :file (io/resource "dep/test_github_action_third_party.yml")
                      :extra {const.gh-action/type-key "DeLaGuardo/setup-clj-kondo"}}))

(def ^:private dummy-graalvm-dep
  (r/map->Dependency {:project :github-action
                      :type :github-tag
                      :name "graalvm/graalvm-ce-builds"
                      :latest-version "9.0.0"
                      :file (io/resource "dep/test_github_action_third_party.yml")
                      :extra {const.gh-action/type-key "DeLaGuardo/setup-graalvm"}}))

(def ^:private dummy-cljstyle-dep
  (r/map->Dependency {:project :github-action
                      :type :github-tag
                      :name "greglook/cljstyle"
                      :latest-version "9.0.0"
                      :file (io/resource "dep/test_github_action_third_party.yml")
                      :extra {const.gh-action/type-key "0918nobita/setup-cljstyle"}}))

(defn- jolt-dep
  [version]
  (r/map->Dependency {:project :github-action
                      :type :github-tag
                      :name "jolt-lang/jolt"
                      :version version
                      :latest-version "v0.8.32"
                      :file (io/resource "dep/test_github_action_jolt.yml")
                      :extra {const.gh-action/type-key "jlt-commons/setup-jolt"}}))

(defn- count-of
  [s sub]
  (count (re-seq (re-pattern (java.util.regex.Pattern/quote sub)) s)))

(t/deftest upgrade-setup-jolt-test
  (let [result (upgrade/upgrader (jolt-dep "0.8.27"))]
    (t/is (= 1 (count-of result "version: \"0.8.32\"")))
    (t/is (str/includes? result "java-version: \"0.8.27\""))
    (t/is (str/includes? result "version: v0.8.25"))
    (t/testing "upgrade-setup-jolt-other-action-test: some/other step is untouched"
      (t/is (str/includes? result "- uses: some/other@v1\n        with:\n          version: \"0.8.27\"")))))

(t/deftest upgrade-setup-jolt-two-steps-test
  (let [result (upgrade/upgrader (jolt-dep "v0.8.25"))]
    (t/is (str/includes? result "version: v0.8.32"))
    (t/is (str/includes? result "version: \"0.8.27\""))
    (t/is (not (str/includes? result "v0.8.25")))
    (t/testing "upgrade-setup-jolt-other-action-test: some/other step is untouched"
      (t/is (str/includes? result "- uses: some/other@v1\n        with:\n          version: \"0.8.27\"")))))

(defn- jolt-env-dep
  [version env-key]
  (r/map->Dependency {:project :github-action
                      :type :github-tag
                      :name "jolt-lang/jolt"
                      :version version
                      :latest-version "v0.8.32"
                      :file (io/resource "dep/test_github_action_jolt_env.yml")
                      :extra {const.gh-action/type-key const.gh-action/jolt-env-pin-type
                              :env-key env-key}}))

(t/deftest upgrade-env-pin-test
  (let [result (upgrade/upgrader (jolt-env-dep "0.8.24" "JOLT_VERSION"))]
    (t/is (str/includes? result "  JOLT_VERSION: ${{ inputs.jolt-version || '0.8.32' }} # was 0.8.24 before"))
    (t/is (str/includes? result "  OTHER_VERSION: \"0.8.24\""))))

(t/deftest upgrade-env-pin-comment-test
  (let [result (upgrade/upgrader (jolt-env-dep "0.8.24" "JOLT_VERSION"))]
    (t/is (str/includes? result "# was 0.8.24 before"))))

(t/deftest upgrade-env-pin-v-prefix-test
  (let [result (upgrade/upgrader (jolt-env-dep "v0.8.28" "TOOLS_JOLT_VERSION"))]
    (t/is (str/includes? result "${{ vars.TOOLS_JOLT_VERSION || 'v0.8.32' }}"))))

(t/deftest upgrade-dep-test
  (t/testing "supported"
    (let [from-deps (->> (:file dummy-dep)
                         (slurp)
                         (dep.gha/extract-deps ""))
          temp-content (->> dummy-dep
                            (upgrade/upgrader))
          to-deps (h/with-temp-file
                   [temp-file temp-content]
                   (->> (assoc dummy-dep
                               :version "v2.0.0"
                               :file temp-file)
                        (upgrade/upgrader)
                        (dep.gha/extract-deps "")))]
      (t/is (match?
             (m/nested-equals #{{:name "foo/bar" :version {:- "v1.0.0" :+ "v9.0.0"}}
                                {:name "foo/bar" :version {:- "v2.0.0" :+ "v9.0.0"}}})
             (h/diff-deps from-deps to-deps)))))

  (t/testing "commit SHA with version comment"
    (with-redefs [u.git/tag-sha-by-ls-remote (constantly "0123456789abcdef0123456789abcdef01234567")]
      (let [from-deps (->> (:file dummy-pinned-dep)
                           (slurp)
                           (dep.gha/extract-deps ""))
            to-deps (->> dummy-pinned-dep
                         (upgrade/upgrader)
                         (dep.gha/extract-deps ""))]
        (t/is (match?
               (m/nested-equals
                #{{:name "git/sha-with-version"
                   :version {:- "v1.2.3" :+ "v9.0.0"}
                   :url "https://github.com/git/sha-with-version.git"
                   :sha {:- "8be09192b01d78912b03852f5d6141e8c48f4179"
                         :+ "0123456789abcdef0123456789abcdef01234567"}}})
               (h/diff-deps from-deps to-deps))))))

  (t/testing "not supported"
    (t/is (thrown-with-msg? clojure.lang.ExceptionInfo #"bar/baz: Not supported .*upgrade"
            (upgrade/upgrader dummy-not-supported-dep)))))

(t/deftest upgrade-third-party-dep-test
  (t/testing "clj-kondo"
    (let [from-deps (->> (:file dummy-clj-kondo-dep)
                         (slurp)
                         (dep.gha/extract-deps ""))
          to-deps (->> dummy-clj-kondo-dep
                       (upgrade/upgrader)
                       (dep.gha/extract-deps ""))]
      (t/is (match?
             (m/nested-equals
              #{{:name "clj-kondo/clj-kondo" :version {:- "5" :+ "9.0.0"}}
                {:name "clj-kondo/clj-kondo" :version {:- "-5" :+ "9.0.0"}}})
             (h/diff-deps from-deps to-deps)))))

  (t/testing "graalvm"
    (let [from-deps (->> (:file dummy-graalvm-dep)
                         (slurp)
                         (dep.gha/extract-deps ""))
          to-deps (->> dummy-graalvm-dep
                       (upgrade/upgrader)
                       (dep.gha/extract-deps ""))]
      (t/is (match?
             (m/nested-equals
              #{{:name "graalvm/graalvm-ce-builds" :version {:- "6" :+ "9.0.0"}}
                {:name "graalvm/graalvm-ce-builds" :version {:- "-6" :+ "9.0.0"}}})
             (h/diff-deps from-deps to-deps)))))

  (t/testing "cljstyle"
    (let [from-deps (->> (:file dummy-cljstyle-dep)
                         (slurp)
                         (dep.gha/extract-deps ""))
          to-deps (->> dummy-cljstyle-dep
                       (upgrade/upgrader)
                       (dep.gha/extract-deps ""))]
      (t/is (match?
             (m/nested-equals
              #{{:name "greglook/cljstyle" :version {:- "7" :+ "9.0.0"}}
                {:name "greglook/cljstyle" :version {:- "-7" :+ "9.0.0"}}})
             (h/diff-deps from-deps to-deps))))))

(defn- resource-dep
  [resource version type extra]
  (r/map->Dependency {:project :github-action
                      :type :github-tag
                      :name "jolt-lang/jolt"
                      :version version
                      :latest-version "v0.8.32"
                      :file (io/resource resource)
                      :extra (assoc extra const.gh-action/type-key type)}))

(t/deftest upgrade-env-pin-only-env-lines-test
  (let [path "dep/test_github_action_jolt_env_scoped.yml"
        original (slurp (io/resource path))
        result (upgrade/upgrader (resource-dep path "0.8.24" const.gh-action/jolt-env-pin-type
                                               {:env-key "JOLT_VERSION"}))
        expected (-> original
                     (str/replace "env:\n  JOLT_VERSION: \"0.8.24\"" "env:\n  JOLT_VERSION: \"0.8.32\"")
                     (str/replace "env:\n          JOLT_VERSION: \"0.8.24\"" "env:\n          JOLT_VERSION: \"0.8.32\""))]
    (t/is (not= original result))
    (t/testing "workflow and step env pins are rewritten, matrix.include and with: lines are not"
      (t/is (= expected result)))))

(t/deftest upgrade-unrewritable-forms-test
  (let [path "dep/test_github_action_jolt_unrewritable.yml"
        original (slurp (io/resource path))]
    (doseq [[label dep] {"flow-style env"
                         (resource-dep path "0.8.24" const.gh-action/jolt-env-pin-type {:env-key "JOLT_VERSION"})
                         "quoted env key"
                         (resource-dep path "0.8.23" const.gh-action/jolt-env-pin-type {:env-key "JOLT_VERSION"})
                         "with: before uses:"
                         (resource-dep path "0.8.22" const.gh-action/setup-jolt-type {})
                         "quoted uses"
                         (resource-dep path "0.8.21" const.gh-action/setup-jolt-type {})
                         "yaml float 0.10 read as 0.1"
                         (resource-dep path "0.1" const.gh-action/setup-jolt-type {})}]
      (t/testing label
        (let [{:keys [ret logged]} (h/with-log-capture (upgrade/upgrader dep))]
          (t/is (nil? ret))
          (t/is (= [:error] (map :level logged)))
          (t/is (str/includes? (:msg (first logged)) "test_github_action_jolt_unrewritable.yml"))
          (t/is (str/includes? (:msg (first logged)) (str "'" (:version dep) "'"))))))
    (t/is (= original (slurp (io/resource path))))))

(t/deftest upgrade-already-rewritten-duplicate-test
  (h/with-temp-file
   [temp-file (slurp (io/resource "dep/test_github_action_jolt_duplicates.yml"))]
   (let [dep (resource-dep "dep/test_github_action_jolt_duplicates.yml" "0.8.24"
                           const.gh-action/jolt-env-pin-type {:env-key "JOLT_VERSION"})
         dep (assoc dep :file temp-file)
         first-pass (upgrade/upgrader dep)]
     (t/is (not (str/includes? first-pass "0.8.24")))
     (spit temp-file first-pass)
     (t/testing "a later duplicate finds the line already holding the new pin: success, not a no-op failure"
       (let [{:keys [ret logged]} (h/with-log-capture (upgrade/upgrader (assoc dep ::upgrade/duplicate? true)))]
         (t/is (= first-pass ret))
         (t/is (empty? logged)))))))

(t/deftest upgrade!-duplicate-deps-test
  (h/with-temp-file
   [temp-file (slurp (io/resource "dep/test_github_action_jolt_duplicates.yml"))]
   (let [dep (assoc (resource-dep "dep/test_github_action_jolt_duplicates.yml" "0.8.24"
                                  const.gh-action/jolt-env-pin-type {:env-key "JOLT_VERSION"})
                    :file temp-file)
         {:keys [ret logged]} (h/with-log-capture (upgrade/upgrade! [dep dep dep] {:force true}))]
     (t/testing "every occurrence of one pin counts as upgraded once the first pass rewrote them all"
       (t/is (= 3 (count (get ret true))))
       (t/is (empty? (get ret false)))
       (t/is (not-any? #(= :error (:level %)) logged)))
     (t/is (not (str/includes? (slurp temp-file) "0.8.24"))))))

(t/deftest upgrade-half-bumped-not-a-duplicate-test
  (let [path "dep/test_github_action_jolt_half_bumped.yml"
        original (slurp (io/resource path))
        dep (resource-dep path "0.8.24" const.gh-action/jolt-env-pin-type {:env-key "JOLT_VERSION"})]
    (t/testing "a block line already at the new pin does not hide the flow-style pin left at the old one"
      (let [{:keys [ret logged]} (h/with-log-capture (upgrade/upgrader dep))]
        (t/is (nil? ret))
        (t/is (= [:error] (map :level logged)))
        (t/is (str/includes? (:msg (first logged)) "'0.8.24'"))))
    (t/is (= original (slurp (io/resource path))))))
