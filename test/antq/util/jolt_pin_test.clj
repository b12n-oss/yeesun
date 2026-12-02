(ns antq.util.jolt-pin-test
  (:require
   [antq.util.jolt-pin :as sut]
   [clojure.test :as t]))

(t/deftest literal?-test
  (t/are [expected s] (= expected (sut/literal? s))
    true "0.8.27"
    true "v0.8.25"
    false "latest"
    false "${{ env.JOLT_VERSION }}"
    false "${{ matrix.jolt }}"
    false nil))

(t/deftest format-pin-test
  (t/is (= "0.8.32" (sut/format-pin "0.8.24" "v0.8.32")))
  (t/is (= "v0.8.32" (sut/format-pin "v0.8.24" "v0.8.32")))
  (t/is (= "0.8.32" (sut/format-pin "0.8.24" "0.8.32"))))

(t/deftest replace-literal-test
  (t/is (= "  version: \"0.8.32\" # was 0.8.27"
           (sut/replace-literal "  version: \"0.8.27\" # was 0.8.27" "0.8.27" "0.8.32")))
  (t/is (= "x: 10.8.27"
           (sut/replace-literal "x: 10.8.27" "0.8.27" "0.8.32"))))

(t/deftest env-value->literal-test
  (t/are [expected s] (= expected (sut/env-value->literal s))
    "0.8.24" "0.8.24"
    "v0.8.25" "v0.8.25"
    "v0.8.24" "${{ inputs.jolt-version || 'v0.8.24' }}"
    "0.8.28" "${{ vars.TOOLS_JOLT_VERSION || '0.8.28' }}"
    nil "${{ needs.x.outputs.version }}"
    nil "${{ a }} ${{ b || '0.8.1' }}"
    nil "${{ github.x == 'a' && '0.8.2' || '0.8.24' }}"
    nil "latest"
    nil nil))
