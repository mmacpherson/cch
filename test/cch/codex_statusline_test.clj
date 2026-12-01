(ns cch.codex-statusline-test
  (:require [babashka.process :as process]
            [clojure.test :refer [deftest is]]))

(deftest python-provider-protocol-and-shared-rendering
  (let [result (process/shell {:out :string :err :string :continue true}
                              "python3" "test/cch/codex_statusline_test.py")]
    (is (zero? (:exit result)) (str (:out result) (:err result)))))
