(ns cch.usage-interval-cache-test
  (:require [clojure.test :refer [deftest is testing]]
            [cch.usage-interval-cache :as cache]
            [cch.usage-intervals :as interval]))

(def versions {:model :native-v2 :profile :flat-v1 :parameters :fit-v1})
(def cell ["codex" :seven-day])
(def spec {:span-secs 3600 :cluster-secs 120})
(defn observations [rows] (interval/observations "codex" rows spec))

(deftest future-positive-cannot-activate-a-counter-before-its-reading
  (let [snapshot (cache/source cell 1 [[1000.125 0 4000] [3000.25 3 4000]])
        before (cache/request snapshot 3000.25 versions {})
        later (cache/request snapshot 3000.251 versions {})
        [state first-result] (cache/get-or-build (cache/cache 2) before observations)
        [_ second-result] (cache/get-or-build state later observations)]
    (is (empty? (:readings (:value first-result))))
    (is (= 1 (get-in first-result [:value :diagnostics :uninitialized-readings])))
    (is (= [0.0 3.0] (mapv :pct (get-in second-result [:value :readings]))))
    (is (= 1000.125 (get-in second-result [:value :readings 0 :ts])))
    (is (not= (:key before) (:key later)))))

(deftest future-reset-jitter-cannot-rewrite-the-visible-reset
  (let [snapshot (cache/source cell 1 [[1000 10 4000] [3000 12 3950]])
        request (cache/request snapshot 2000 versions {})
        [_ result] (cache/get-or-build (cache/cache 2) request observations)]
    (is (= 4000 (get-in result [:value :readings 0 :reset])))
    (is (= [[1000 10 4000]] (:prefix request)))
    (is (= (observations [[1000 10 4000]]) (:value result)))))

(deftest advancing-clock-reuses-only-an-identical-data-calculation
  (let [snapshot (cache/source cell 1 [[1000 10 4000] [3000 12 4000]])
        a (cache/request snapshot 1500 versions {:since 0})
        b (cache/request snapshot 2000 versions {:since 0})
        shifted (cache/request snapshot 2000 versions {:since 100})
        [state result] (cache/get-or-build (cache/cache 2) a observations)
        [_ hit] (cache/get-or-build state b (fn [_] (throw (ex-info "unexpected rebuild" {}))))
        [_ miss] (cache/get-or-build state shifted observations)]
    (is (= (:key a) (:key b)))
    (is (:hit? hit))
    (is (= (:value result) (:value hit)))
    (is (not (:hit? miss)))
    (is (not= (:key a) (:key shifted)))))

(deftest late-correction-invalidates-even-with-the-same-visible-count
  (let [a (cache/source cell {:generation 1} [[1000 10 4000] [3000 12 4000]])
        b (cache/source cell {:generation 2} [[1000 11 4000] [3000 12 4000]])
        ra (cache/request a 2000 versions {})
        rb (cache/request b 2000 versions {})
        [state _] (cache/get-or-build (cache/cache 2) ra observations)
        [_ result] (cache/get-or-build state rb observations)]
    (is (= (count (:prefix ra)) (count (:prefix rb))))
    (is (not= (:key ra) (:key rb)))
    (is (not (:hit? result)))
    (is (= 11.0 (get-in result [:value :readings 0 :pct])))))

(deftest every-calculation-version-invalidates-its-result
  (let [snapshot (cache/source cell 1 [[1000 10 4000]])
        original (cache/request snapshot 2000 versions {})
        [state _] (cache/get-or-build (cache/cache 8) original observations)]
    (doseq [dimension [:model :profile :parameters]]
      (let [changed (cache/request snapshot 2000 (assoc versions dimension :changed) {})
            [_ result] (cache/get-or-build state changed observations)]
        (is (not (:hit? result)) (name dimension))))))

(deftest older-completion-does-not-supply-a-newer-request
  (let [old (cache/request (cache/source cell 1 [[1000 10 4000]]) 2000 versions {})
        new (cache/request (cache/source cell 2 [[1000 11 4000]]) 2000 versions {})
        state (-> (cache/cache 2) (cache/store new :new) (cache/store old :old))
        [_ result] (cache/lookup state new)]
    (is (:hit? result))
    (is (= :new (:value result)))))

(deftest retention-is-bounded-and-promotes-hits
  (let [snapshot (cache/source cell 1 [[1000 10 4000] [2000 11 4000] [3000 12 4000]])
        [a b c] (map #(cache/request snapshot % versions {}) [1500 2500 3500])
        state (-> (cache/cache 2) (cache/store a :a) (cache/store b :b))
        [state _] (cache/lookup state a)
        state (cache/store state c :c)]
    (is (= 2 (count (:entries state))))
    (is (:hit? (second (cache/lookup state a))))
    (is (not (:hit? (second (cache/lookup state b)))))
    (is (:hit? (second (cache/lookup state c))))))

(deftest nil-results-are-cached-and-builder-failures-are-not-published
  (let [request (cache/request (cache/source cell 1 []) 2000 versions {})
        state (cache/cache 2)
        [stored _] (cache/get-or-build state request (constantly nil))
        [_ result] (cache/get-or-build stored request #(throw (ex-info "unexpected rebuild" {:rows %})))]
    (is (:hit? result))
    (is (nil? (:value result)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (cache/get-or-build state request #(throw (ex-info "failed build" {:rows %})))))
    (is (empty? (:entries state)))))

(deftest invalid-identity-or-clock-is-rejected
  (testing "an unkeyed model context must never reuse an entry"
    (is (thrown? clojure.lang.ExceptionInfo (cache/source cell nil [])))
    (is (thrown? clojure.lang.ExceptionInfo (cache/source cell 1 [[Double/NaN 0 4000]])))
    (is (thrown? clojure.lang.ExceptionInfo (cache/cache 0)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (cache/request (cache/source cell 1 []) Double/NaN versions {})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (cache/request (cache/source cell 1 []) 2000 (dissoc versions :profile) {})))))
