;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.config-test
  (:require [aro.config :as config]
            [aro.support :as s :refer [path]]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- load-hooks
  "Loads a config file holding only `hooks` as its :hooks."
  [hooks]
  (spit (path "config.edn") (pr-str {:hooks hooks}))
  (:hooks (config/load-config (path "config.edn"))))

(deftest hooks-of-both-events-load-as-written
  (is (= {:fetched ["commit" "{inventory}"] :cloned ["ready" "{path}" "{repo}"]}
         (load-hooks {:fetched ["commit" "{inventory}"] :cloned ["ready" "{path}" "{repo}"]}))))

(deftest a-hook-that-is-no-argv-of-strings-is-refused
  (doseq [hook ["ready {path}" [] ["ready" 1] ["ready" :path] [nil] '("ready") {:argv ["ready"]}]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"the :cloned hook must be a vector of strings, the program first"
                          (load-hooks {:cloned hook}))
        (pr-str hook)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"the :fetched hook must be a vector of strings"
                        (load-hooks {:fetched ["commit" 2]}))))

(deftest a-hook-of-an-unknown-event-is-refused
  (testing "a typo would otherwise never run"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown hook :clone, aro runs :cloned and :fetched"
                          (load-hooks {:clone ["ready"]}))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":hooks must be a map"
                        (load-hooks [:cloned ["ready"]]))))

(deftest a-refused-hook-is-a-config-problem
  (is (= :invalid-config
         (try (load-hooks {:cloned "ready"})
              (catch clojure.lang.ExceptionInfo e (:aro/problem (ex-data e)))))))
