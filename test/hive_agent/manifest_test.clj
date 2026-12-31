;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.manifest-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [hive-addon.protocol :as proto]))

(deftest shipped-manifest-resolves-to-iaddon
  (let [resource (io/resource "META-INF/hive-addons/hive-agent.edn")]
    (is (some? resource) "Manifest must be present on the classpath")
    (when resource
      (let [spec (edn/read-string (slurp resource))
            init-ns (:addon/init-ns spec)
            init-fn (:addon/init-fn spec)]
        (is (= "hive.agent" (:addon/id spec)))
        (is (= :addon (:addon/kind spec)))
        (is (string? init-ns))
        (is (string? init-fn))
        (when (and (string? init-ns) (string? init-fn))
          (let [ctor (requiring-resolve (symbol init-ns init-fn))]
            (is (var? ctor))
            (when ctor
              (let [addon (ctor {})]
                (is (satisfies? proto/IAddon addon))
                (is (= (:addon/id spec) (proto/addon-id addon)))))))))))
