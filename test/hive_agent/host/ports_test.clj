;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.host.ports-test
  "The host seam: absent by default, injected once, and never throwing at a
   caller who has no host."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.host.ports :as host]
            [hive-agent.host.hive-mcp :as adapter]
            [hive-agent.swarm.wave-latch :as wl]))

(use-fixtures :each (fn [f] (host/uninstall!) (try (f) (finally (host/uninstall!)))))

(deftest with-no-host-everything-answers-nil
  (testing "a standalone JVM has no host; the seam must degrade, not explode"
    (is (false? (host/installed?)))
    (is (nil? (host/live-nats-connection)))
    (is (nil? (wl/live-conn)) "wave-latch must read the same nil")))

(deftest installing-a-host-makes-its-resources-visible
  (let [fake (reify host/IHostRuntime (nats-connection [_] ::conn))]
    (host/install! fake)
    (is (true? (host/installed?)))
    (is (= ::conn (host/live-nats-connection)))
    (is (= ::conn (wl/live-conn)) "wave-latch did not read through the port")))

(deftest the-last-installer-wins
  (host/install! (reify host/IHostRuntime (nats-connection [_] ::first)))
  (host/install! (reify host/IHostRuntime (nats-connection [_] ::second)))
  (is (= ::second (host/live-nats-connection))))

(deftest uninstall-restores-the-degraded-host
  (host/install! (reify host/IHostRuntime (nats-connection [_] ::conn)))
  (host/uninstall!)
  (is (false? (host/installed?)))
  (is (nil? (host/live-nats-connection))))

(deftest a-non-host-is-refused-at-install-time
  (testing "installing garbage must fail where it happens, not at first use"
    (is (thrown? clojure.lang.ExceptionInfo (host/install! {:not "a host"})))))

(deftest the-hive-mcp-adapter-installs-without-hive-mcp-present
  (testing "the adapter resolves the host var late; off-host it answers nil
            rather than throwing FileNotFoundException at install time"
    (is (= :installed (adapter/install!)))
    (is (true? (host/installed?)))
    (is (nil? (host/live-nats-connection)))))

(deftest every-mount-path-injects-the-host-not-just-the-legacy-loader
  (testing "the record's initialize! must install the host runtime

           Read from source rather than by booting the addon, because
           initialize! starts schedulers and registers a headless backend; the
           fact under test is the WIRING, and the wiring is what regressed.

           It regressed because `install!` lived only in
           hive-agent.init/init-as-addon!, one of two mount paths. A host that
           mounts through hive-addon's mounter calls initialize! and never
           touches that namespace, so the port stayed empty: measured
           2026-09-05 in the live coordinator, `installed?` was false while
           the addon was mounted, ling-wave was routing and nats-server was up.
           The latch then failed with \"no NATS connection\", which reads like
           a NATS fault and is not one."
    (let [src (slurp (io/resource "hive_agent/addon.clj"))
          initialize-form (second (str/split src #"\(initialize!"))]
      (is (some? initialize-form) "addon.clj no longer defines initialize!")
      (is (str/includes?
           initialize-form "hive-agent.host.hive-mcp/install!")
          "initialize! must install the host runtime, or a mounter that does
           not go through hive-agent.init leaves the NATS port empty"))))
