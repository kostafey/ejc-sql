(ns ejc-sql.watchdog-test
  (:require [clojure.test :refer :all]
            [ejc-sql.process :as process]
            [ejc-sql.watchdog :as watchdog])
  (:import [java.io PipedInputStream PipedOutputStream]
           [java.lang ProcessHandle]))

(defn- parent-pid []
  (.pid ^ProcessHandle (.get (.parent (ProcessHandle/current)))))

(use-fixtures :each (fn [f]
                      (reset! watchdog/watching nil)
                      (try (f) (finally (reset! watchdog/watching nil)))))

(deftest ancestor-test
  (is (process/ancestor? (parent-pid)))
  (is (not (process/ancestor? (process/pid))))
  (is (not (process/ancestor? -1))))

(deftest watch-emacs-test
  (testing "No PID, or not an ancestor: not watched."
    (with-redefs [process/on-parent-exit! (fn [_] (throw (Exception. "watched")))]
      (is (nil? (watchdog/watch-emacs! nil)))
      (is (nil? (watchdog/watch-emacs! (process/pid))))))
  (testing "An ancestor: the parent is watched, once."
    (let [exits (atom 0)
          watched (atom [])]
      (with-redefs [process/on-parent-exit! (fn [f] (swap! watched conj f) true)
                    watchdog/exit! #(swap! exits inc)]
        (is (= :parent (watchdog/watch-emacs! (parent-pid))))
        (is (= :parent (watchdog/watch-emacs! (parent-pid))))
        (is (= 1 (count @watched)))
        ((first @watched))
        (is (= 1 @exits)))))
  (testing "Before Java 9, the standard input is watched."
    (reset! watchdog/watching nil)
    (let [watched (atom 0)]
      (with-redefs [watchdog/process-fn (constantly nil)
                    watchdog/watch-stdin! (fn [_] (swap! watched inc) true)]
        (is (= :stdin (watchdog/watch-emacs! 1)))
        (is (= :stdin (watchdog/watch-emacs! 1)))
        (is (= 1 @watched))))))

(defn- stdin-exits?
  "Watch a pipe, close it after `ms`, and check if the JVM would exit."
  [ms]
  (let [exited (promise)
        in (PipedInputStream.)
        out (PipedOutputStream. in)]
    (with-redefs [watchdog/stdin-grace-ms 200
                  watchdog/exit! #(deliver exited true)]
      (watchdog/watch-stdin! in)
      (.write out (.getBytes "ignored\n"))
      (Thread/sleep (long ms))
      (.close out)
      (deref exited 1000 false))))

(deftest watch-stdin-test
  (testing "The input ends: exit."
    (is (stdin-exits? 400)))
  (testing "The input ends at once: it wasn't Emacs, keep running."
    (is (not (stdin-exits? 0)))))
