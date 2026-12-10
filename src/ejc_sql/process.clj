;;; process.clj -- The processes around the JVM, by ProcessHandle.

;;; Copyright © 2026 - Kostafey <kostafey@gmail.com>

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 2, or (at your option)
;;; any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program; if not, write to the Free Software Foundation,
;;; Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.  */

;;; `ProcessHandle' appeared in Java 9, so this namespace doesn't compile on
;;; Java 8: it is loaded only through `requiring-resolve', by
;;; `ejc-sql.watchdog', which falls back to something else when it fails.

(ns ejc-sql.process
  (:import [java.lang ProcessHandle]))

(def ^:private max-depth
  "How far up the process tree to look: a bound for a tree that PID reuse
  turned into a cycle."
  64)

(defn pid
  "The PID of this JVM."
  []
  (.pid (ProcessHandle/current)))

(defn- parent
  "The parent of the process `p`, nil when it's gone."
  ^ProcessHandle [^ProcessHandle p]
  (.orElse (.parent p) nil))

(defn ancestor?
  "Check if the process `ancestor-pid` started this JVM, directly or not."
  [ancestor-pid]
  (->> (iterate parent (parent (ProcessHandle/current)))
       (take max-depth)
       (take-while some?)
       (some #(= (long ancestor-pid) (.pid ^ProcessHandle %)))
       boolean))

(defn on-parent-exit!
  "Call `f`, in a thread of its own, when the parent process of this JVM
  exits. Return false when the parent is gone already, true otherwise."
  [f]
  (if-let [p (parent (ProcessHandle/current))]
    (do
      (.thenRun (.onExit p) ^Runnable f)
      true)
    false))
