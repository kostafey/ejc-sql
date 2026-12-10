;;; watchdog.clj -- Exit the JVM along with the Emacs that started it.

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

;;; clomacs starts the nREPL as `lein repl :headless': a Leiningen JVM,
;;; under cmd.exe on Windows, which runs the nREPL in a JVM of its own.
;;; When Emacs exits, or deletes the process, on Windows the Leiningen
;;; processes end, and the nREPL JVM keeps running with nobody to stop it,
;;; the MCP server port taken. So, once Emacs tells its PID, this JVM
;;; watches its parent and exits after it.
;;;
;;; On Java 9+ that is `ejc-sql.process/on-parent-exit!', and only when the
;;; Emacs is among the ancestors: an nREPL started otherwise, and connected
;;; to from Emacs, is left alone. On Java 8 there is no `ProcessHandle', and
;;; the ancestors can't be checked; there the standard input is watched:
;;; Leiningen gives the nREPL JVM a pipe, which ends when Leiningen does.

(ns ejc-sql.watchdog)

(def stdin-grace-ms
  "The standard input ending this soon after the watch started was ended
  before it, not by Emacs: it wasn't the pipe of Leiningen, and the JVM
  keeps running."
  1000)

(defonce ^{:doc "How the JVM is watched: :parent, :stdin, or nil."}
  watching
  (atom nil))

(defn exit!
  "Exit the JVM: the parent is gone."
  []
  (System/exit 0))

(defn- drain
  "Read `in` till it ends, an error taken for the end."
  [^java.io.InputStream in]
  (try
    (let [buffer (byte-array 1024)]
      (while (not (neg? (.read in buffer)))))
    (catch java.io.IOException _)))

(defn watch-stdin!
  "Call `exit!` when `in`, the standard input, ends, unless it ends within
  `stdin-grace-ms`. Return true."
  [in]
  (let [started (System/currentTimeMillis)]
    (doto (Thread. ^Runnable
                   (fn []
                     (drain in)
                     (when (< stdin-grace-ms
                              (- (System/currentTimeMillis) started))
                       (exit!)))
                   "ejc-sql-watchdog")
      (.setDaemon true)
      (.start))
    true))

(defn- process-fn
  "The function `name` of `ejc-sql.process`, nil before Java 9."
  [name]
  (try
    (requiring-resolve (symbol "ejc-sql.process" name))
    (catch Throwable _ nil)))

(defn watch-emacs!
  "Exit the JVM after its parent process, when the Emacs with `emacs-pid`
  started it. Called by Emacs on every connection, watches once. Return how
  the JVM is watched: :parent, :stdin, or nil when it isn't. Never throw."
  [emacs-pid]
  (try
    (locking watching
      (or @watching
          (reset! watching
                  (when emacs-pid
                    (if-let [ancestor? (process-fn "ancestor?")]
                      (when (and (ancestor? emacs-pid)
                                 ((process-fn "on-parent-exit!") #(exit!)))
                        :parent)
                      (when (and (nil? (System/console)) (watch-stdin! System/in))
                        :stdin))))))
    (catch Throwable _ nil)))
