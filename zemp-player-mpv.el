;;; zemp-player-mpv.el --- zemp mpv -*- lexical-binding: t; -*-

;; Copyright (C) 2022 GZJ

;; Author: GZJ <gzj00@outlook.com>
;; Keywords: music player

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; zemp mpv backend.

;;; Code:

(declare-function zemp--send "zemp" (command))
(defvar zemp-player-process)
(defvar zemp-player-paused)

(require 'cl-lib)
(require 'json)
(declare-function zemp--report "zemp" (player key value))
(declare-function zemp--read-lines "zemp" (proc text handler))

(defconst zemp-mpv--properties
  '(("time-pos" . :position) ("duration" . :duration)
    ("volume" . :volume) ("pause" . :paused)))

(defun zemp-mpv--reply (conn line)
  (when-let* ((player (process-get conn 'player))
              ((eq player zemp-player-process))
              (event (ignore-errors (json-parse-string line :object-type 'alist)))
              ((equal (alist-get 'event event) "property-change"))
              (key (cdr (assoc (alist-get 'name event) zemp-mpv--properties))))
    (let ((value (alist-get 'data event)))
      (cond ((eq key :paused) (zemp--report player key (eq value t)))
            ((numberp value)
             (unless (and (eq key :position)
                          (equal (process-get player 'second) (floor value)))
               (when (eq key :position) (process-put player 'second (floor value)))
               (zemp--report player key value)))))))

(defun zemp-mpv--filter (conn text)
  (zemp--read-lines conn text #'zemp-mpv--reply))

(defun zemp-mpv--windows-pipe (id)
  "Relay bytes both ways using one background process per track."
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "ZEMP_PIPE" id)
    (make-process
     :name "zemp-mpv-pipe" :noquery t :connection-type 'pipe
     :coding 'utf-8-unix :filter #'zemp-mpv--filter
     :command
     (list "powershell.exe" "-NoProfile" "-NonInteractive" "-Command"
           (concat "$ErrorActionPreference='Stop';"
                   "$p=[IO.Pipes.NamedPipeClientStream]::new('.',"
                   "$env:ZEMP_PIPE,[IO.Pipes.PipeDirection]::InOut,"
                   "[IO.Pipes.PipeOptions]::Asynchronous);"
                   "try{$p.Connect(5000);"
                   "$out=$p.CopyToAsync([Console]::OpenStandardOutput());"
                   "$src=[Console]::OpenStandardInput().CopyToAsync($p);"
                   "[void][Threading.Tasks.Task]::WaitAny([Threading.Tasks.Task[]]@($src,$out))"
                   "}finally{$p.Dispose()}")))))

(defun zemp-mpv--connect (player id attempts)
  (when (and (process-live-p player)
             (or (= attempts 0) (eq player zemp-player-process)))
    (condition-case err
        (let ((conn (if (eq system-type 'windows-nt)
                        (zemp-mpv--windows-pipe id)
                      (make-network-process
                       :name "zemp-mpv-ipc" :family 'local :noquery t
                       :service (process-get player 'socket)
                       :coding 'utf-8-unix :filter #'zemp-mpv--filter))))
          (process-put player 'ipc conn)
          (process-put conn 'player player)
          (cl-loop for property in zemp-mpv--properties for i from 1
                   do (process-send-string
                       conn (format "{\"command\":[\"observe_property\",%d,\"%s\"]}\n"
                                    i (car property)))))
      (file-error
       (if (< attempts 50)
           (process-put player 'status-timer
                        (run-at-time 0.1 nil #'zemp-mpv--connect player id (1+ attempts)))
         (message "mpv IPC unavailable: %s" (error-message-string err)))))))

(defun zemp-player-start (track)
  (let* ((win (eq system-type 'windows-nt))
         (id (format "zemp-%s-%x" (emacs-pid) (random most-positive-fixnum)))
         (socket (if win (concat "\\\\.\\pipe\\" id)
                   (expand-file-name id temporary-file-directory)))
         (proc (make-process :name "zemp-mpv" :connection-type 'pipe
                             :command (list "mpv" "--no-config" "--no-loop-file"
                                            "--no-video" "--force-window=no"
                                            (concat "--input-ipc-server=" socket) "--" track))))
    (unless win (process-put proc 'socket socket))
    (zemp-mpv--connect proc id 0)
    proc))

(defun zemp-player-send-cmd (cmd)
  (let ((conn (process-get zemp-player-process 'ipc)))
    (unless (and conn (process-live-p conn)) (user-error "mpv IPC unavailable"))
    (process-send-string conn (concat cmd "\n"))))

(defun zemp-seek-percent (percent)
  (zemp--send (format "{\"command\":[\"seek\",%.2f,\"absolute-percent\"]}" percent)))

(defun zemp-resume()
  (interactive)
  (zemp--send "{\"command\": [\"set_property\", \"pause\", false]}")
  (setq zemp-player-paused nil)
  )

(defun zemp-pause()
  (interactive)
  (zemp--send "{\"command\": [\"set_property\", \"pause\", true]}")
  (setq zemp-player-paused t)
  )

(defun zemp-seek-forward()
  (interactive)
  (zemp--send "{\"command\": [\"seek\", 10, \"relative\"]}")
  )

(defun zemp-seek-back()
  (interactive)
  (zemp--send "{\"command\": [\"seek\", -10, \"relative\"]}")
  )

(defun zemp-volumn (num)
  (interactive "nVolume: ")
  (zemp--send (format "{\"command\": [\"set_property\", \"volume\", %s]}" num))
  )

(defun zemp-volumn-decrease ()
  (interactive)
  (zemp--send "{\"command\": [\"add\", \"volume\", -10]}")
  )

(defun zemp-volumn-increase ()
  (interactive)
  (zemp--send "{\"command\": [\"add\", \"volume\", 10]}")
  )

(provide 'zemp-player-mpv)
;;; zemp-player-mpv.el ends here
