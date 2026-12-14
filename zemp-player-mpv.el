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

(defun zemp-player-start (track)
  (let* ((win (eq system-type 'windows-nt))
         (id (format "zemp-%s-%x" (emacs-pid) (random most-positive-fixnum)))
         (socket (if win (concat "\\\\.\\pipe\\" id)
                   (expand-file-name id temporary-file-directory)))
         (proc (make-process :name "zemp-mpv" :connection-type 'pipe
                             :command (list "mpv" "--no-config" "--no-loop-file"
                                            "--no-video" "--force-window=no"
                                            (concat "--input-ipc-server=" socket) "--" track))))
    (process-put proc 'endpoint socket)
    (unless win (process-put proc 'socket socket))
    proc))

(defun zemp-player-send-cmd (cmd)
  (let ((endpoint (process-get zemp-player-process 'endpoint)))
    (if (eq system-type 'windows-nt)
        (with-temp-buffer
          (insert cmd "\n")
          (let ((coding-system-for-write 'utf-8-unix)
                (process-environment (copy-sequence process-environment)))
            (setenv "ZEMP_PIPE" (substring endpoint (length "\\\\.\\pipe\\")))
            (unless (zerop (call-process-region
                            (point-min) (point-max) "powershell.exe" nil nil nil
                            "-NoProfile" "-NonInteractive" "-Command"
                            (concat "$ErrorActionPreference='Stop';"
                                    "$p=[IO.Pipes.NamedPipeClientStream]::new('.',"
                                    "$env:ZEMP_PIPE,[IO.Pipes.PipeDirection]::Out);"
                                    "try{$p.Connect(800);[Console]::OpenStandardInput().CopyTo($p)}"
                                    "finally{$p.Dispose()}")))
              (user-error "mpv IPC unavailable"))))
      (let ((conn (make-network-process :name "zemp-ipc" :family 'local
                                        :service endpoint :coding 'utf-8-unix)))
        (unwind-protect (process-send-string conn (concat cmd "\n"))
          (delete-process conn))))))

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
