;;; zemp-player-mplayer.el --- zemp mplayer -*- lexical-binding: t; -*-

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

;; zemp mplayer backend.

;;; Code:

(declare-function zemp--send "zemp" (command))
(defvar zemp-player-process)
(defvar zemp-player-paused)

(declare-function zemp--report "zemp" (player key value))
(declare-function zemp--read-lines "zemp" (proc text handler))

(defun zemp-mplayer--reply (proc line)
  (when (string-match "^ANS_\\([^=]+\\)=\\(.+\\)$" line)
    (let ((name (match-string 1 line)) (value (match-string 2 line)))
      (if (equal name "pause")
          (zemp--report proc :paused (equal value "yes"))
        (when-let ((key (cdr (assoc name '(("TIME_POSITION" . :position)
                                           ("LENGTH" . :duration)
                                           ("volume" . :volume))))))
          (when (string-match-p "^[0-9]+\\(?:\\.[0-9]+\\)?$" value)
            (zemp--report proc key (string-to-number value))))))))

(defun zemp-mplayer--poll (proc)
  (when (and (eq proc zemp-player-process) (process-live-p proc))
    (process-send-string
     proc (concat "pausing_keep_force get_time_pos\n"
                  "pausing_keep_force get_time_length\n"
                  "pausing_keep_force get_property volume\n"
                  "pausing_keep_force get_property pause\n"))))

(defun zemp-player-start (track)
  (let ((proc (make-process
               :name "zemp-mplayer" :connection-type 'pipe
               :command (list "mplayer" "-slave" "-quiet" "-softvol" track)
               :filter (lambda (p text)
                         (zemp--read-lines p text #'zemp-mplayer--reply)))))
    (process-put proc 'status-timer (run-at-time 0.2 1 #'zemp-mplayer--poll proc))
    proc))

(defun zemp-player-send-cmd (cmd)
  (process-send-string zemp-player-process
                       (if (and zemp-player-paused (string-prefix-p "seek " cmd))
                           (concat "pausing_keep " cmd)
                         cmd)))

(defun zemp-seek-percent (percent)
  (zemp--send (format "seek %.2f 1\n" percent)))

(defun zemp-resume()
  (interactive)
  (zemp--send "pause\n")
  (setq zemp-player-paused nil)
  )

(defun zemp-pause()
  (interactive)
  (zemp--send "pause\n")
  (setq zemp-player-paused t)
  )

(defun zemp-seek-forward()
  (interactive)
  (zemp--send "seek 10\n")
  )

(defun zemp-seek-back()
  (interactive)
  (zemp--send "seek -10\n")
  )

(defun zemp-volumn (num)
  (interactive "nVolume: ")
  (zemp--send (format "pausing_keep_force volume %d 1\n" num))
  )

(defun zemp-volumn-decrease ()
  (interactive)
  (zemp--send "pausing_keep_force volume -10\n")
  )

(defun zemp-volumn-increase ()
  (interactive)
  (zemp--send "pausing_keep_force volume +10\n")
  )

(provide 'zemp-player-mplayer)
;;; zemp-player-mplayer.el ends here
