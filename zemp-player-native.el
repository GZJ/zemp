;;; zemp-player-native.el --- In-process miniaudio backend -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Code:
(declare-function zemp-native--call "ext:zemp-native" (operation value))
(declare-function zemp-stop "zemp" ())
(declare-function zemp--report "zemp" (player key value))
(defvar zemp-active-buffer)
(defvar zemp-player-process)
(defvar zemp-player-state)
(defvar zemp-play-mode)
(defvar zemp-play-mode-table)

(defvar zemp-native-volume 70 "Native playback volume, in percent.")
(defconst zemp-native--dir
  (file-name-directory (or load-file-name (locate-library "zemp-player-native"))))

(defun zemp-native--path ()
  (unless (and module-file-suffix (fboundp 'module-load))
    (user-error "Native playback needs Emacs built with --with-modules"))
  (expand-file-name (concat "zemp-native" module-file-suffix)
                    (expand-file-name (concat "zemp/native-v1/" system-configuration)
                                      user-emacs-directory)))

(defun zemp-native-install (file checksum)
  "Install a trusted local module FILE after verifying its SHA-256 CHECKSUM."
  (interactive "fTrusted Zemp module: \nsExpected SHA-256: ")
  (let ((target (zemp-native--path)))
    (when (fboundp 'zemp-native--call)
      (user-error "Restart Emacs and install before first playback"))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (unless (equal (downcase (string-trim checksum)) (secure-hash 'sha256 (current-buffer)))
        (user-error "Zemp module checksum mismatch"))
      (make-directory (file-name-directory target) t)
      (let ((coding-system-for-write 'no-conversion))
        (write-region (point-min) (point-max) target nil nil nil 'ask)))
    (message "Installed %s" target)))

(defun zemp-native--load ()
  (unless (fboundp 'zemp-native--call)
    (let* ((installed (zemp-native--path))
           (local (expand-file-name (file-name-nondirectory installed) zemp-native--dir))
           (file (if (file-readable-p installed) installed local)))
      (unless (file-readable-p file)
        (user-error "Use M-x zemp-native-install or M-x zemp-player-package-set"))
      (module-load file))))

(defun zemp-native--close (timer)
  (cancel-timer timer)
  (zemp-native--call 'close nil)
  (remove-hook 'kill-emacs-hook #'zemp-stop))

(defun zemp-native--status ()
  (pcase-let ((`(,position ,duration ,ended) (zemp-native--call 'status nil)))
    (setq zemp-player-state (list :position position :duration (and (> duration 0) duration)
                                  :volume zemp-native-volume))
    ended))

(defun zemp-native--poll (timer)
  (when (eq timer zemp-player-process)
    (condition-case err
        (if (zemp-native--status)
            (funcall (cdr (assq zemp-play-mode zemp-play-mode-table)) timer "finished")
          (when (buffer-live-p zemp-active-buffer)
            (with-current-buffer zemp-active-buffer (force-mode-line-update))))
      (error
       (when (eq timer zemp-player-process) (zemp-stop))
       (message "Native playback: %s" (error-message-string err))))))

(defun zemp-player-start (track)
  (when (or (file-remote-p track) (not (file-regular-p track)))
    (user-error "Native playback requires a local audio file"))
  (zemp-native--load)
  (let (timer ready)
    (unwind-protect
        (progn
          (zemp-native--call 'open track)
          (zemp-native--call 'volume (/ zemp-native-volume 100.0))
          (zemp-native--call 'start nil)
          (zemp-native--status)
          (setq timer (run-at-time 0.25 0.25 (lambda () (zemp-native--poll timer))))
          (add-hook 'kill-emacs-hook #'zemp-stop)
          (setq ready t)
          timer)
      (unless ready
        (when timer (cancel-timer timer))
        (zemp-native--call 'close nil)))))

(defun zemp-native--check ()
  (unless (timerp zemp-player-process) (user-error "No native track playing")))

(defun zemp-player-send-cmd (cmd)
  (zemp-native--check)
  (zemp-native--call cmd nil))

(defun zemp-pause ()
  (interactive)
  (zemp-player-send-cmd 'pause)
  (zemp--report zemp-player-process :paused t))

(defun zemp-resume ()
  (interactive)
  (zemp-player-send-cmd 'start)
  (zemp--report zemp-player-process :paused nil))

(defun zemp-native--seek (seconds)
  (zemp-native--check)
  (let ((duration (plist-get zemp-player-state :duration)))
    (zemp-native--call 'seek (float (max 0 (min seconds (or duration seconds)))))))

(defun zemp-seek-percent (percent)
  (zemp-native--check)
  (let ((duration (plist-get zemp-player-state :duration)))
    (unless duration (user-error "Unknown track duration"))
    (zemp-native--seek (* duration (/ percent 100.0)))))

(defun zemp-seek-forward ()
  (interactive)
  (zemp-native--seek (+ 10 (or (plist-get zemp-player-state :position) 0))))

(defun zemp-seek-back ()
  (interactive)
  (zemp-native--seek (- (or (plist-get zemp-player-state :position) 0) 10)))

(defun zemp-volumn (num)
  (interactive "nVolume: ")
  (zemp-native--check)
  (let ((volume (min 100 (max 0 num))))
    (zemp-native--call 'volume (/ volume 100.0))
    (setq zemp-native-volume volume)
    (zemp--report zemp-player-process :volume volume)))

(defun zemp-volumn-decrease ()
  (interactive)
  (zemp-volumn (- zemp-native-volume 10)))

(defun zemp-volumn-increase ()
  (interactive)
  (zemp-volumn (+ zemp-native-volume 10)))

(provide 'zemp-player-native)
;;; zemp-player-native.el ends here
