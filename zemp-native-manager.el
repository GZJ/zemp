;;; zemp-native-manager.el --- Manage verified Zemp binaries -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Code:
(require 'subr-x)
(require 'url-handlers)

(defcustom zemp-native-auto-install t
  "Offer to install the native module on first playback."
  :type 'boolean :group 'zemp)

(defcustom zemp-native-auto-update t
  "Install the module pinned by updated Zemp code after initial approval."
  :type 'boolean :group 'zemp)

;; Pin both the tag and the bytes. Never trust a checksum from the download.
(defconst zemp-native--version "1.2.0")
(defconst zemp-native--assets
  '(("windows-x64.dll" . "dfae1a14999cb40049cf4dc541e4bf2925385262bdf12c327a6a3b4919e61acd")
    ("linux-x64.so" . "734675d4b41903ee095a5340c3a1ab0416c1ec31ad9524f8d1f0e7f8dae6c959")
    ("linux-arm64.so" . "6bbcf4830c5597e089758404dd52c37f91afe5d3b7df298cef6448635a4e6480")
    ("macos-x64.dylib" . "0427d72a62b89a17abb6c7dfbd6083f7870c151e9fb96d2d2169aa597e1f42d3")
    ("macos-arm64.dylib" . "e453c0d08a00038a9c95bda44d8564afb86249af92719f4b1038c3f142110853")))

(defconst zemp-native--dir
  (file-name-directory (or load-file-name (locate-library "zemp-native-manager"))))
(defvar zemp-native--loaded-file nil)
(defvar zemp-native--busy nil)

(defun zemp-native--asset ()
  (let* ((arch (car (split-string system-configuration "-")))
         (cpu (cond ((member arch '("x86_64" "amd64")) "x64")
                    ((member arch '("aarch64" "arm64")) "arm64")))
         (key (pcase system-type
                ('windows-nt (concat "windows-" cpu ".dll"))
                ('gnu/linux (concat "linux-" cpu ".so"))
                ('darwin (concat "macos-" cpu ".dylib")))))
    (or (assoc key zemp-native--assets)
        (user-error "No prebuilt module for %s. Build locally or select mpv/MPlayer"
                    system-configuration))))

(defun zemp-native--root ()
  (unless (and module-file-suffix (fboundp 'module-load))
    (user-error "Native playback needs Emacs built with --with-modules"))
  (expand-file-name (concat "zemp/native-v1/" system-configuration "/")
                    user-emacs-directory))

(defun zemp-native--path ()
  (expand-file-name (concat zemp-native--version "/zemp-native" module-file-suffix)
                    (zemp-native--root)))

(defun zemp-native--local ()
  "Keep working with explicitly installed and source-built modules."
  (let ((name (concat "zemp-native" module-file-suffix)))
    (seq-find #'file-regular-p
              (list (expand-file-name name (zemp-native--root))
                    (expand-file-name name zemp-native--dir)))))

(defun zemp-native--hash (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun zemp-native--verified (target)
  (and (file-regular-p target)
       (equal (zemp-native--hash target) (cdr (zemp-native--asset)))))

(defun zemp-native--fetch (url file &optional large)
  "Fetch URL without sending browser cookies or requiring the GitHub CLI."
  (let ((curl (executable-find "curl")))
    (if curl
        (unless (eq 0 (call-process curl nil nil nil "-q" "--fail" "--silent"
                                    "--location" "--proto" "=https" "--proto-redir"
                                    "=https" "--max-time" (if large "600" "60")
                                    "--max-filesize" (if large "134217728" "16777216")
                                    "--output" file url))
          (user-error "Zemp download failed. Check connectivity and retry"))
      (let ((url-request-extra-headers nil)
            (url-privacy-level 'paranoid))
        (url-copy-file url file t)))))

(defun zemp-native--store (target checksum writer)
  "Write with WRITER, verify bytes, then replace TARGET on the same filesystem."
  (when (and zemp-native--loaded-file
             (file-equal-p zemp-native--loaded-file target))
    (user-error "Restart Emacs and reinstall before playback"))
  (let ((dir (file-name-directory target)))
    (make-directory dir t)
    (let ((tmp (make-temp-file (expand-file-name ".download-" dir))))
      (unwind-protect
          (progn
            (funcall writer tmp)
            (unless (equal (zemp-native--hash tmp) checksum)
              (user-error "Zemp SHA-256 mismatch. Existing module left intact"))
            (rename-file tmp target t))
        (when (file-exists-p tmp) (delete-file tmp)))))
  target)

(defun zemp-native--consent ()
  (expand-file-name "github-approved" (zemp-native--root)))

(defun zemp-native--install (&optional force automatic)
  (when zemp-native--busy (user-error "Native installation already in progress"))
  (let* ((zemp-native--busy t)
         (target (zemp-native--path))
         (asset (zemp-native--asset))
         (consent (zemp-native--consent))
         (approved (file-regular-p consent))
         (url (format "https://github.com/GZJ/zemp/releases/download/native-v%s/zemp-native-%s"
                      zemp-native--version (car asset))))
    (unless (and (not force) (zemp-native--verified target))
      (when (and automatic (file-exists-p target))
        (user-error "Unverified Zemp module. Run M-x zemp-native-reinstall"))
      (when (and automatic (not (if approved zemp-native-auto-update
                                  zemp-native-auto-install)))
        (user-error "Run M-x zemp-native-install or select an external player"))
      (unless (or approved
                  (and (not noninteractive)
                       (yes-or-no-p
                        (format "Allow Zemp to download and run %s from GZJ/zemp and future pinned updates when enabled? "
                                (car asset)))))
        (user-error "Not authorized. Use M-x zemp-player-package-set for external playback"))
      (message "Downloading Zemp native %s (%s)..." zemp-native--version (car asset))
      (zemp-native--store target (cdr asset)
                          (lambda (tmp) (zemp-native--fetch url tmp)))
      (unless approved (write-region "approved\n" nil consent nil 'silent)))
    target))

(defun zemp-native--notice (path)
  (message "Zemp module ready: %s%s" path
           (if (and (fboundp 'zemp-native--call)
                    (not (equal zemp-native--loaded-file path)))
               " (restart Emacs to switch)" ""))
  path)

;;;###autoload
(defun zemp-native-install (&optional file checksum)
  "Install the pinned module. With prefix, verify local FILE against CHECKSUM."
  (interactive (when current-prefix-arg
                 (list (read-file-name "Trusted Zemp module: " nil nil t)
                       (read-string "Expected SHA-256: "))))
  (zemp-native--notice
   (if file
       (let ((path (expand-file-name (concat "zemp-native" module-file-suffix)
                                     (zemp-native--root))))
         (when (file-exists-p (zemp-native--path))
           (user-error "Managed module already installed at %s" (zemp-native--path)))
         (zemp-native--store path (downcase (string-trim checksum))
                             (lambda (tmp) (copy-file file tmp t))))
     (zemp-native--install))))

;;;###autoload
(defun zemp-native-update ()
  "Install the native version required by this Zemp checkout."
  (interactive)
  (zemp-native--notice (zemp-native--install)))

;;;###autoload
(defun zemp-native-reinstall ()
  "Download the pinned module again and verify before replacing it."
  (interactive)
  (zemp-native--notice (zemp-native--install t)))

;;;###autoload
(defun zemp-native-status ()
  "Report module and consent state without loading or downloading anything."
  (interactive)
  (let* ((target (zemp-native--path))
         (state (cond ((zemp-native--verified target) "verified")
                      ((file-exists-p target) "checksum mismatch")
                      ((zemp-native--local) "local build")
                      (t "not installed"))))
    (message "Zemp native %s (%s): %s; loaded: %s; downloads: %s; target: %s"
             zemp-native--version system-configuration state
             (or zemp-native--loaded-file (and (fboundp 'zemp-native--call) "other") "no")
             (if (file-regular-p (zemp-native--consent)) "approved" "ask") target)))

(defun zemp-native--load ()
  (unless (fboundp 'zemp-native--call)
    (let* ((target (zemp-native--path))
           (file (or (and (not (file-exists-p target))
                          (not (file-exists-p (zemp-native--consent)))
                          (zemp-native--local))
                     (zemp-native--install nil t))))
      (module-load file)
      (unless (fboundp 'zemp-native--call) (error "Invalid Zemp module"))
      (setq zemp-native--loaded-file file))))

(provide 'zemp-native-manager)
;;; zemp-native-manager.el ends here
