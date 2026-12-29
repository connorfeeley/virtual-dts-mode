;;; virtual-dts-mode.el --- Major mode for Device Tree binary files  -*- lexical-binding: t; -*-
;;
;; Copyright (©) 2022 Connor Feeley <git@cfeeley.org>
;;
;; Author: Connor Feeley <git@cfeeley.org>
;; Maintainer: Connor Feeley <git@cfeeley.org>
;; Created: December 8, 2022
;; Modified: March 31, 2023
;; Version: 1.1.0
;; Keywords: dts, languages, tools, unix, hardware
;; Homepage: https://sr.ht/~cfeeley/virtual-dts-mode/
;; Package-Requires: ((emacs "26.1") (dts-mode "1.0"))
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Description:
;;
;; This package provides an auto major mode to view device tree binary files
;; by decompiling them into their equivalent device tree source files.
;;
;;; License:
;;
;; Permission is hereby granted, free of charge, to any person
;; obtaining a copy of this software and associated documentation
;; files (the "Software"), to deal in the Software without
;; restriction, including without limitation the rights to use, copy,
;; modify, merge, publish, distribute, sublicense, and/or sell copies
;; of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be
;; included in all copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
;; BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
;; ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
;; CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.
;;
;;; Code:

;;; ----------------------------------------------------------------------------
;;; Customization options
;;; ----------------------------------------------------------------------------
(defgroup virtual-dts nil
  "Major mode for viewing Device Tree binary files."
  :prefix "virtual-dts-"
  :group 'hardware)
(defcustom virtual-dts-show-stderr nil
  "If the standard error output of `dtc' should be displayed."
  :type 'boolean
  :group 'virtual-dts)
(defcustom virtual-dts-readonly nil
  "When non-nil, open virtual-dts buffers read-only by default."
  :type 'boolean
  :group 'virtual-dts)

(defvar-local virtual-dts--saving nil
  "Non-nil while a virtual-dts buffer is being saved.")
(defvar-local virtual-dts-saved-position nil
  "Buffer position to restore after saving a virtual-dts buffer.")
(defvar-local virtual-dts--dtb-buffer nil
  "Temporary dtb buffer produced during the current save.")

;;;###autoload
(defun virtual-dts-buffer (file)
  "Convert a `dtb' FILE to a `dts' buffer."
  ;; Invoke `dtc', ensuring all output is read
  (let* ((dtb-buffer (find-file-noselect file))
         (dtb-base-name (file-name-base file))
         (stdout (generate-new-buffer (format " *%s.dts<stdout>" dtb-base-name)))
         (stderr (generate-new-buffer (format " *%s.dts<stderr>" dtb-base-name)))
         process
         stderr-process)
    (unwind-protect
        (progn
          (setq process
                (make-process :name "dtc"
                              :command (list "dtc" "-I" "dtb" "-O" "dts"
                                             (file-local-name (buffer-file-name dtb-buffer)))
                              :buffer stdout
                              :stderr stderr
                              :file-handler t
                              :noquery t))
          (setq stderr-process (get-buffer-process stderr))
          (unless (and process stderr-process)
            (error "Process unexpectedly nil"))
          (set-process-sentinel process #'ignore)
          (set-process-sentinel stderr-process #'ignore)
          (while (process-live-p process)
            (accept-process-output process 0.1))
          (while (process-live-p stderr-process)
            (accept-process-output stderr-process 0.1))
          (let ((status (process-exit-status process)))
            (unless (eql status 0)
              (user-error "dtc failed for %s: %s"
                          file
                          (string-trim (with-current-buffer stderr
                                         (buffer-string))))))
          (let ((dts-buffer (generate-new-buffer (format "*%s.dts" dtb-base-name))))
            (with-current-buffer stdout
              (append-to-buffer dts-buffer (point-min) (point-max)))
            (with-current-buffer stderr
              (when virtual-dts-show-stderr
                (display-message-or-buffer (buffer-string)))
              (save-excursion
                (goto-char (point-min))
                (insert "\n")
                (while (not (eobp))
                  (beginning-of-line)
                  (insert "// ")
                  (forward-line 1)))
              (append-to-buffer dts-buffer (point-min) (point-max)))
            dts-buffer))
      (when (and process (process-live-p process))
        (delete-process process))
      (when (and stderr-process (process-live-p stderr-process))
        (delete-process stderr-process))
      (when (buffer-live-p stdout)
        (kill-buffer stdout))
      (when (buffer-live-p stderr)
        (kill-buffer stderr)))))

;;;###autoload
(defun virtual-dts-to-dtb (buffer)
  "Convert a `dts' BUFFER back to a `dtb' buffer."
  ;; Invoke `dtc', ensuring all output is read
  (let* ((dtb-base-name (file-name-base (buffer-file-name buffer)))
         (stdout (generate-new-buffer (format " *%s.dtb<stdout>" dtb-base-name)))
         (stderr (generate-new-buffer (format " *%s.dtb<stderr>" dtb-base-name)))
         process
         stderr-process)
    (with-current-buffer stdout
      (set-buffer-multibyte nil))
    (unwind-protect
        (progn
          (setq process
                (make-process :name "dtc"
                              :command (list "dtc" "-@" "-I" "dts" "-O" "dtb" "-")
                              :buffer stdout
                              :stderr stderr
                              :coding 'binary
                              :connection-type 'pipe
                              :file-handler t
                              :noquery t))
          (setq stderr-process (get-buffer-process stderr))
          (unless (and process stderr-process)
            (error "Process unexpectedly nil"))
          (set-process-sentinel process #'ignore)
          (set-process-sentinel stderr-process #'ignore)
          (with-current-buffer buffer
            (process-send-region process (point-min) (point-max)))
          (process-send-eof process)
          (while (process-live-p process)
            (accept-process-output process 0.1))
          (while (process-live-p stderr-process)
            (accept-process-output stderr-process 0.1))
          (let ((status (process-exit-status process)))
            (unless (eql status 0)
              (user-error "dtc failed: %s"
                          (string-trim (with-current-buffer stderr
                                         (buffer-string))))))
          (with-current-buffer stderr
            (when virtual-dts-show-stderr
              (display-message-or-buffer (buffer-string))))
          (let ((dtb-buffer (generate-new-buffer (format "*%s.dtb" dtb-base-name))))
            (with-current-buffer dtb-buffer
              (set-buffer-multibyte nil))
            (with-current-buffer stdout
              (append-to-buffer dtb-buffer (point-min) (point-max)))
            (with-current-buffer dtb-buffer
              (setq-local buffer-file-coding-system 'no-conversion)
              (set-buffer-modified-p nil))
            dtb-buffer))
      (when (and process (process-live-p process))
        (delete-process process))
      (when (and stderr-process (process-live-p stderr-process))
        (delete-process stderr-process))
      (when (buffer-live-p stdout)
        (kill-buffer stdout))
      (when (buffer-live-p stderr)
        (kill-buffer stderr)))))

;;;###autoload
(defun virtual-dts ()
  "Decompile then view the equivalent `dts' for the current buffer."
  (interactive)

  ;; Generate the equivalent `dts' for the current `dtb' buffer and switch to it
  (switch-to-buffer (virtual-dts-buffer (buffer-file-name (current-buffer)))))

;;;###autoload
(defun virtual-dts-to-dtb-before-save ()
  "Prepare the current dts buffer to be written as a dtb."
  (setq-local file-precious-flag t)
  (when (buffer-live-p virtual-dts--dtb-buffer)
    (kill-buffer virtual-dts--dtb-buffer))
  (setq-local virtual-dts--dtb-buffer nil)
  (setq-local virtual-dts-saved-position (point))
  (setq-local virtual-dts--saving t))

(defun virtual-dts--write-region-annotate (start _end)
  "Supply dtb bytes to `write-region' when saving a whole dts buffer."
  (when (and virtual-dts--saving (null start))
    (setq-local virtual-dts--saving nil)
    (setq-local virtual-dts--dtb-buffer (virtual-dts-to-dtb (current-buffer)))
    (set-buffer virtual-dts--dtb-buffer)
    nil))

;;;###autoload
(defun virtual-dts-to-dtb-after-save ()
  "Restore point and clean up the temporary buffer after saving."
  (setq-local virtual-dts--saving nil)
  (when (buffer-live-p virtual-dts--dtb-buffer)
    (kill-buffer virtual-dts--dtb-buffer))
  (setq-local virtual-dts--dtb-buffer nil)
  (when virtual-dts-saved-position
    (goto-char virtual-dts-saved-position)))

;;;###autoload
(define-derived-mode virtual-dts-mode
  dts-mode "Devicetree (virtual)"
  "Major mode for viewing the equivalent `dts' for a `dtb' file."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (let ((dts-buffer (virtual-dts-buffer (buffer-file-name (current-buffer)))))
      (unwind-protect
          (insert-buffer-substring dts-buffer)
        (when (buffer-live-p dts-buffer)
          (kill-buffer dts-buffer))))
    (set-buffer-modified-p nil)
    (setq-local buffer-file-coding-system 'no-conversion)
    (setq buffer-read-only virtual-dts-readonly))

  (add-hook 'change-major-mode-hook #'virtual-dts-mode-exit nil t)
  (add-hook 'before-save-hook #'virtual-dts-to-dtb-before-save nil t)
  (add-hook 'write-region-annotate-functions #'virtual-dts--write-region-annotate nil t)
  (add-hook 'after-save-hook #'virtual-dts-to-dtb-after-save nil t))

;;;###autoload
(defun virtual-dts-mode-exit ()
  "Restore virtual-dts-mode when switching to another mode."
  (when (and (buffer-modified-p)
             (not (yes-or-no-p "Discard unsaved changes in virtual-dts buffer? ")))
    (user-error "Mode change cancelled"))
  (remove-hook 'change-major-mode-hook #'virtual-dts-mode-exit t)

  (let ((inhibit-read-only t)
        (coding-system-for-read 'no-conversion))
    (erase-buffer)
    (insert-file-contents (buffer-file-name))
    (set-buffer-modified-p nil)
    (setq buffer-read-only nil)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.\\(?:dtb\\|dtbo\\)\\'" . virtual-dts-mode))

(provide 'virtual-dts-mode)
;;; virtual-dts-mode.el ends here
