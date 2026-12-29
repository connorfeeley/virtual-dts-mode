;;; virtual-dts-mode-test.el --- Tests for virtual-dts-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs --batch -l test/virtual-dts-mode-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)

(unless (require 'dts-mode nil t)
  (provide 'dts-mode)
  (defun dts-mode ()
    (interactive)
    (fundamental-mode)))

(add-to-list 'load-path
             (expand-file-name ".."
                               (file-name-directory
                                (or load-file-name buffer-file-name default-directory))))
(require 'virtual-dts-mode)

(defconst virtual-dts-test-dts
  "/dts-v1/;

/ {
\tmodel = \"Test Board\";
\tcompatible = \"test,board\";
};
")

(defmacro virtual-dts-test-with-dir (&rest body)
  `(let ((dir (file-name-as-directory (make-temp-file "virtual-dts-test-" t))))
     (unwind-protect
         (progn ,@body)
       (delete-directory dir t))))

(defun virtual-dts-test-write-dtb (dir)
  (let ((dts-file (expand-file-name "source.dts" dir))
        (dtb-file (expand-file-name "test.dtb" dir)))
    (with-temp-file dts-file
      (insert virtual-dts-test-dts))
    (unless (zerop (call-process "dtc" nil nil nil
                                 "-@" "-I" "dts" "-O" "dtb"
                                 "-o" dtb-file dts-file))
      (error "Failed to compile test dts"))
    dtb-file))

(defun virtual-dts-test-file-bytes (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun virtual-dts-test-auto-mode (name)
  (catch 'found
    (dolist (entry auto-mode-alist)
      (when (and (stringp (car entry))
                 (string-match (car entry) name))
        (throw 'found (cdr entry))))
    nil))

(ert-deftest virtual-dts-mode-saves-valid-dtb ()
  (skip-unless (executable-find "dtc"))
  (virtual-dts-test-with-dir
    (let* ((dtb-file (virtual-dts-test-write-dtb dir))
           (buf (find-file-noselect dtb-file)))
      (unwind-protect
          (with-current-buffer buf
            (should (eq major-mode 'virtual-dts-mode))
            (should-not buffer-read-only)
            (should-not (get-buffer "*test.dts"))
            (goto-char (point-min))
            (search-forward "Test Board")
            (replace-match "Edited Board")
            (save-buffer)
            (should-not (buffer-modified-p))
            (should (eq major-mode 'virtual-dts-mode))
            (should (string-match-p "Edited Board" (buffer-string))))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf)))
      (should (string-prefix-p (unibyte-string #xd0 #x0d #xfe #xed)
                               (virtual-dts-test-file-bytes dtb-file)))
      (let ((out (generate-new-buffer " *dtc-out*")))
        (unwind-protect
            (progn
              (should (zerop (call-process "dtc" nil out nil
                                           "-I" "dtb" "-O" "dts" dtb-file)))
              (with-current-buffer out
                (should (string-match-p "Edited Board" (buffer-string)))))
          (kill-buffer out))))))

(ert-deftest virtual-dts-mode-invalid-dts-aborts-save ()
  (skip-unless (executable-find "dtc"))
  (virtual-dts-test-with-dir
    (let* ((dtb-file (virtual-dts-test-write-dtb dir))
           (original (virtual-dts-test-file-bytes dtb-file))
           (buf (find-file-noselect dtb-file)))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-min))
            (insert "NOT VALID DTS;\n")
            (should-error (save-buffer))
            (should (equal original (virtual-dts-test-file-bytes dtb-file))))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(ert-deftest virtual-dts-mode-readonly-default ()
  (skip-unless (executable-find "dtc"))
  (virtual-dts-test-with-dir
    (let* ((dtb-file (virtual-dts-test-write-dtb dir))
           (buf (find-file-noselect dtb-file)))
      (unwind-protect
          (with-current-buffer buf
            (should-not buffer-read-only)
            (let ((virtual-dts-readonly t))
              (virtual-dts-mode))
            (should buffer-read-only))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(ert-deftest virtual-dts-mode-exit-leaves-writable ()
  (skip-unless (executable-find "dtc"))
  (virtual-dts-test-with-dir
    (let* ((dtb-file (virtual-dts-test-write-dtb dir))
           (buf (find-file-noselect dtb-file)))
      (unwind-protect
          (with-current-buffer buf
            (text-mode)
            (should (eq major-mode 'text-mode))
            (should-not buffer-read-only))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(ert-deftest virtual-dts-mode-auto-mode-anchored ()
  (should (eq 'virtual-dts-mode
              (virtual-dts-test-auto-mode "board.dtb")))
  (should (eq 'virtual-dts-mode
              (virtual-dts-test-auto-mode "board.dtbo")))
  (should-not (eq 'virtual-dts-mode
                  (virtual-dts-test-auto-mode "board.dtb.txt")))
  (should-not (eq 'virtual-dts-mode
                  (virtual-dts-test-auto-mode "/tmp/board.dtb/notes.txt"))))

(ert-deftest virtual-dts-to-dtb-waits-for-slow-dtc ()
  (skip-unless (executable-find "dtc"))
  (virtual-dts-test-with-dir
    (let* ((real-dtc (executable-find "dtc"))
           (fake-bin (expand-file-name "bin" dir))
           (script (expand-file-name "dtc" fake-bin))
           (dts-file (expand-file-name "slow.dts" dir))
           (buf nil)
           (dtb-buffer nil))
      (make-directory fake-bin)
      (with-temp-file script
        (insert (format "#!/bin/sh\nsleep 2\nexec %s \"$@\"\n"
                        (shell-quote-argument real-dtc))))
      (set-file-modes script #o755)
      (with-temp-file dts-file
        (insert virtual-dts-test-dts))
      (setq buf (find-file-noselect dts-file))
      (unwind-protect
          (let ((exec-path (cons fake-bin exec-path)))
            (setq dtb-buffer (virtual-dts-to-dtb buf))
            (with-current-buffer dtb-buffer
              (should (> (buffer-size) 0))))
        (when (buffer-live-p dtb-buffer)
          (kill-buffer dtb-buffer))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(ert-deftest virtual-dts-buffer-signals-on-invalid-dtb ()
  (skip-unless (executable-find "dtc"))
  (virtual-dts-test-with-dir
    (let ((bad-file (expand-file-name "bad.dtb" dir))
          (bad-buf nil))
      (with-temp-file bad-file
        (insert "not a dtb"))
      (setq bad-buf (find-file-noselect bad-file))
      (unwind-protect
          (should-error (virtual-dts-buffer bad-file))
        (when (buffer-live-p bad-buf)
          (with-current-buffer bad-buf (set-buffer-modified-p nil))
          (kill-buffer bad-buf))))))

(provide 'virtual-dts-mode-test)
;;; virtual-dts-mode-test.el ends here
