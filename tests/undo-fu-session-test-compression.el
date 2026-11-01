;;; undo-fu-session-test-compression.el --- Test updating compression -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2026  Campbell Barton

;; Author: Campbell Barton <ideasman42@gmail.com>

;; URL: https://codeberg.org/ideasman42/emacs-undo-fu-session
;; Keywords: convenience
;; Version: 0.1
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:

;; Tests for `undo-fu-session-compression-update'.
;;

;;; Usage

;;
;; To test this file run:
;;
;;     `emacs -batch -l tests/undo-fu-session-test-compression.el -f ert-run-tests-batch-and-exit'
;;

;;; Code:

;; ---------------------------------------------------------------------------
;; Setup Environment

(add-to-list 'load-path (file-name-directory load-file-name))
(require 'cl-lib)
(require 'ert)
(require 'undo-fu-session-test)

;; Tests use a temporary directory.
(setq undo-fu-session-ignore-temp-files nil)


;; ---------------------------------------------------------------------------
;; Internal Macros

(defmacro undo-fu-session-test--with-compression-dir (&rest body)
  "Run BODY with an empty session directory, using `gz' compression."
  (declare (indent 0))
  `(undo-fu-session-test--with-temp-dir
    ;; Don't touch the user's home directory.
    undo-fu-session-directory
    (let ((undo-fu-session-compression 'gz)
          (jka-compr-verbose nil))
      ,@body)))


;; ---------------------------------------------------------------------------
;; Internal Functions

(defun undo-fu-session-test--session-path (name)
  "Return the path of NAME in the session directory."
  (declare (important-return-value t))
  (file-name-concat undo-fu-session-directory name))

(defun undo-fu-session-test--sessions-write (sessions)
  "Write SESSIONS, a list of (NAME CONTENTS TIME) elements.
The compression used is based on the extension of NAME.

When CONTENTS is `invalid' the file fails to decompress.
This isn't supported for the `bz2' extension, as `jka-compr' ignores
the exit code `bzip2' uses for invalid data."
  (declare (important-return-value nil))
  (undo-fu-session--with-auto-compression-mode
   (pcase-dolist (`(,name ,contents ,time) sessions)
     (let ((filepath (undo-fu-session-test--session-path name)))
       (cond
        ((eq contents 'invalid)
         (let ((file-name-handler-alist nil))
           (write-region "invalid" nil filepath nil 0)))
        (t
         (write-region contents nil filepath nil 0)))
       (set-file-times filepath time)))))

(defun undo-fu-session-test--sessions-read ()
  "Return all sessions, see `undo-fu-session-test--sessions-write' for the format."
  (declare (important-return-value t))
  (undo-fu-session--with-auto-compression-mode
   (mapcar
    (lambda (name)
      (let ((filepath (undo-fu-session-test--session-path name)))
        (list
         name
         (condition-case nil
             (with-temp-buffer
               (insert-file-contents filepath)
               (buffer-string))
           (compression-error
            'invalid))
         (time-convert (file-attribute-modification-time (file-attributes filepath)) 'integer))))
    (directory-files undo-fu-session-directory nil directory-files-no-dot-files-regexp))))

(defun undo-fu-session-test--compression-update ()
  "Update compression, returning a list of the messages shown."
  (declare (important-return-value nil))
  (let ((messages (list))
        ;; Before Emacs 30 `ert' enables this, so its debugger would fail the test
        ;; before `condition-case-unless-debug' handles the error.
        (debug-on-error nil))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest args)
                 (when (car args)
                   (push (apply #'format-message args) messages)))))
      (undo-fu-session-compression-update))
    (nreverse messages)))

(defun undo-fu-session-test--compression-update-summary ()
  "Update compression, returning the last message.
This is the only message which remains visible in the echo area."
  (declare (important-return-value t))
  (car (last (undo-fu-session-test--compression-update))))

(defun undo-fu-session-test--file-create (contents)
  "Create a file to edit containing CONTENTS, returning its path."
  (declare (important-return-value t))
  ;; Use a sub-directory, as every file in the session directory is converted.
  (let ((filename (undo-fu-session-test--session-path "files/test.txt"))
        (coding-system-for-write 'utf-8-unix))
    (make-directory (file-name-directory filename))
    (write-region contents nil filename nil 0)
    filename))


;; ---------------------------------------------------------------------------
;; Tests

(ert-deftest undo-fu-session-test-compression-convert ()
  "Test converting keeps the contents & modification time."
  (undo-fu-session-test--with-compression-dir
    (undo-fu-session-test--sessions-write '(("a.el" "data" 1000)))
    (let ((summary (undo-fu-session-test--compression-update-summary)))
      (should (string-prefix-p "Completed 1 file(s)" summary))
      (should (string-suffix-p "removed 0 stale file(s)" summary)))
    (should (equal (undo-fu-session-test--sessions-read) '(("a.gz" "data" 1000))))))

(ert-deftest undo-fu-session-test-compression-convert-uncompressed ()
  "Test converting to uncompressed files, leaving existing files as-is."
  (undo-fu-session-test--with-compression-dir
    (undo-fu-session-test--sessions-write '(("a.gz" "data" 1000) ("b.el" "data" 2000)))
    (let ((undo-fu-session-compression nil))
      (undo-fu-session-test--compression-update))
    (should
     (equal (undo-fu-session-test--sessions-read) '(("a.el" "data" 1000) ("b.el" "data" 2000))))))

(ert-deftest undo-fu-session-test-compression-destination-newer ()
  "Test newer undo data isn't replaced with stale data."
  (undo-fu-session-test--with-compression-dir
    (undo-fu-session-test--sessions-write '(("a.el" "old" 1000) ("a.gz" "new" 2000)))
    (let ((summary (undo-fu-session-test--compression-update-summary)))
      (should (string-prefix-p "Completed 0 file(s)" summary))
      (should (string-suffix-p "removed 1 stale file(s)" summary)))
    (should (equal (undo-fu-session-test--sessions-read) '(("a.gz" "new" 2000))))))

(ert-deftest undo-fu-session-test-compression-destination-older ()
  "Test stale undo data is replaced with newer data."
  (undo-fu-session-test--with-compression-dir
    (undo-fu-session-test--sessions-write '(("a.el" "new" 2000) ("a.gz" "old" 1000)))
    (undo-fu-session-test--compression-update)
    (should (equal (undo-fu-session-test--sessions-read) '(("a.gz" "new" 2000))))))

(ert-deftest undo-fu-session-test-compression-destination-same-time ()
  "Test undo data isn't converted again when the modification times match."
  (undo-fu-session-test--with-compression-dir
    ;; Use different contents to detect which file was kept,
    ;; in practice the contents would match.
    (undo-fu-session-test--sessions-write '(("a.el" "source" 1000) ("a.gz" "destination" 1000)))
    (undo-fu-session-test--compression-update)
    (should (equal (undo-fu-session-test--sessions-read) '(("a.gz" "destination" 1000))))))

(ert-deftest undo-fu-session-test-compression-multiple-sources ()
  "Test the newest file is kept when multiple files convert to the same destination."
  (skip-unless (executable-find "bzip2"))
  (undo-fu-session-test--with-compression-dir
    ;; Use both orders, so the result can't depend on the order files are converted.
    (undo-fu-session-test--sessions-write
     '(("a.bz2" "old" 1000) ("a.el" "new" 2000) ("b.bz2" "new" 2000) ("b.el" "old" 1000)))
    (undo-fu-session-test--compression-update)
    (should
     (equal (undo-fu-session-test--sessions-read) '(("a.gz" "new" 2000) ("b.gz" "new" 2000))))))

(ert-deftest undo-fu-session-test-compression-source-invalid ()
  "Test failure to read a file keeps the destination & continues with other files."
  (undo-fu-session-test--with-compression-dir
    (undo-fu-session-test--sessions-write
     '(("a.el" "data" 1000) ("b.xz" invalid 2000) ("b.gz" "old" 1000) ("c.el" "data" 1000)))
    (let ((messages (undo-fu-session-test--compression-update)))
      (should (cl-some (lambda (text) (string-prefix-p "Error: " text)) messages))
      ;; Files that fail must be included in the progress.
      (should
       (equal
        (mapcar
         (lambda (text) (car (split-string text ":")))
         (cl-remove-if-not (lambda (text) (string-prefix-p "File " text)) messages))
        '("File 1 of 3" "File 2 of 3" "File 3 of 3")))
      (should (string-prefix-p "Completed 2 file(s)" (car (last messages)))))
    (should
     (equal
      (undo-fu-session-test--sessions-read)
      '(("a.gz" "data" 1000) ("b.gz" "old" 1000) ("b.xz" invalid 2000) ("c.gz" "data" 1000))))))

(ert-deftest undo-fu-session-test-compression-source-missing ()
  "Test the destination is kept when the source is removed while updating.
Unlikely but possible when another Emacs instance converts the same files."
  (undo-fu-session-test--with-compression-dir
    (undo-fu-session-test--sessions-write '(("a.gz" "data" 1000)))
    (let ((directory-files-orig (symbol-function 'directory-files)))
      (cl-letf (((symbol-function 'directory-files)
                 (lambda (&rest args) (cons "a.el" (apply directory-files-orig args)))))
        ;; Ensure the test is meaningful, the missing file must be used.
        (should (member "File 1 of 1: a.gz" (undo-fu-session-test--compression-update)))))
    (should (equal (undo-fu-session-test--sessions-read) '(("a.gz" "data" 1000))))))

(ert-deftest undo-fu-session-test-compression-interrupt ()
  "Test quitting before converting has finished keeps both files."
  (undo-fu-session-test--with-compression-dir
    (undo-fu-session-test--sessions-write '(("a.el" "new" 2000) ("a.gz" "old" 1000)))
    (should
     (eq
      'quit
      (condition-case nil
          ;; Quit once the new file has been written.
          (cl-letf (((symbol-function 'set-file-times) (lambda (&rest _) (signal 'quit nil))))
            (undo-fu-session-test--compression-update))
        (quit
         'quit))))
    (should
     (equal (undo-fu-session-test--sessions-read) '(("a.el" "new" 2000) ("a.gz" "old" 1000))))

    ;; Updating again must use the newer file.
    (undo-fu-session-test--compression-update)
    (should (equal (undo-fu-session-test--sessions-read) '(("a.gz" "new" 2000))))))

(ert-deftest undo-fu-session-test-compression-remove-error ()
  "Test failure to remove files, updating again must remove them."
  (undo-fu-session-test--with-compression-dir
    (undo-fu-session-test--sessions-write
     '(("a.el" "data" 1000)
       ;; Stale.
       ("b.el" "old" 1000) ("b.gz" "new" 2000)))
    (let* ((delete-file-orig (symbol-function 'delete-file))
           (summary
            (cl-letf (((symbol-function 'delete-file)
                       (lambda (filepath &rest args)
                         (when (string-suffix-p ".el" filepath)
                           (signal 'file-error (list "Removing old name" filepath)))
                         (apply delete-file-orig filepath args))))
              (undo-fu-session-test--compression-update-summary))))
      ;; Files which could not be removed must not be counted.
      (should (string-prefix-p "Completed 0 file(s)" summary))
      (should (string-suffix-p "removed 0 stale file(s)" summary)))
    (should
     (equal
      (undo-fu-session-test--sessions-read)
      '(("a.el" "data" 1000) ("a.gz" "data" 1000) ("b.el" "old" 1000) ("b.gz" "new" 2000))))

    ;; Now the files can be removed.
    (undo-fu-session-test--compression-update)
    (should
     (equal (undo-fu-session-test--sessions-read) '(("a.gz" "data" 1000) ("b.gz" "new" 2000))))))

(ert-deftest undo-fu-session-test-compression-recover-converted ()
  "Test recovering undo data after converting to & from uncompressed files."
  (dolist (compression '((nil . gz) (gz . nil)))
    (ert-info
     ((format "compression: %S" compression))
     (undo-fu-session-test--with-compression-dir
       (undo-fu-session-global-mode)
       ;; Use new-lines & non-ASCII text as converting must not change them.
       ;; Set the encoding so the result doesn't depend on the locale.
       (let* ((contents "-*- coding: utf-8-unix -*-\ncaf\u00e9\nna\u00efve \u65e5\u672c\n")
              (filename (undo-fu-session-test--file-create contents))
              (inhibit-message t))
         (let ((undo-fu-session-compression (car compression)))
           (undo-fu-session-test--with-file-buffer filename
             ;; Delete the text, so it's stored in the undo data.
             (goto-char (point-min))
             (forward-line 1)
             (delete-region (point) (point-max))
             (undo-boundary)
             (save-buffer)))
         (let ((undo-fu-session-compression (cdr compression)))
           (undo-fu-session-test--compression-update)
           (undo-fu-session-test--with-file-buffer filename
             (should-not (equal (buffer-string) contents))
             (should (consp buffer-undo-list))
             (undo-only 1)
             (should (equal (buffer-string) contents)))))))))

(ert-deftest undo-fu-session-test-compression-recover-newer ()
  "Test recovering undo data saved after changing the compression."
  (undo-fu-session-test--with-compression-dir
    (undo-fu-session-global-mode)
    (let ((filename (undo-fu-session-test--file-create "text\n"))
          (inhibit-message t))
      ;; Save before & after changing the compression,
      ;; the undo data from before doesn't match the file.
      (dolist (undo-fu-session-compression '(nil gz))
        (undo-fu-session-test--with-file-buffer filename
          (goto-char (point-max))
          (insert (format "%S\n" undo-fu-session-compression))
          (undo-boundary)
          (save-buffer)
          ;; Ensure the test is meaningful.
          (should (file-exists-p (undo-fu-session--make-file-name filename)))))

      (undo-fu-session-test--compression-update)
      (undo-fu-session-test--with-file-buffer filename
        (should (equal (buffer-string) "text\nnil\ngz\n"))
        (should (consp buffer-undo-list))
        (undo-only 1)
        (should (equal (buffer-string) "text\nnil\n"))))))

(provide 'undo-fu-session-test-compression)
;; Local Variables:
;; fill-column: 99
;; indent-tabs-mode: nil
;; elisp-autofmt-load-packages-local: ("./undo-fu-session-test.el")
;; End:
;;; undo-fu-session-test-compression.el ends here
