;;; undo-fu-session-test-markers.el --- Test markers in undo data -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2026  Campbell Barton

;; Author: Campbell Barton <ideasman42@gmail.com>

;; URL: https://codeberg.org/ideasman42/emacs-undo-fu-session
;; Keywords: convenience
;; Version: 0.1
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:

;; Tests for saving & recovering undo data containing markers.
;;

;;; Usage

;;
;; To test this file run:
;;
;;     `emacs -batch -l tests/undo-fu-session-test-markers.el -f ert-run-tests-batch-and-exit'
;;

;;; Code:

;; ---------------------------------------------------------------------------
;; Setup Environment

(add-to-list 'load-path (file-name-directory load-file-name))
(require 'ert)
(require 'org-table)
(require 'undo-fu-session-test)

;; Tests use a temporary directory.
(setq undo-fu-session-ignore-temp-files nil)


;; ---------------------------------------------------------------------------
;; Internal Macros

(defmacro undo-fu-session-test--with-file-buffer (filename &rest body)
  "Run BODY in a buffer visiting FILENAME, recovering its undo data.
The buffer is killed afterwards, discarding unsaved changes."
  (declare (indent 1))
  `(with-current-buffer (find-file-noselect ,filename)
     (unwind-protect
         (progn
           ,@body)
       (set-buffer-modified-p nil)
       (kill-buffer (current-buffer)))))


;; ---------------------------------------------------------------------------
;; Internal Functions

(defun undo-fu-session-test--marker-adjustments-count (tree)
  "Return the number of `(MARKER . ADJUSTMENT)' elements in TREE, at any depth."
  (declare (important-return-value t))
  (let ((count 0))
    (while (consp tree)
      (let ((elem (pop tree)))
        (cond
         ((and (markerp (car-safe elem)) (integerp (cdr elem)))
          (setq count (1+ count)))
         ((consp elem)
          (setq count (+ count (undo-fu-session-test--marker-adjustments-count elem)))))))
    count))

(defun undo-fu-session-test--multi-session-impl (filename-only contents edit-fn)
  "Edit a file over multiple sessions, ensure marker adjustments don't accumulate.
This runs with & without `undo-fu-session-linear'.

FILENAME-ONLY is the name of the file to create, containing CONTENTS.
EDIT-FN is called for each edit, it must record marker adjustments."
  (declare (important-return-value nil))
  (dolist (undo-fu-session-linear '(t nil))
    (ert-info
     ((format "undo-fu-session-linear: %S" undo-fu-session-linear))
     (undo-fu-session-test--with-temp-dir
      ;; Don't touch the user's home directory.
      undo-fu-session-directory

      (undo-fu-session-global-mode)

      (let ((filename (expand-file-name filename-only undo-fu-session-directory))
            (sessions 6)
            (session-edits 2)
            (inhibit-message t))
        (write-region contents nil filename)

        (dotimes (_ sessions)
          (undo-fu-session-test--with-file-buffer filename
            ;; Adjustments from previous sessions must not be recovered.
            (should (zerop (undo-fu-session-test--marker-adjustments-count buffer-undo-list)))
            (dotimes (_ session-edits)
              (funcall edit-fn)
              (undo-boundary))
            ;; Ensure the test is meaningful.
            (should-not (zerop (undo-fu-session-test--marker-adjustments-count buffer-undo-list)))
            (save-buffer)))

        (undo-fu-session-test--with-file-buffer filename
          (should (zerop (undo-fu-session-test--marker-adjustments-count buffer-undo-list)))
          (let ((contents-final (buffer-string)))
            ;; Undo & redo a single step.
            (undo-only 1)
            (undo-boundary)
            (should-not (equal (buffer-string) contents-final))
            (undo-redo 1)
            (undo-boundary)
            (should (equal (buffer-string) contents-final)))
          ;; Undo the edits from every session.
          (undo-only (* sessions session-edits))
          (should (equal (buffer-string) contents))))))))


;; ---------------------------------------------------------------------------
;; Tests

(ert-deftest undo-fu-session-test-markers-encode-skip ()
  "Test encoding skips elements without changing the number of undo steps."
  (with-temp-buffer
    (insert "hello world")
    (let* ((marker (set-marker (make-marker) 2))
           (fn 'undo--wrap-and-run-primitive-undo)
           (undo-list
            (list
             (cons 2 4)
             nil
             (cons "ello" 2)
             (cons marker -1)
             (cons marker -1)
             nil
             ;; Consecutive boundaries must be kept.
             nil
             ;; Nested by `combine-change-calls'.
             (list 'apply 0 1 12 fn 1 12 (list (cons "ello" 2) (cons marker -1) nil (cons 1 12)))
             nil
             ;; Skip the first element of a list.
             (list 'apply 'ignore (list (cons marker -1) 1))
             nil
             ;; Vector elements can't be left out, nil is used instead.
             (list 'apply 'ignore (vector (cons marker -1) 1))
             nil
             ;; Other uses of markers must be kept.
             (list 'apply 'ignore marker (copy-marker 3 t) (list marker "x"))
             nil
             (cons 1 12)))
           (expect
            (list
             (cons 2 4)
             nil
             (cons "ello" 2)
             nil
             nil
             (list 'apply 0 1 12 fn 1 12 (list (cons "ello" 2) nil (cons 1 12)))
             nil
             (list 'apply 'ignore (list 1))
             nil
             (list 'apply 'ignore (vector nil 1))
             nil
             (list 'apply 'ignore '(marker . 2) '(marker* . 3) '((marker . 2) "x"))
             nil
             (cons 1 12)))
           (undo-list-copy (copy-tree undo-list t)))
      (should (equal (undo-fu-session--encode undo-list) expect))
      ;; This is the buffer's undo list when saving, which is still in use.
      (should (equal undo-list undo-list-copy)))))

(ert-deftest undo-fu-session-test-markers-encode-skip-step ()
  "Test encoding adds a placeholder to undo steps with only skipped elements."
  (with-temp-buffer
    (insert "hello world")
    (let ((marker (set-marker (make-marker) 2))
          (placeholder (list 'apply 'cdr nil)))
      (pcase-dolist (`(,undo-list . ,expect)
                     (list
                      ;; The only step.
                      (cons (list (cons marker -1)) (list placeholder))
                      ;; The first step.
                      (cons
                       (list (cons marker -1) (cons marker -1) nil (cons 1 2))
                       (list placeholder nil (cons 1 2)))
                      ;; The last step.
                      (cons
                       (list (cons 1 2) nil (cons marker -1)) (list (cons 1 2) nil placeholder))
                      ;; Between boundaries, consecutive boundaries are unchanged.
                      (cons
                       (list nil nil (cons marker -1) nil nil (cons 1 2) nil)
                       (list nil nil placeholder nil nil (cons 1 2) nil))
                      ;; Skipping from a step with other elements doesn't add a placeholder.
                      (cons
                       (list (cons marker -1) 1 nil (cons "ello" 2) (cons marker -1) nil)
                       (list 1 nil (cons "ello" 2) nil))))
        (should (equal (undo-fu-session--encode undo-list) expect))))))

(ert-deftest undo-fu-session-test-markers-skip-step ()
  "Test undo steps with only skipped elements don't offset `undo-equiv-table'."
  (undo-fu-session-test--with-temp-dir
   ;; Don't touch the user's home directory.
   undo-fu-session-directory

   (undo-fu-session-global-mode)

   (let ((filename (expand-file-name "undo-fu-session-test" undo-fu-session-directory))
         (contents "one two three four five\n")
         ;; Step indices are only stored when the undo history isn't linear.
         (undo-fu-session-linear nil)
         (inhibit-message t)
         ;; Referenced so garbage collection can't remove its adjustment.
         (marker nil))
     (write-region contents nil filename)

     (undo-fu-session-test--with-file-buffer filename
       ;; Before the deleted text, so deleting doesn't record adjustments.
       (setq marker (copy-marker 2))
       ;; Delete "two " & "three ".
       (delete-region 5 9)
       (undo-boundary)
       (delete-region 5 11)
       (undo-boundary)
       ;; Add a redo step, which relies on `undo-equiv-table' to be skipped.
       (undo-only 1)
       (undo-boundary)
       ;; Add a step with only skipped elements, offsetting the steps after it.
       (push (cons marker -1) buffer-undo-list)
       (undo-boundary)
       ;; Delete "four ".
       (delete-region 11 16)
       (undo-boundary)
       (should (equal (buffer-string) "one three five\n"))
       (save-buffer))

     (undo-fu-session-test--with-file-buffer filename
       ;; Undo the last edit, the placeholder & the first edit (skipping the redo step).
       (dotimes (_ 3)
         (undo-only 1)
         (undo-boundary))
       (should (equal (buffer-string) contents))))))

(ert-deftest undo-fu-session-test-markers-decode ()
  "Test markers from existing undo data are recovered as separate markers."
  (with-temp-buffer
    (insert "abc")
    (let ((markers
           (undo-fu-session--decode '((marker . 2) (marker . 2) (marker* . 2) (marker . nil)))))
      (should
       (equal
        (mapcar
         (lambda (m) (cons (marker-position m) (marker-insertion-type m))) markers)
        '((2 . nil) (2 . nil) (2 . t) (nil . nil))))
      ;; Markers at the same position may move independently.
      (should-not (eq (nth 0 markers) (nth 1 markers))))
    ;; Adjustments are no longer saved but existing undo data contains them.
    (should
     (equal
      (undo-fu-session--decode '(("bc" . 2) ((marker . 2) . -1) nil))
      (list (cons "bc" 2) (cons (copy-marker 2) -1) nil)))))

(ert-deftest undo-fu-session-test-markers-combine-change-calls ()
  "Test multiple sessions using `combine-change-calls'."
  (undo-fu-session-test--multi-session-impl
   "undo-fu-session-test" "one\ntwo\nthree\n"
   (lambda ()
     ;; Deleting text over the mark records an adjustment.
     (set-mark 6)
     ;; Replace each line, inserting the new text before deleting the old.
     (combine-change-calls (point-min) (point-max)
       (goto-char (point-min))
       (while (not (eobp))
         (insert (buffer-substring (point) (line-end-position)) "x\n")
         (delete-region (point) (line-beginning-position 2)))))))

(ert-deftest undo-fu-session-test-markers-org-table ()
  "Test multiple sessions aligning an `org-mode' table."
  (undo-fu-session-test--multi-session-impl
   "undo-fu-session-test.org" "| Name | Value |\n|------+-------|\n| row | 1 |\n"
   (lambda ()
     ;; Aligning replaces the last row, recording an adjustment for the mark.
     (goto-char (point-min))
     (forward-line 2)
     (set-mark (+ (point) 3))
     ;; Change the width of the first column.
     (goto-char (point-min))
     (search-forward "Name")
     (insert "x")
     (org-table-align))))

(ert-deftest undo-fu-session-test-markers-pending-undo-list ()
  "Test marker adjustments are skipped in `pending-undo-list', keeping redo working."
  (undo-fu-session-test--with-temp-dir
   ;; Don't touch the user's home directory.
   undo-fu-session-directory

   (undo-fu-session-global-mode)

   (let ((filename (expand-file-name "undo-fu-session-test" undo-fu-session-directory))
         ;; Only stored when the undo history isn't linear.
         (undo-fu-session-linear nil)
         (inhibit-message t))
     (write-region "one two two two four\n" nil filename)

     (undo-fu-session-test--with-file-buffer filename
       (dotimes (_ 3)
         ;; Deleting text over the mark records an adjustment.
         (set-mark 6)
         (delete-region 5 9)
         (undo-boundary))
       ;; Undo the last steps, leaving the first step pending.
       (dotimes (_ 2)
         (undo-only 1)
         (undo-boundary))
       ;; Ensure the test is meaningful.
       (should-not (zerop (undo-fu-session-test--marker-adjustments-count pending-undo-list)))
       (save-buffer))

     ;; This isn't buffer local, clear so the value must come from the file.
     (setq pending-undo-list nil)

     (undo-fu-session-test--with-file-buffer filename
       (should (consp pending-undo-list))
       (should (zerop (undo-fu-session-test--marker-adjustments-count pending-undo-list)))
       ;; Redo relies on `undo-equiv-table', stored using step indices.
       (dotimes (_ 2)
         (undo-redo 1)
         (undo-boundary))
       (should (equal (buffer-string) "one four\n"))))))

(provide 'undo-fu-session-test-markers)
;; Local Variables:
;; fill-column: 99
;; indent-tabs-mode: nil
;; End:
;;; undo-fu-session-test-markers.el ends here
