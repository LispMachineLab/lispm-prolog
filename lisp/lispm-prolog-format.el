;;; lispm-prolog-format.el --- Token-budgeted formatting for lispm-prolog  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Incremental, character-budgeted formatters for Prolog query results,
;; derivation trees, and failure frontiers returned to `lispm-agent'.

;;; Code:

(require 'lispm-prolog-runtime)

(defun lispm-prolog--format-bindings (bindings)
  "Format solution BINDINGS `((\"Var\" VAL) ...)' as a single line."
  (if (null bindings)
      "true"
    (mapconcat (lambda (pair) (format "%s=%S" (car pair) (cadr pair)))
               bindings ", ")))

(defun lispm-prolog-format-query-result (result)
  "Format `lispm-prolog-run-query' RESULT plist into concise text for an agent."
  (let ((status (plist-get result :status))
        (summary (plist-get result :summary))
        (solutions (plist-get result :solutions))
        (limit (and (integerp lispm-prolog-max-output-chars)
                    (> lispm-prolog-max-output-chars 0)
                    lispm-prolog-max-output-chars)))
    (if (not (eq status 'success))
        (format "Prolog query failed (%s): %s" status summary)
      (with-temp-buffer
        (insert (format "Status: %s | Solutions: %d | Steps: %d%s"
                        (plist-get summary :status)
                        (length solutions)
                        (or (plist-get summary :steps) 0)
                        (if (plist-get summary :truncated) " (truncated)" "")))
        (let ((truncated nil))
          (if (null solutions)
              (insert "\nNo matching solutions.")
            (let ((rest solutions))
              (while (and rest (not truncated))
                (let ((line (concat "\n- " (lispm-prolog--format-bindings
                                            (plist-get (car rest) :bindings)))))
                  (if (and limit (> (+ (buffer-size) (length line)) limit))
                      (let ((rem (max 0 (- limit (buffer-size)))))
                        (when (> rem 0)
                          (insert (substring line 0 rem)))
                        (setq truncated t))
                    (insert line)))
                (setq rest (cdr rest)))))
          (when (and (not truncated) limit (> (buffer-size) limit))
            (delete-region (+ (point-min) limit) (point-max))
            (setq truncated t))
          (when truncated
            (insert "\n... (output truncated; narrow query or raise max_solutions)")))
        (buffer-string)))))

(defun lispm-prolog--insert-derivation (node indent limit)
  "Insert derivation tree NODE at INDENT spaces into current buffer up to LIMIT.
Return non-nil when output was truncated by LIMIT."
  (let* ((pad (make-string indent ?\s))
         (goal (or (plist-get node :goal) "?"))
         (clause (plist-get node :clause))
         (kids (plist-get node :children))
         (prefix (if (> (buffer-size) 0) "\n" ""))
         (line (format "%s%s- %s%s%s"
                       prefix pad goal
                       (if clause (format "  <= %s" clause) "")
                       (if (plist-get node :truncated) " [truncated]" ""))))
    (if (and limit (> (+ (buffer-size) (length line)) limit))
        (let ((rem (max 0 (- limit (buffer-size)))))
          (when (> rem 0)
            (insert (substring line 0 rem)))
          t)
      (insert line)
      (let ((truncated nil))
        (while (and kids (not truncated))
          (setq truncated (lispm-prolog--insert-derivation (car kids) (+ indent 2) limit))
          (setq kids (cdr kids)))
        truncated))))

(defun lispm-prolog-format-explain-result (res)
  "Format `lispm-prolog-run-explain' `(STATUS . VALUE)' RES into concise text."
  (let ((status (car res))
        (val (cdr res))
        (limit (and (integerp lispm-prolog-max-output-chars)
                    (> lispm-prolog-max-output-chars 0)
                    lispm-prolog-max-output-chars)))
    (if (not (eq status 'success))
        (format "Prolog explain failed (%s): %s" status val)
      (with-temp-buffer
        (let ((truncated nil))
          (pcase (plist-get val :status)
            (:proved
             (insert (format "Proved (%d steps): %s"
                             (or (plist-get val :steps) 0)
                             (lispm-prolog--format-bindings (plist-get val :bindings))))
             (setq truncated
                   (lispm-prolog--insert-derivation (plist-get val :derivation) 0 limit)))
            (other
             (let ((failed (plist-get val :failed-goals)))
               (insert (format "Status: %s (%d steps)\n" other (or (plist-get val :steps) 0)))
               (if (null failed)
                   (insert "No failure frontier recorded.")
                 (insert "Failure frontier:")
                 (while (and failed (not truncated))
                   (let* ((fg (car failed))
                          (line (format "\n- [depth %d] %s (%s)"
                                        (or (plist-get fg :depth) 0)
                                        (plist-get fg :goal)
                                        (plist-get fg :reason))))
                     (if (and limit (> (+ (buffer-size) (length line)) limit))
                         (let ((rem (max 0 (- limit (buffer-size)))))
                           (when (> rem 0)
                             (insert (substring line 0 rem)))
                           (setq truncated t))
                       (insert line)))
                   (setq failed (cdr failed)))))))
          (when (and (not truncated) limit (> (buffer-size) limit))
            (delete-region (+ (point-min) limit) (point-max))
            (setq truncated t))
          (when truncated
            (insert "\n... (output truncated)")))
        (buffer-string)))))

(provide 'lispm-prolog-format)
;;; lispm-prolog-format.el ends here
