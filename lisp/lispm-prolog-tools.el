;;; lispm-prolog-tools.el --- Agent tools and interactive UI for lispm-prolog  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Registers deferred read-only agent tools (`prolog_query' and
;; `prolog_explain') and the interactive Emacs command
;; `lispm-prolog-query-interactive'.

;;; Code:

(require 'lispm-deftool-macros)
(require 'lispm-prolog-workspace)
(require 'lispm-prolog-runtime)
(require 'lispm-prolog-format)

(defvar lispm-system-prompt-functions)
(declare-function lispm-job-register "lispm-job" (agent kind cancel-fn))
(declare-function lispm-job-finish "lispm-job" (job))
(declare-function lispm-kernel-cancel "lispm-kernel" (runtime id))

(defun lispm-prolog--tool-available-p (&optional agent)
  "Return non-nil when Prolog tools are enabled and active for AGENT."
  (and lispm-prolog-enabled
       (lispm-prolog-active-p (lispm-prolog--agent-root agent))))

(defun lispm-prolog--system-prompt-hint (agent)
  "Return a brief system-prompt hint when Prolog tools are active for AGENT."
  (when (lispm-prolog--tool-available-p agent)
    (concat "For relational queries over the Org workspace "
            "(tasks.org, memory.org, blackboard.org, inbox) such as actionable "
            "tasks, transitive dependencies, cycles, stale notes after file "
            "edits (pass `changed_files'), or workspace conflicts, call "
            "`prolog_query' directly instead of reading raw Org files.")))

(with-eval-after-load 'lispm-session-prompt
  (add-hook 'lispm-system-prompt-functions #'lispm-prolog--system-prompt-hint))

(defun lispm-prolog-tools-unload-function ()
  "Remove `lispm-prolog' system-prompt hook when unloading."
  (when (boundp 'lispm-system-prompt-functions)
    (remove-hook 'lispm-system-prompt-functions #'lispm-prolog--system-prompt-hint))
  nil)

(defun lispm-prolog--register-job (agent state)
  "Register an async cancellation job for AGENT referencing plist STATE.
STATE holds `:handle' (`(RT . REQ-ID)') and `:cancelled'."
  (when (and agent (fboundp 'lispm-job-register))
    (lispm-job-register
     agent 'prolog
     (lambda ()
       (plist-put state :cancelled t)
       (when-let* ((h (plist-get state :handle)))
         (plist-put state :handle nil)
         (when (fboundp 'lispm-kernel-cancel)
           (lispm-kernel-cancel (car h) (cdr h))))))))

(defun lispm-prolog--set-job-handle (state handle)
  "Record HANDLE in STATE, cancelling immediately if STATE was cancelled."
  (if (plist-get state :cancelled)
      (when (and handle (fboundp 'lispm-kernel-cancel))
        (lispm-kernel-cancel (car handle) (cdr handle)))
    (plist-put state :handle handle)))

(defun lispm-prolog--finish-job (job state)
  "Finish JOB when registered; return non-nil if STATE was not cancelled."
  (plist-put state :handle nil)
  (and (not (plist-get state :cancelled))
       (if (and job (fboundp 'lispm-job-finish))
           (lispm-job-finish job)
         t)))

(lispm-deftool prolog_query
    ((preset string "Named preset query over Org facts."
             :optional t
             :enum ("actionable_tasks" "dep_cycles" "stale_notes"
                    "workspace_conflicts" "waiting_approvals"))
     (query string "ISO Prolog query string (e.g. \"actionable_task(File, Id, Title).\")."
            :optional t)
     (rules string "Optional additional ISO Prolog rules for this query." :optional t)
     (scope string "Org workspace scope: current project or all LispM files."
            :optional t :enum ("project" "all"))
     (changed_files array "Optional list of changed file paths for file_changed/1."
                    :optional t :items (:type "string"))
     (max_solutions integer "Maximum number of solutions to return (default 30)."
                    :optional t))
  "Run a read-only bounded Prolog relational query over projected Org-mode facts
(`heading/5', `parent/2', `tag/2', `prop/3', `link/3', `timestamp/3', `file_changed/1').
Use for transitive task dependencies, cycle detection, stale notes after file edits,
or multi-agent workspace conflicts."
  :permission memory
  :async t
  :concurrency 'parallel
  :for #'lispm-prolog--tool-available-p
  :keywords '("prolog" "org query" "relational query" "dependencies"
              "dependency cycle" "stale memory" "workspace conflict")
  (let* ((agent lispm-current-agent)
         (cf (when changed_files (append changed_files nil)))
         (clamped-max
          (when (integerp max_solutions)
            (max 1 (min max_solutions (max 1 lispm-prolog-max-tool-solutions)))))
         (state (list :handle nil :cancelled nil))
         (job (lispm-prolog--register-job agent state)))
    (condition-case err
        (lispm-prolog--set-job-handle
         state
         (lispm-prolog-query-async
          agent
          (lambda (res)
            (unless (plist-get state :cancelled)
              (if (not (eq (plist-get res :status) 'success))
                  (when (lispm-prolog--finish-job job state)
                    (funcall done
                             (format "Prolog query failed (%s): %s"
                                     (plist-get res :status) (plist-get res :summary))
                             t))
                (let ((txt (lispm-prolog-format-query-result res)))
                  (if (and lispm-prolog-check-on-empty
                           (stringp query)
                           (null (plist-get res :solutions)))
                      (condition-case nil
                          (lispm-prolog--set-job-handle
                           state
                           (lispm-prolog--check-hint-async
                            agent query rules
                            (lambda (hint)
                              (when (lispm-prolog--finish-job job state)
                                (funcall done (if hint (concat txt hint) txt))))))
                        (error
                         (when (lispm-prolog--finish-job job state)
                           (funcall done txt))))
                    (when (lispm-prolog--finish-job job state)
                      (funcall done txt)))))))
          :preset preset
          :query query
          :rules rules
          :scope (if (equal scope "all") 'all 'project)
          :changed-files cf
          :max-solutions clamped-max))
      ((error quit)
       (let ((inhibit-quit t))
         (lispm-prolog--finish-job job state))
       (signal (car err) (cdr err))))))

(lispm-deftool prolog_explain
    ((preset string "Named preset query to explain."
             :optional t
             :enum ("actionable_tasks" "dep_cycles" "stale_notes"
                    "workspace_conflicts" "waiting_approvals"))
     (query string "ISO Prolog query to explain (returns derivation tree or failure frontier)."
            :optional t)
     (rules string "Optional additional ISO Prolog rules." :optional t)
     (scope string "Org workspace scope: current project or all LispM files."
            :optional t :enum ("project" "all"))
     (changed_files array "Optional list of changed file paths for file_changed/1."
                    :optional t :items (:type "string")))
  "Explain why a Prolog goal over the Org workspace succeeded (derivation tree)
or failed (deepest failure frontier)."
  :permission memory
  :async t
  :concurrency 'parallel
  :for #'lispm-prolog--tool-available-p
  :keywords '("prolog explain" "why blocked" "derivation" "failure frontier")
  (let* ((agent lispm-current-agent)
         (cf (when changed_files (append changed_files nil)))
         (state (list :handle nil :cancelled nil))
         (job (lispm-prolog--register-job agent state)))
    (condition-case err
        (lispm-prolog--set-job-handle
         state
         (lispm-prolog-explain-async
          agent
          (lambda (res)
            (when (lispm-prolog--finish-job job state)
              (if (not (eq (car res) 'success))
                  (funcall done
                           (format "Prolog explain failed (%s): %s"
                                   (car res) (cdr res))
                           t)
                (funcall done (lispm-prolog-format-explain-result res)))))
          :preset preset
          :query query
          :rules rules
          :scope (if (equal scope "all") 'all 'project)
          :changed-files cf))
      ((error quit)
       (let ((inhibit-quit t))
         (lispm-prolog--finish-job job state))
       (signal (car err) (cdr err))))))

;;;; Interactive Emacs command

;;;###autoload
(defun lispm-prolog-query-interactive (query)
  "Run ISO Prolog QUERY over all LispM Org files and display results."
  (interactive
   (list (completing-read "Prolog query or preset: "
                          (mapcar #'car lispm-prolog-presets))))
  (let* ((is-preset (assoc query lispm-prolog-presets))
         (res (lispm-prolog-run-query
               nil
               :preset (when is-preset query)
               :query (unless is-preset query)
               :scope 'all))
         (text (lispm-prolog-format-query-result res)))
    (with-current-buffer (get-buffer-create "*LispM Prolog*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text "\n"))
      (special-mode)
      (display-buffer (current-buffer)))))

(provide 'lispm-prolog-tools)
;;; lispm-prolog-tools.el ends here
