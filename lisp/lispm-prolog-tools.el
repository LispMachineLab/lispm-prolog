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

(defun lispm-prolog--tool-available-p (&optional agent)
  "Return non-nil when Prolog tools are enabled and active for AGENT."
  (and lispm-prolog-enabled
       (lispm-prolog-active-p (lispm-prolog--agent-root agent))))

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
  :deferred t
  :for #'lispm-prolog--tool-available-p
  :keywords '("prolog" "org query" "relational query" "dependencies"
              "dependency cycle" "stale memory" "workspace conflict")
  (let* ((cf (when changed_files (append changed_files nil)))
         (clamped-max
          (when (integerp max_solutions)
            (max 1 (min max_solutions (max 1 lispm-prolog-max-tool-solutions)))))
         (res (lispm-prolog-run-query
               lispm-current-agent
               :preset preset
               :query query
               :rules rules
               :scope (if (equal scope "all") 'all 'project)
               :changed-files cf
               :max-solutions clamped-max)))
    (unless (eq (plist-get res :status) 'success)
      (error "Prolog query failed (%s): %s"
             (plist-get res :status) (plist-get res :summary)))
    (let* ((txt (lispm-prolog-format-query-result res))
           (hint (when (and lispm-prolog-check-on-empty
                            (stringp query)
                            (null (plist-get res :solutions)))
                   (lispm-prolog--check-hint lispm-current-agent query rules))))
      (if hint (concat txt hint) txt))))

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
  :deferred t
  :for #'lispm-prolog--tool-available-p
  :keywords '("prolog explain" "why blocked" "derivation" "failure frontier")
  (let* ((cf (when changed_files (append changed_files nil)))
         (res (lispm-prolog-run-explain
               lispm-current-agent
               :preset preset
               :query query
               :rules rules
               :scope (if (equal scope "all") 'all 'project)
               :changed-files cf)))
    (unless (eq (car res) 'success)
      (error "Prolog explain failed (%s): %s" (car res) (cdr res)))
    (lispm-prolog-format-explain-result res)))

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
