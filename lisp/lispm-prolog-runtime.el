;;; lispm-prolog-runtime.el --- Kernel discovery and RPC runners for lispm-prolog  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Configuration, presets, `lispm-kernel' capability discovery, and
;; synchronous RPC wrappers (`lispm-prolog-run-query',
;; `lispm-prolog-run-explain') for `lispm-prolog'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-prolog-workspace)

(declare-function lispm-kernel-live-p "lispm-kernel" (runtime))
(declare-function lispm-kernel-feature-p "lispm-kernel" (runtime feature))
(declare-function lispm-kernel-dispatching-p "lispm-kernel" (runtime))
(declare-function lispm-kernel-dispatch "lispm-kernel" (runtime))
(declare-function lispm-kernel-cancel "lispm-kernel" (runtime id))
(declare-function lispm-kernel-exec-runtime "lispm-kernel-exec" (&optional job directory))
(declare-function lispm-kernel-prolog-query "lispm-kernel-prolog" (runtime &rest args))
(declare-function lispm-kernel-prolog-explain "lispm-kernel-prolog" (runtime &rest args))
(declare-function lispm-kernel-prolog-check "lispm-kernel-prolog" (runtime &rest args))
(declare-function lispm-settings-register-variable "lispm-settings" (variable))

(defcustom lispm-prolog-enabled nil
  "When non-nil, expose embedded Prolog tools (`prolog_query', `prolog_explain')
to agents.  Disabled by default so agents incur zero extra prompt or runtime
overhead until opted in from the Control Panel or Customize."
  :type 'boolean
  :group 'lispm)

(with-eval-after-load 'lispm-settings
  (when (fboundp 'lispm-settings-register-variable)
    (lispm-settings-register-variable 'lispm-prolog-enabled)))

(defcustom lispm-prolog-timeout 15
  "Seconds to wait for a synchronous `lispm-kernel' Prolog query."
  :type 'number
  :group 'lispm)

(defcustom lispm-prolog-default-max-steps 100000
  "Default inference step budget for agent Prolog queries."
  :type 'integer
  :group 'lispm)

(defcustom lispm-prolog-default-max-solutions 30
  "Default solution limit for agent Prolog queries (kept compact for token budget)."
  :type 'integer
  :group 'lispm)

(defcustom lispm-prolog-max-tool-solutions 200
  "Hard ceiling on `max_solutions' accepted by the `prolog_query' agent tool."
  :type 'integer
  :group 'lispm)

(defcustom lispm-prolog-max-output-chars 4096
  "Maximum characters returned to an agent from a single Prolog tool call."
  :type 'integer
  :group 'lispm)

(defcustom lispm-prolog-check-on-empty nil
  "When non-nil, run `prolog-check' when a custom `prolog_query' returns 0 hits.
Disabled by default to avoid a second synchronous RPC on empty queries."
  :type 'boolean
  :group 'lispm)

(defvar lispm-prolog-runtime-function #'lispm-prolog--default-runtime
  "Function returning a live `lispm-kernel-runtime' for optional directory, or nil.")

(defconst lispm-prolog-presets
  '(("actionable_tasks"    . "actionable_task(File, Id, Title).")
    ("dep_cycles"          . "dep_cycle(Id).")
    ("stale_notes"         . "stale_node(File, Id, Title, Path).")
    ("workspace_conflicts" . "workspace_conflict(Workspace, Agent1, Id1, Agent2, Id2).")
    ("waiting_approvals"   . "waiting_approval(TaskId, ApprovalId)."))
  "Named preset queries over the built-in LispM Prolog prelude.")

;;;; Runtime discovery

(defun lispm-prolog--default-runtime (&optional directory)
  "Return the active kernel runtime for DIRECTORY, or nil."
  (when (fboundp 'lispm-kernel-exec-runtime)
    (or (lispm-kernel-exec-runtime :prolog-query directory)
        (lispm-kernel-exec-runtime :exec directory))))

(defun lispm-prolog-runtime (&optional directory)
  "Return live `lispm-kernel-runtime' for DIRECTORY with `:prolog', or nil."
  (let ((rt (and lispm-prolog-runtime-function
                 (funcall lispm-prolog-runtime-function directory))))
    (when (and rt
               (fboundp 'lispm-kernel-live-p)
               (lispm-kernel-live-p rt)
               (fboundp 'lispm-kernel-feature-p)
               (lispm-kernel-feature-p rt :prolog))
      rt)))

(defun lispm-prolog-active-p (&optional directory)
  "Return non-nil when `lispm-kernel' Prolog is available for DIRECTORY."
  (and (lispm-prolog-runtime directory) t))

;;;; Synchronous RPC helpers

(defun lispm-prolog--wait (rt predicate timeout)
  "Pump kernel runtime RT until PREDICATE returns non-nil, up to TIMEOUT seconds."
  (let ((deadline (+ (float-time) (or timeout lispm-prolog-timeout))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.005)
      (when (fboundp 'lispm-kernel-dispatch)
        (lispm-kernel-dispatch rt)))
    (funcall predicate)))

(defun lispm-prolog--resolve-query (preset query)
  "Resolve PRESET or raw QUERY into an ISO Prolog query string."
  (cond
   ((and (stringp query) (not (string-empty-p (string-trim query))))
    (string-trim query))
   ((and (stringp preset) (not (string-empty-p preset)))
    (or (cdr (assoc preset lispm-prolog-presets))
        (error "Unknown Prolog preset %S; expected one of: %s"
               preset (mapconcat #'car lispm-prolog-presets ", "))))
   (t (error "Provide either `preset' or `query'"))))

;;;; Asynchronous & synchronous RPC helpers

(defun lispm-prolog--require-runtime (agent)
  "Return live Prolog runtime for AGENT, signaling if unavailable."
  (let* ((dir (lispm-prolog--agent-root agent))
         (rt (lispm-prolog-runtime dir)))
    (unless rt
      (error "Prolog kernel is not running (requires lispm-kernel with :prolog feature)"))
    (unless (require 'lispm-kernel-prolog nil t)
      (error "Cannot load `lispm-kernel-prolog'"))
    rt))

(cl-defun lispm-prolog-query-async (agent callback &key preset query rules scope
                                          changed-files merkle
                                          max-steps max-solutions
                                          (prelude t) trace timeout)
  "Asynchronously run a Prolog query for AGENT over its Org workspace.
Accepts PRESET or QUERY, optional RULES, SCOPE, CHANGED-FILES, MERKLE,
MAX-STEPS, MAX-SOLUTIONS, PRELUDE, TRACE, and TIMEOUT.  Invokes CALLBACK
with plist `(:status STATUS :summary PLIST :solutions LIST :files-count N)'
and returns `(RUNTIME . REQ-ID)' for optional cancellation."
  (let* ((rt (lispm-prolog--require-runtime agent))
         (qstr (lispm-prolog--resolve-query preset query))
         (ws (lispm-prolog-workspace-files agent scope))
         (files (plist-get ws :files))
         (files-count (length files))
         (all-rules (lispm-prolog--collect-extra-rules agent scope rules))
         (req-id
          (lispm-kernel-prolog-query
           rt
           :workspace (plist-get ws :workspace)
           :files files
           :root (plist-get ws :root)
           :merkle merkle
           :changed-files changed-files
           :rules all-rules
           :query qstr
           :prelude prelude
           :max-steps (or max-steps lispm-prolog-default-max-steps)
           :max-solutions (or max-solutions lispm-prolog-default-max-solutions)
           :trace trace
           :timeout (or timeout lispm-prolog-timeout)
           :on-result
           (lambda (kind val)
             (funcall callback
                      (list :status kind
                            :summary val
                            :solutions (when (and (eq kind 'success) (listp val))
                                         (plist-get val :solutions))
                            :files-count files-count))))))
    (cons rt req-id)))

(cl-defun lispm-prolog-explain-async (agent callback &key preset query rules scope
                                            changed-files merkle
                                            max-steps (prelude t) timeout)
  "Asynchronously run `prolog-explain' for AGENT over its Org workspace.
Accepts PRESET or QUERY, optional RULES, SCOPE, CHANGED-FILES, MERKLE,
MAX-STEPS, PRELUDE, and TIMEOUT.  Invokes CALLBACK with `(STATUS . VALUE)'
and returns `(RUNTIME . REQ-ID)' for optional cancellation."
  (let* ((rt (lispm-prolog--require-runtime agent))
         (qstr (lispm-prolog--resolve-query preset query))
         (ws (lispm-prolog-workspace-files agent scope))
         (all-rules (lispm-prolog--collect-extra-rules agent scope rules))
         (req-id
          (lispm-kernel-prolog-explain
           rt
           :workspace (plist-get ws :workspace)
           :files (plist-get ws :files)
           :root (plist-get ws :root)
           :merkle merkle
           :changed-files changed-files
           :rules all-rules
           :query qstr
           :prelude prelude
           :max-steps (or max-steps lispm-prolog-default-max-steps)
           :timeout (or timeout lispm-prolog-timeout)
           :on-result
           (lambda (kind val)
             (unless (eq kind 'chunk)
               (funcall callback (cons kind val)))))))
    (cons rt req-id)))

(defun lispm-prolog--format-check-hint (val)
  "Format diagnostics plist VAL from `prolog-check' as a hint string, or nil."
  (let ((msgs (append (mapcar (lambda (e) (plist-get e :message)) (plist-get val :errors))
                      (mapcar (lambda (w) (plist-get w :message)) (plist-get val :warnings)))))
    (when msgs
      (concat "\nDiagnostics:\n"
              (mapconcat (lambda (m) (concat "- " m)) msgs "\n")))))

(defun lispm-prolog--check-hint-async (agent query rules callback)
  "Asynchronously run `prolog-check' for AGENT on QUERY and RULES.
Invoke CALLBACK with the formatted diagnostic hint string, or nil.
Return `(RUNTIME . REQ-ID)' when an RPC is submitted, or nil."
  (let ((rt (lispm-prolog-runtime (lispm-prolog--agent-root agent))))
    (if (not (and rt (require 'lispm-kernel-prolog nil t)))
        (progn
          (funcall callback nil)
          nil)
      (cons rt
            (lispm-kernel-prolog-check
             rt :rules rules :query query :prelude t :timeout 5
             :on-result
             (lambda (kind val)
               (unless (eq kind 'chunk)
                 (funcall callback
                          (when (eq kind 'success)
                            (lispm-prolog--format-check-hint val))))))))))

(cl-defun lispm-prolog-run-query (agent &key preset query rules scope
                                        changed-files merkle
                                        max-steps max-solutions
                                        (prelude t) trace timeout)
  "Synchronously run a Prolog query for AGENT over its Org workspace.
Accepts PRESET or QUERY, optional RULES, SCOPE, CHANGED-FILES, MERKLE,
MAX-STEPS, MAX-SOLUTIONS, PRELUDE, TRACE, and TIMEOUT.  Returns plist
`(:status STATUS :summary PLIST :solutions LIST)'."
  (let ((rt (lispm-prolog--require-runtime agent)))
    (when (and (fboundp 'lispm-kernel-dispatching-p)
               (lispm-kernel-dispatching-p rt))
      (error "Synchronous lispm-prolog-run-query forbidden inside active kernel callback"))
    (let (done result)
      (lispm-prolog-query-async
       agent
       (lambda (res) (setq result res done t))
       :preset preset :query query :rules rules :scope scope
       :changed-files changed-files :merkle merkle
       :max-steps max-steps :max-solutions max-solutions
       :prelude prelude :trace trace :timeout timeout)
      (if (lispm-prolog--wait rt (lambda () done) timeout)
          result
        (list :status 'timeout
              :summary "Timed out waiting for prolog-query"
              :solutions nil
              :files-count 0)))))

(cl-defun lispm-prolog-run-explain (agent &key preset query rules scope
                                          changed-files merkle
                                          max-steps (prelude t) timeout)
  "Synchronously run `prolog-explain' for AGENT over its Org workspace.
Accepts PRESET or QUERY, optional RULES, SCOPE, CHANGED-FILES, MERKLE,
MAX-STEPS, PRELUDE, and TIMEOUT.  Returns `(STATUS . VALUE)'."
  (let ((rt (lispm-prolog--require-runtime agent)))
    (when (and (fboundp 'lispm-kernel-dispatching-p)
               (lispm-kernel-dispatching-p rt))
      (error "Synchronous lispm-prolog-run-explain forbidden inside active kernel callback"))
    (let (done result)
      (lispm-prolog-explain-async
       agent
       (lambda (res) (setq result res done t))
       :preset preset :query query :rules rules :scope scope
       :changed-files changed-files :merkle merkle
       :max-steps max-steps :prelude prelude :timeout timeout)
      (if (lispm-prolog--wait rt (lambda () done) timeout)
          result
        (cons 'timeout "Timed out waiting for prolog-explain")))))

(defun lispm-prolog--check-hint (agent query rules)
  "Run `prolog-check' for AGENT on QUERY and RULES; return hint or nil."
  (when-let* ((rt (lispm-prolog-runtime (lispm-prolog--agent-root agent)))
              ((not (and (fboundp 'lispm-kernel-dispatching-p)
                         (lispm-kernel-dispatching-p rt))))
              ((require 'lispm-kernel-prolog nil t)))
    (let (done hint)
      (lispm-prolog--check-hint-async agent query rules
                                      (lambda (h) (setq hint h done t)))
      (when (lispm-prolog--wait rt (lambda () done) 5)
        hint))))

(provide 'lispm-prolog-runtime)
;;; lispm-prolog-runtime.el ends here
