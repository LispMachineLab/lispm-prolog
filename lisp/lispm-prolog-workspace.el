;;; lispm-prolog-workspace.el --- Org workspace collection for lispm-prolog  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Collects the active agent's Org workspace (`tasks.org', `memory.org',
;; `blackboard.org', partitioned `inbox') and plugin-supplied extra files
;; and rules for projection into `lispm-kernel''s embedded Prolog engine.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-memory-store)
(require 'lispm-blackboard)
(require 'lispm-inbox)

(defvar lispm-prolog-extra-files-functions nil
  "Hook of functions `(AGENT SCOPE)' returning extra Org file paths for Prolog.")

(defvar lispm-prolog-extra-rules-functions nil
  "Hook of functions `(AGENT SCOPE)' returning extra ISO Prolog rule strings.")

(defun lispm-prolog--agent-root (agent)
  "Return project root directory for AGENT or principal, or `default-directory'."
  (or (and (lispm-principal-p agent) (lispm-principal-root agent))
      default-directory))

(defun lispm-prolog--file-namespace (rel-path)
  "Return a short namespace prefix for REL-PATH under `lispm-directory', or nil."
  (when (string-match "\\`\\(projects\\|roles\\|characters\\)/\\([^/]+\\)/" rel-path)
    (format "%s/%s" (match-string 1 rel-path) (match-string 2 rel-path))))

(defun lispm-prolog--qualify-id-token (token prefix)
  "Qualify org ID TOKEN with PREFIX unless already qualified."
  (if (or (string-empty-p token) (string-match-p ":" token))
      token
    (concat prefix ":" token)))

(defun lispm-prolog--namespace-org-ids (text prefix)
  "Return Org TEXT with local IDs and ID references qualified by PREFIX."
  (if (or (null prefix) (string-empty-p prefix))
      text
    (replace-regexp-in-string
     (concat "^\\([ \t]*:\\(?:ID\\|APPROVAL\\):[ \t]+\\)\\([^ \t\r\n]+\\)"
             "\\|^\\([ \t]*:\\(?:DEPENDS_ON\\|DEPENDS\\):[ \t]+\\)\\([^\r\n]+\\)"
             "\\|\\[\\[id:\\([^]\r\n]+\\)")
     (lambda (m)
       (cond
        ((match-string 1 m)
         (concat (match-string 1 m)
                 (lispm-prolog--qualify-id-token (match-string 2 m) prefix)))
        ((match-string 3 m)
         (let* ((head (match-string 3 m))
                (raw (string-trim (match-string 4 m)))
                (toks (split-string raw "[, \t]+" t)))
           (concat head
                   (mapconcat (lambda (tok)
                                (lispm-prolog--qualify-id-token tok prefix))
                              toks " "))))
        (t
         (concat "[[id:"
                 (lispm-prolog--qualify-id-token (match-string 5 m) prefix)))))
     text t t)))

(defun lispm-prolog--read-file-text (file)
  "Return UTF-8 text of FILE without modifying buffers."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun lispm-prolog--inbox-dir-spec (inbox-dir rel-path title root all-p)
  "Return a non-migrating Prolog file spec for partitioned INBOX-DIR.
Uses REL-PATH and TITLE, filtering to ROOT when non-nil, and namespaces
Org IDs when ALL-P is non-nil."
  (when-let* ((text (lispm-inbox-export-org-directory inbox-dir title root)))
    (let ((ns (when all-p (lispm-prolog--file-namespace rel-path))))
      (list :path rel-path
            :text (if ns (lispm-prolog--namespace-org-ids text ns) text)))))

(defun lispm-prolog--file-spec (file base-dir all-p)
  "Return a Prolog file spec for existing FILE relative to BASE-DIR.
Under ALL-P, namespace local Org IDs per project to prevent collisions."
  (let* ((abs (expand-file-name file))
         (rel (file-relative-name abs base-dir))
         (ns (when all-p (lispm-prolog--file-namespace rel))))
    (if ns
        (list :path rel
              :text (lispm-prolog--namespace-org-ids
                     (lispm-prolog--read-file-text abs) ns))
      abs)))

(defun lispm-prolog-workspace-files (agent &optional scope)
  "Collect existing Org workspace files for AGENT under SCOPE (`project' or `all').
Supports both `lispm-agent' and `lispm-principal' callers (e.g. MCP/bridge).
Return plist `(:workspace ID :root DIR :files SPECS)'."
  (let* ((all-p (eq scope 'all))
         (root (lispm-prolog--agent-root agent))
         (base-dir (if all-p
                       (expand-file-name lispm-directory)
                     (if (lispm-principal-p agent)
                         (expand-file-name (lispm-home-directory agent))
                       (expand-file-name root))))
         (seen (make-hash-table :test #'equal))
         (specs nil))
    (cl-labels ((add-file (f)
                  (when (and (stringp f) (file-exists-p f))
                    (let* ((abs (expand-file-name f))
                           (rel (file-relative-name abs base-dir)))
                      (unless (gethash rel seen)
                        (puthash rel t seen)
                        (push (lispm-prolog--file-spec abs base-dir all-p) specs)))))
                (add-inbox-dir (inbox-dir rel title filter-root)
                  (when (and (file-directory-p inbox-dir) (not (gethash rel seen)))
                    (when-let* ((spec (lispm-prolog--inbox-dir-spec
                                       inbox-dir rel title filter-root all-p)))
                      (puthash rel t seen)
                      (push spec specs)))))
      (when (lispm-principal-p agent)
        (dolist (f (list (lispm-tasks-file agent)
                         (if (lispm-agent-p agent)
                             (lispm-memory-file agent)
                           (expand-file-name "memory.org" (lispm-home-directory agent)))
                         (lispm-blackboard-file agent 'project)))
          (add-file f))
        (when root
          (let* ((inbox-dir (lispm-inbox-directory root))
                 (legacy-path (expand-file-name (lispm-inbox-file root)))
                 (rel (file-relative-name legacy-path base-dir)))
            (or (add-inbox-dir inbox-dir rel (abbreviate-file-name root) (unless all-p root))
                (add-file legacy-path)))))
      (when all-p
        (dolist (inbox-dir (file-expand-wildcards
                            (expand-file-name "projects/*/inbox" lispm-directory)))
          (when (file-directory-p inbox-dir)
            (let* ((proj-dir (file-name-directory (directory-file-name inbox-dir)))
                   (rel (file-relative-name (expand-file-name "inbox.org" proj-dir) base-dir)))
              (add-inbox-dir inbox-dir rel (abbreviate-file-name proj-dir) nil))))
        (dolist (pat '("projects/*/tasks.org" "projects/*/memory.org"
                       "projects/*/blackboard.org" "projects/*/inbox.org"
                       "system/tasks.org" "system/memory.org" "system/blackboard.org"
                       "roles/*/memory.org" "characters/*/tasks.org"
                       "characters/*/memory.org"))
          (dolist (f (file-expand-wildcards (expand-file-name pat lispm-directory)))
            (add-file f))))
      (dolist (fn lispm-prolog-extra-files-functions)
        (dolist (f (funcall fn agent scope))
          (add-file f))))
    (list :workspace (if all-p "lispm-all" (format "lispm-%s" (md5 base-dir)))
          :root base-dir
          :files (nreverse specs))))

(defun lispm-prolog--collect-extra-rules (agent scope rules)
  "Combine plugin rules for AGENT under SCOPE with explicit RULES."
  (let ((parts (delq nil (mapcar (lambda (fn) (funcall fn agent scope))
                                 lispm-prolog-extra-rules-functions))))
    (when (and (stringp rules) (not (string-empty-p (string-trim rules))))
      (setq parts (append parts (list rules))))
    (when parts
      (mapconcat #'identity parts "\n"))))

(provide 'lispm-prolog-workspace)
;;; lispm-prolog-workspace.el ends here
