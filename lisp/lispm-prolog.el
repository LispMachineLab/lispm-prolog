;;; lispm-prolog.el --- Agent Prolog query tools over Org workspaces  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-prolog
;; Package-Requires: ((emacs "30.1"))
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Entry point for `lispm-prolog', an optional Org-mode Prolog query plugin
;; for `lispm-agent' backed by `lispm-kernel''s embedded SBCL Prolog engine.

;;; Code:

(require 'lispm-prolog-workspace)
(require 'lispm-prolog-runtime)
(require 'lispm-prolog-format)
(require 'lispm-prolog-tools)

(provide 'lispm-prolog)
;;; lispm-prolog.el ends here
