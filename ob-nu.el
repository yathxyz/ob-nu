;;; ob-nu.el --- org-babel functions for Nushell evaluation -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Ioannis Eleftheriou
;; Keywords: literate programming, reproducible research
;; Homepage: https://orgmode.org
;; Version: 0.1

;;; License:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:

;; Minimal Org-babel support for evaluating Nushell source blocks.
;; This implementation focuses on non-session execution with simple
;; variable expansion.

;;; Code:

(require 'ob)
(require 'ob-eval)
(require 'subr-x)

(defgroup ob-nu nil
  "Org-babel support for the Nushell scripting language."
  :group 'org-babel)

(defcustom org-babel-nu-command "nu"
  "Name or path of the Nushell executable."
  :group 'ob-nu
  :type 'string)

(add-to-list 'org-babel-tangle-lang-exts '("nu" . "nu"))

(defvar org-babel-default-header-args:nu
  '((:results . "raw"))
  "Default header arguments for Nushell source blocks.")

(defun org-babel-expand-body:nu (body params &optional processed-params)
  "Expand BODY according to PARAMS, returning the expanded body.
When provided, PROCESSED-PARAMS is used directly instead of recalculating it."
  (let* ((processed (or processed-params (org-babel-process-params params)))
         (vars (org-babel--get-vars processed))
         (assignments (org-babel-nu--vars-to-bindings vars))
         (env-setup "$env.config.table.mode = \"markdown\""))
    ;; Ensure Nushell results render tables in markdown mode for Org consumption.
    (string-join (delq nil (list env-setup assignments body)) "\n")))

(defun org-babel-nu--vars-to-bindings (vars)
  "Return Nushell `let` assignments for VARS."
  (when vars
    (mapconcat
     (lambda (pair)
       (format "let %s = %s"
               (car pair)
               (org-babel-nu-var-to-nu (cdr pair))))
     vars
     "\n")))

(defun org-babel-nu-var-to-nu (var)
  "Convert VAR into a Nushell literal."
  (cond
   ((stringp var)
    (format "\"%s\"" (replace-regexp-in-string "[\"\\\\]" "\\\\\\&" var)))
   ((numberp var) (number-to-string var))
   ((eq var t) "true")
   ((null var) "null")
   ((vectorp var)
    (org-babel-nu-var-to-nu (append var nil)))
   ((listp var)
    (concat "[" (mapconcat #'org-babel-nu-var-to-nu var " ") "]"))
   ((hash-table-p var)
    (let (pairs)
      (maphash (lambda (key value)
                 (push (format "%s: %s"
                               (org-babel-nu-var-to-nu key)
                               (org-babel-nu-var-to-nu value))
                       pairs))
               var)
      (concat "{" (mapconcat #'identity (nreverse pairs) ", ") "}")))
   (t (format "\"%s\"" var))))

(defun org-babel-execute:nu (body params)
  "Execute a block of Nushell code with org-babel.
BODY is the source inside the block.  PARAMS is the header alist."
  (let* ((processed (org-babel-process-params params))
         (session (cdr (assq :session processed))))
    (when (and session (not (string= session "none")))
      (user-error "Nushell blocks do not currently support :session"))
    (let* ((dir (cdr (assq :dir processed)))
           (default-directory (if dir
                                  (file-name-as-directory (expand-file-name dir))
                                default-directory))
           (full-body (org-babel-expand-body:nu body params processed))
           (tmp-script (org-babel-temp-file "ob-nu-" ".nu"))
           (result-params (cdr (assq :result-params processed)))
           (cmd (or (cdr (assq :command processed)) org-babel-nu-command))
           (cmdline (cdr (assq :cmdline processed))))
      (with-temp-file tmp-script
        (insert full-body)
        (unless (string-suffix-p "\n" full-body)
          (insert "\n")))
      (let* ((script-path (shell-quote-argument (org-babel-process-file-name tmp-script)))
             (parts (delq nil (list cmd cmdline script-path)))
             (command (string-join parts " "))
             (stdin (or (cdr (assq :stdin processed)) ""))
             (raw-output (org-babel-eval command stdin))
             (trimmed (org-babel-chomp raw-output)))
        (org-babel-result-cond result-params
            (org-babel-read trimmed)
          trimmed)))))

(defun org-babel-prep-session:nu (_session _params)
  "Nushell does not currently implement session support."
  (error "Nushell blocks do not currently support :session"))

(defun org-babel-nu-initiate-session (&optional _session params)
  "Return error for Nushell sessions; PARAMS kept for compatibility."
  (let ((session (cdr (assq :session params))))
    (unless (or (null session) (string= session "none"))
      (error "Nushell blocks do not currently support :session"))
    nil))

(add-to-list 'org-src-lang-modes '("nu". nushell))

(provide 'ob-nu)
;;; ob-nu.el ends here
