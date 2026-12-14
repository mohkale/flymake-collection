;;; flymake-collection-lintlang.el --- LintLang diagnostics for agent instructions -*- lexical-binding: t -*-

;;; Commentary:

;; Check the current Markdown buffer with the local LintLang command.

;;; Code:

(require 'flymake)
(require 'flymake-collection)
(require 'flymake-collection-define)
(require 'subr-x)

;;;###autoload (autoload 'flymake-collection-lintlang-applicable-p "flymake-collection-lintlang")
(defun flymake-collection-lintlang-applicable-p ()
  "Return non-nil for a local agent instruction file when LintLang is installed."
  (and buffer-file-name
       (not (file-remote-p buffer-file-name))
       (member (file-name-nondirectory buffer-file-name)
               '("AGENTS.md" "CLAUDE.md" "GEMINI.md" "SKILL.md"))
       (executable-find "lintlang")))

(defun flymake-collection-lintlang--findings ()
  "Read LintLang's JSON and convert input errors into diagnostics.
LintLang may also print an input error to standard error."
  (let* ((report
          (condition-case nil
              (caar (flymake-collection-parse-json
                     (buffer-substring-no-properties (point-min) (point-max))))
            (json-error nil)))
         (problem (if report
                      (alist-get 'input_error report)
                    "LintLang did not return a scan report.")))
    (if problem
        `(((severity . "error") (description . ,problem)))
      (alist-get 'structural_findings report))))

;;;###autoload (autoload 'flymake-collection-lintlang "flymake-collection-lintlang")
(flymake-collection-define-enumerate flymake-collection-lintlang
  "Check agent instructions with the LintLang CLI.
See URL `https://github.com/hermes-labs-ai/lintlang'."
  :title "lintlang"
  :pre-let ((lintlang-exec (executable-find "lintlang"))
            (lintlang-file
             (when-let* ((file (buffer-file-name flymake-collection-source))
                         ((file-name-extension file)))
               file)))
  :pre-check (unless lintlang-exec (error "Cannot find lintlang executable"))
  :write-type 'pipe
  :command (list lintlang-exec "scan" "--format" "json"
                 "--stdin-filename" (or lintlang-file "AGENTS.md") "-")
  :generator (flymake-collection-lintlang--findings)
  :enumerate-parser
  (let-alist it
    (when-let* ((region (flymake-diag-region flymake-collection-source (or .line 1))))
      (list flymake-collection-source (car region) (cdr region)
            (pcase .severity
              ((or "error" "critical" "high") :error)
              ("medium" :warning)
              (_ :note))
            (if .code
                (concat (propertize .code 'face 'flymake-collection-diag-id)
                        " " .description)
              .description)))))

(provide 'flymake-collection-lintlang)
;;; flymake-collection-lintlang.el ends here
