;;; flymake-collection-rumdl.el --- Rumdl diagnostic function -*- lexical-binding: t -*-

;; Copyright (c) 2026 Rami Chowdhury

;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:

;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.

;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

;;; Commentary:

;; `flymake' syntax checker for markdown using rumdl.

;;; Code:

(require 'flymake)
(require 'flymake-collection)

(eval-when-compile
  (require 'flymake-collection-define)
  (require 'subr-x))

(defcustom flymake-collection-rumdl-executable "rumdl"
  "Path or command name for the rumdl executable."
  :type 'string
  :group 'flymake-collection)

(defcustom flymake-collection-rumdl-args nil
  "Additional command line arguments passed to `flymake-collection-rumdl'."
  :type '(repeat string)
  :group 'flymake-collection)

;;;###autoload (autoload 'flymake-collection-rumdl "flymake-collection-rumdl")
(flymake-collection-define-enumerate flymake-collection-rumdl
  "Markdown checker using rumdl.

See URL `https://github.com/rvben/rumdl'."
  :title "rumdl"
  :pre-let ((rumdl-exec (executable-find flymake-collection-rumdl-executable)))
  :pre-check (unless rumdl-exec
               (error "Cannot find rumdl executable"))
  :write-type 'pipe
  :command `(,rumdl-exec
             "check"
             "--stdin"
             ,@(when-let* ((file (buffer-file-name flymake-collection-source)))
                 (list "--stdin-filename" file))
             "--output-format" "json"
             "--color" "never"
             "--no-cache"
             ,@flymake-collection-rumdl-args)
  :generator
  (car (flymake-collection-parse-json
        (buffer-substring-no-properties (point-min) (point-max))))
  :enumerate-parser
  (let-alist it
    (let ((loc (flymake-diag-region flymake-collection-source .line .column)))
      (list flymake-collection-source
            (car loc)
            (cdr loc)
            (pcase .severity
              ("error" :error)
              ("info" :note)
              (_ :warning))
            (concat
             (when .rule
               (concat (propertize .rule 'face 'flymake-collection-diag-id) " "))
             .message)))))

(provide 'flymake-collection-rumdl)

;;; flymake-collection-rumdl.el ends here
