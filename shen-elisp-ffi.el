;;; shen-elisp-ffi.el --- Foreign Function Interface: shen <-> elisp  -*- lexical-binding: t; -*-

;; Created   : Saturday, December 19 2026.
;; Author    : Pierre Rouleau <prouleau001@gmail.com>
;; Time-stamp: <2026-12-22 14:45:36 EST, updated by Pierre Rouleau>

;; This file is part of the SHEN-ELISP package.
;; This file is not part of GNU Emacs.

;; Copyright (C) 2026  Pierre Rouleau
;;
;; All rights reserved.
;;
;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions are met:
;;
;; * Redistributions of source code must retain the above copyright notice, this
;;   list of conditions and the following disclaimer.
;;
;; * Redistributions in binary form must reproduce the above copyright notice,
;;   this list of conditions and the following disclaimer in the documentation
;;   and/or other materials provided with the distribution.
;;
;; * Neither the name of the copyright holder nor the names of its
;;   contributors may be used to endorse or promote products derived from
;;   this software without specific prior written permission.
;;
;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
;; AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;; DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
;; FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
;; DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
;; SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
;; CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
;; OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
;; OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

;;; --------------------------------------------------------------------------
;;; Commentary:
;;
;;  This provides the ability to execute Shen code from Emacs Lisp and vice
;;  versa.
;;
;; * Calling Shen code from Emacs Lisp code with `shen-funcall'
;; -- ---------------------------------------------------------
;;
;;  Examples:
;;
;;  (shen-funcall 'append '(1 2) '(3 4))   -->  ( 1 2 3 4)
;;  (shen-funcall '+ 2 3)                  -->   5
;;
;;
;; * Exposing Elisp functions to Shen with `shen-export-elisp' macro
;; -----------------------------------------------------------------
;;
;; Use the `shen-export-elisp' macro to expose an Emacs Lisp function
;; to Shen allowing it to be called from the Shen code executed by the
;; `shen/repl' as a function with the same name with the 'elisp.' prefix.
;;
;; Examples:
;;
;;  (shen-export-elisp elisp.buffer-name buffer-name)
;;  (shen-export-elisp elisp.file-exists? file-exists-p t)
;;  (shen-export-elisp elisp.message message)
;;
;; * Call any Elisp function from Shen with `elisp.call'
;; -----------------------------------------------------
;;
;; Shen code can call any Emacs Lisp function that has not already been
;; registered with the `shen-export-elip' macro by calling the Emacs Lisp
;; function via the `elisp.call' function.
;;
;; Example:
;;
;;  (elisp.call "concat" ["Hello, " "Shen!"]) --> "Hello, Shen!"
;;
;;
;; * Caveats
;;
;;  • Environment Initialization: Always ensure (shen/shen.initialise_environment)
;;    has been called once before invoking Shen functions from Elisp (otherwise
;;    globals like *stinput* or *macros* remain unbound).
;;
;;  • Typechecker Mode ((tc +)): If you use Shen's static typechecker, exported
;;    Elisp functions need a Shen type signature via (declare elisp.buffer-name
;;    [--> string]) so the typechecker accepts them.
;;
;;  • Data Type Differences:
;;          • Shen booleans are 'true / 'false (not t / nil).
;;          • Shen empty list [] is nil in Elisp (so nil in Elisp looks like [] in Shen, not false).
;;          • Shen vectors (absvector) are standard Elisp vectors ([a b c]),
;;  • though index 0 in Shen high-level vectors stores the vector's length.
;;

;;; --------------------------------------------------------------------------
;;; Dependencies:
;;
;;
(require 'shen-elisp-primitives)
(require 'shen-elisp)

;;; --------------------------------------------------------------------------
;;; Code:
;;

;; * Shen Environment Initialization
;; ---------------------------------
(defvar shen-environment-initialized nil
  "Non-nil once the Shen runtime environment has been initialized.")

(defun shen/ensure-environment-initialized ()
  "Initialize the Shen environment if not already initialized."
  (unless shen-environment-initialized
    ;; (shen/shen.initialise_environment)
    (setq shen-environment-initialized t)))


;; * Calling Shen code from Emacs Lisp code with `shen-funcall'
;; ------------------------------------------------------------

(defun shen-funcall (fn &rest args)
  "Call Shen function FN (symbol or string) with ARGS from Emacs Lisp.

Example:

  (shen-funcall \\='append \\='(1 2) \\='(3 4))  → ( 1 2 3 4)
"
  (shen/ensure-environment-initialized)
  (let* ((sym (if (stringp fn) (intern fn) fn))
         (prefixed (if (shen/internal/symbol-prefixed-p sym)
                       sym
                     (shen/internal/prefix-symbol sym))))
    (shen/internal/apply-higher-order-function prefixed args)))

(defun shen-eval-string (code)
  "Read and evaluate a Shen expression string CODE, returning the Elisp result."
  (shen/shen.initialise_environment)
  (let ((parsed (shen/read-from-string code)))
    (shen/eval parsed)))


;; * Exposing Elisp functions to Shen with `shen-export-elisp' macro
;; -----------------------------------------------------------------

(defmacro shen-export-elisp (shen-name elisp-fn &optional bool-return)
  "Expose ELISP-FN to Shen as SHEN-NAME.
If BOOL-RETURN is non-nil, convert Elisp t/nil to Shen true/false."
  (let ((prefixed (shen/internal/prefix-symbol shen-name)))
    `(defun ,prefixed (&rest args)
       (let ((res (apply #',elisp-fn args)))
         ,(if bool-return
              '(shen/internal/predicate->shen res)
            'res)))))


;; * Generic Bridge: allow Shen to invoke any Elisp fruntion dynamically
;; ---------------------------------------------------------------------
;;
(defun shen/elisp.call (fn-name args)
  "Call Emacs Lisp function FN-NAME (string or symbol) with list ARGS.

In Shen: (elisp.call \"concat\" [\"Hello, \" \"Shen!\"]) → \"Hello, Shen!\"
"
  (let ((fn (if (stringp fn-name) (intern fn-name) fn-name)))
    (apply fn args)))


;;; --------------------------------------------------------------------------
(provide 'shen-elisp-ffi)

;;; shen-elisp-ffi.el ends here
