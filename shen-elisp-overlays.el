;;; shen-overlays.el --- Shen replacement functions  -*- lexical-binding: t; -*-
;; [[file:shen-elisp.org::*License][License:1]]

;; Copyright (c) 2015-2026 Aditya Siram. All Rights Reserved.
;; Copyright (c) 2026, Pierre Rouleau.

;; Author: Aditya Siram
;; Maintainer: Pierre Rouleau <prouleau001@gmail.com>
;; URL: https://github.com/pierre-rouleau/shen-elisp
;; Created   : 2015
;; Version: 2.0
;; Package-Version: 20261223.1149
;; Keywords: convenience, languages
;; Package-Requires: ((emacs "25.1"))
;; SPDX-License-Identifier: BSD-3-Clause

;; This file is part of the SHEN-ELISP package.
;; This file is not part of GNU Emacs.

;; License:1 ends here

;; Modifications in version 2.0 and later
;; ======================================
;;
;; Version 2.0
;; - Add docstrings to functions.
;;
;; - Support For Shen 43.9
;;   - Modified `shen/y-or-n?': calls hen/shen.pr instead of shen/shen.prhush,
;;     as it was removed between Shen 17 and 43.9: ((pr String Stream))
;;     now prints unquoted strings directly to Stream (or *stoutput* when
;;     called as (pr String) in Shen), making shen.prhush redundant.

;; ---------------------------------------------------------------------------
;;; Code


;; [[file:shen-elisp.org::*Questions][Questions:1]]
(require 'shen-elisp-primitives)
(require 'shen-elisp)


(defun shen/y-or-n? (S)
  "Prompt the user with string S and read a `y' or `n' response.
Print S after expanding Shen newline directives via `shen/shen.proc-nl',
then prompt in the minibuffer until the user enters `y' (returning
`true') or `n' (returning `false')."
  (progn
    (shen/pr (shen/shen.proc-nl S) (shen/stoutput))
    (let ((Input (format "%s" (read-from-minibuffer " (y/n) " ))))
      (cond
       ((string-equal Input "y") 'true)
       ((string-equal Input "n") 'false)
       (t (progn
            (shen/pr "please answer y or n~%" (shen/stoutput))
            (shen/y-or-n? S)))))))

(defun shen/shen.pause-for-user ()
  "Pause execution and wait for user input from the minibuffer.
Signal an aborted-input error if the user enters `^', otherwise emit a
newline via `shen/nl'."
  (let ((Byte (read-from-minibuffer "")))
    (if (and (= 1 (length Byte)) (= (string-to-char Byte) ?^))
        (shen/simple-error "input aborted\n")
      (shen/nl 1))))
;; Questions:1 ends here

;; [[file:shen-elisp.org::*Changing Directories][Changing Directories:1]]
(defun shen/cd (Path)
  "Change Shen's `*home-directory*' and Emacs's `default-directory' to PATH.
If PATH is the empty string, reset `*home-directory*' to `\"\"' without
changing `default-directory'."
  (if (shen/internal/shen->predicate (shen/= Path ""))
      (shen/set '*home-directory* "")
    (let ((PathString (concat Path "/")))
      (progn
        (setq default-directory PathString)
        (shen/set '*home-directory* PathString))
      PathString)))
;; Changing Directories:1 ends here

;; [[file:shen-elisp.org::*Provide it][Provide it:1]]
;; ---------------------------------------------------------------------------
(provide 'shen-elisp-overlays)
;; Provide it:1 ends here
