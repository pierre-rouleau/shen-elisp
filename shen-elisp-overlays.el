;;; shen-overlays.el --- Shen replacement functions  -*- lexical-binding: t; -*-
;; [[file:shen-elisp.org::*License][License:1]]

;; Copyright (c) 2015-2026 Aditya Siram. All Rights Reserved.
;; Copyright (c) 2026, Pierre Rouleau.

;; Author: Aditya Siram
;; Maintainer: Pierre Rouleau <prouleau001@gmail.com>
;; URL: https://github.com/pierre-rouleau/shen-elisp
;; Created   : 2015
;; Version: 0.2.1
;; Package-Version: 20261222.1526
;; Keywords: convenience, languages
;; Package-Requires: ((emacs "25.1"))
;; SPDX-License-Identifier: BSD-3-Clause

;; This file is part of the SHEN-ELISP package.
;; This file is not part of GNU Emacs.

;; License:1 ends here
;; ---------------------------------------------------------------------------
;;; Code


;; [[file:shen-elisp.org::*Questions][Questions:1]]
(require 'shen-elisp-primitives)
(require 'shen-elisp)


(defun shen/y-or-n? (S)
  (progn
    (shen/shen.prhush (shen/shen.proc-nl S) (shen/stoutput))
    (let ((Input (format "%s" (read-from-minibuffer " (y/n) " ))))
      (cond
       ((string-equal Input "y") 'true)
       ((string-equal Input "n") 'false)
       (t (progn
            (shen/shen.prhush  "please answer y or n~%" (shen/stoutput))
            (shen/y-or-n? S)))))))

(defun shen/shen.pause-for-user nil
  (let ((Byte (read-from-minibuffer "")))
    (if (and (= 1 (length Byte)) (= (string-to-char Byte) ?^))
        (shen/simple-error "input aborted\n")
      (shen/nl 1))))
;; Questions:1 ends here

;; [[file:shen-elisp.org::*Changing Directories][Changing Directories:1]]
(defun shen/cd (Path)
  (if (shen/internal/shen->predicate (shen/= Path ""))
      (shen/set '*home-directory* "")
    (let ((PathString (concat Path "/")))
      (progn
        (setq default-directory PathString)
        (shen/set '*home-directory* PathString))
      PathString)))
;; Changing Directories:1 ends here

;; [[file:shen-elisp.org::*Provide it][Provide it:1]]
(provide 'shen-elisp-overlays)
;; Provide it:1 ends here
