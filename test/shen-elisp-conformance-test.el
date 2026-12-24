;;; shen-elisp-conformance-test.el --- Test Shen Conformance  -*- lexical-binding: t; -*-

;; Author: Pierre Rouleau <prouleau001@gmail.com>
;; URL: https://github.com/pierre-rouleau/shen-elisp
;; Created   : Saturday, December 19 2026.
;; Version: 0.2.1
;; Package-Version: 20261222.1526
;; Keywords: languages, shen, elisp
;; Package-Requires: ((emacs "25.1"))
;; SPDX-License-Identifier: BSD-3-Clause

;; This file is part of the SHEN-ELISP package.
;; This file is not part of GNU Emacs.

;;; --------------------------------------------------------------------------
;;; Commentary:
;;
;;

;;; --------------------------------------------------------------------------
;;; Dependencies:
;;
;;
(require 'ert)
(require 'cl-lib)
(require 'shen-elisp-primitives)
(require 'shen-elisp)
(require 'shen-elisp-overlays)

;;; --------------------------------------------------------------------------
;;; Code:
;;

(declare-function shen/load "shen-elisp" (file))

(defconst shen-elisp-conformance-dir
  (file-name-as-directory
   (expand-file-name "test/shen-conformance"
                     (file-name-directory (locate-library "shen-elisp"))))
  "Directory containing the upstream Shen 43.9 conformance test suite.")

(ert-deftest shen-elisp-test-official-conformance-suite ()
  "Run the upstream Shen 43.9 `runme.shen' conformance suite non-interactively."
  (skip-unless (file-exists-p
                (expand-file-name "runme.shen" shen-elisp-conformance-dir)))
  (let* ((max-lisp-eval-depth (max max-lisp-eval-depth 100000))
         (output-symbol (intern (concat shen/prefix "*stoutput*")))
         (input-symbol (intern (concat shen/prefix "*stinput*")))
         (old-output (symbol-value output-symbol))
         (old-input (symbol-value input-symbol))
         (had-home (condition-case nil
                       (progn (shen/value '*home-directory*) t)
                     (error nil)))
         (old-home (and had-home (shen/value '*home-directory*)))
         (empty-input-buf (generate-new-buffer " *shen-conformance-empty-stdin*"))
         (chunks nil)
         (transcript-printed nil))
    (cl-progv (when (< emacs-major-version 29) '(max-specpdl-size))
           (when (< emacs-major-version 29) '(500000))
      (cl-labels ((print-transcript ()
                    (unless transcript-printed
                      (setq transcript-printed t)
                      (princ (format "\n>>>>>>>>>>>>>>>>>>>> BEGIN SHEN CONFORMANCE OUTPUT >>>>>>>>>>>>>>>>>>>>\n%s\n<<<<<<<<<<<<<<<<<<<<  END SHEN CONFORMANCE OUTPUT  <<<<<<<<<<<<<<<<<<<<\n\n"
                                     (apply #'string (nreverse chunks)))
                             #'external-debugging-output))))
        (unwind-protect
            (cl-letf (((symbol-function 'shen/y-or-n?)
                       (lambda (prompt)
                         (if (string-match-p "failed; continue" prompt)
                             (progn
                               (print-transcript)
                               (error "Shen conformance test failed (see transcript above)"))
                           'true)))
                      ((symbol-function 'shen/shen.pause-for-user) (lambda () nil)))
              (shen/set '*home-directory* shen-elisp-conformance-dir)
              (shen/set '*stinput* empty-input-buf)
              (shen/set '*stoutput*
                        (lambda (ch)
                          (when (characterp ch)
                            (push ch chunks))))
              (condition-case err
                  (shen/load "runme.shen")
                (error
                 (print-transcript)
                 (signal (car err) (cdr err))))
              (let ((transcript (apply #'string (nreverse chunks))))
                (should (string-match-p "pass rate \\.\\.\\. 100%" transcript))
                (should-not (string-match-p "failed \\.\\.\\. [1-9]" transcript))
                (should-not (string-match-p "failed with error" transcript))))
          (when (buffer-live-p empty-input-buf)
            (kill-buffer empty-input-buf))
          (set input-symbol old-input)
          (set output-symbol old-output)
          (shen/set '*home-directory* (if had-home old-home "")))))))

;; ---------------------------------------------------------------------------
(provide 'shen-elisp-conformance-test)
;;; shen-elisp-conformance-test.el ends here
