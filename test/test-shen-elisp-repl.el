;;; test-shen-repl.el --- Test Shen REPL  -*- lexical-binding: t; -*-

;; Created   : Friday, December 18 2026.
;; Author    : Pierre Rouleau <prouleau001@gmail.com>
;; Time-stamp: <2026-12-23 11:08:21 EST, updated by Pierre Rouleau>

;;; --------------------------------------------------------------------------
;;; Commentary:
;;
;;

;;; --------------------------------------------------------------------------
;;; Dependencies:
;;
;;

;;; --------------------------------------------------------------------------
;;; Code:
;;

(require 'ert)
(require 'cl-lib)
(require 'shen-elisp-repl)

(defvar shen/repl-input)

(ert-deftest shen-repl-restores-output-after-quit ()
  "Restore the exact input and output streams after interrupted evaluation."
  (let* ((input-storage    (intern (concat shen/prefix "*stinput*")))
         (was-input-bound  (boundp input-storage))
         (old-input        (when was-input-bound (symbol-value input-storage)))
         (output-storage   (intern (concat shen/prefix "*stoutput*")))
         (was-output-bound (boundp output-storage))
         (old-output       (when was-output-bound (symbol-value output-storage)))
         (real-eval        (symbol-function 'shen/repl-eval))
         (previous-input   (vector nil))
         (previous-output  (lambda (_char) nil))
         (repl-output      (lambda (_char) nil))
         during-eval after-eval exit-observed quit-escaped)
    (unwind-protect
        (with-temp-buffer
          (let ((*shen-repl* (buffer-name))
                (shen/repl-input nil))
            (shen/set '*stinput* previous-input)
            (shen/set '*stoutput* previous-output)
            (cl-letf (((symbol-function 'comint-send-input)
                       (lambda (&rest _)
                         (setq shen/repl-input "(test)")))
                      ((symbol-function 'shen/shen.initialise_environment)
                       (lambda () nil))
                      ((symbol-function 'shen/repl-process)
                       (lambda () nil))
                      ((symbol-function 'shen/repl-standard-output-impl)
                       (lambda (_process) repl-output))
                      ((symbol-function 'shen/shen.read-evaluate-print)
                       (lambda ()
                         (setq during-eval (shen/value '*stoutput*))
                         (signal 'quit nil)))
                      ((symbol-function 'shen/make-prompt)
                       (lambda () "(0-) "))
                      ((symbol-function 'comint-output-filter)
                       (lambda (_process text) (insert text)))
                      ((symbol-function 'shen/repl-eval)
                       (lambda (input)
                         (unwind-protect
                             (funcall real-eval input)
                           (setq after-eval (shen/value '*stoutput*)
                                 exit-observed t)))))
              ;; Catch an unexpected escape so ERT can report a failure.
              (condition-case nil
                  (shen/repl-send-input)
                (quit (setq quit-escaped t)))
              (should (eq during-eval repl-output))
              (should exit-observed)
              (should (eq after-eval previous-output))
              (should-not quit-escaped)
              (should (eq (shen/value '*stoutput*) previous-output))
              (should (eq (shen/value '*stinput*) previous-input))
              (should (string-match-p "Interrupted" (buffer-string)))
              (should (string-match-p
                       (regexp-quote "(0-) ") (buffer-string))))))
      (if was-input-bound
          (set input-storage old-input)
        (makunbound input-storage))
      (if was-output-bound
          (set output-storage old-output)
        (makunbound output-storage)))))

;;; --------------------------------------------------------------------------
(provide 'test-shen-elisp-repl)

;;; test-shen-elisp-repl.el ends here
