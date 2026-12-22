;;; test-shen-repl.el --- Test Shen REPL  -*- lexical-binding: t; -*-

;; Created   : Friday, December 18 2026.
;; Author    : Pierre Rouleau <prouleau001@gmail.com>
;; Time-stamp: <2026-12-22 14:47:50 EST, updated by Pierre Rouleau>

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
  "Restore the exact output stream after interrupted evaluation."
  (let* ((storage (intern (concat shen/prefix "*stoutput*")))
         (was-bound (boundp storage))
         (old-output (when was-bound (symbol-value storage)))
         (real-eval (symbol-function 'shen/repl-eval))
         (real-value (symbol-function 'shen/value))
         (previous-output (lambda (_char) nil))
         (repl-output (lambda (_char) nil))
         during-eval after-eval exit-observed quit-escaped)
    (unwind-protect
        (with-temp-buffer
          (let ((*shen-repl* (buffer-name))
                (shen/repl-input nil))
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
                      ((symbol-function 'shen/compile)
                       (lambda (&rest _) 'test-form))
                      ((symbol-function 'shen/shen.record-it)
                       (lambda (&rest _) nil))
                      ((symbol-function 'shen/value)
                       (lambda (key)
                         (if (eq key 'shen.*history*)
                             nil
                           (funcall real-value key))))
                      ((symbol-function 'shen/@p)
                       (lambda (&rest _) 'test-pair))
                      ((symbol-function 'shen/shen.retrieve-from-history-if-needed)
                       (lambda (&rest _) 'test-pair))
                      ((symbol-function 'shen/fst)
                       (lambda (&rest _) 'test-form))
                      ((symbol-function 'shen/shen.update_history)
                       (lambda (&rest _) nil))
                      ((symbol-function 'shen/shen.toplevel)
                       (lambda (&rest _)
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
              (should (string-match-p "Interrupted" (buffer-string)))
              (should (string-match-p
                       (regexp-quote "(0-) ") (buffer-string))))))
      (if was-bound
          (set storage old-output)
        (makunbound storage)))))

;;; --------------------------------------------------------------------------
(provide 'test-shen-elisp-repl)

;;; test-shen-elisp-repl.el ends here
