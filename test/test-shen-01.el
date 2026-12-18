;;; test-shen-01.el --- Test code  -*- lexical-binding: t; -*-

;; Created   : Friday, December 18 2026.
;; Author    : Pierre Rouleau <prouleau001@gmail.com>
;; Time-stamp: <2026-12-18 00:18:58 EST, updated by Pierre Rouleau>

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

(ert-deftest shen-partial-application-preserves-arguments ()
  (let* ((vector (make-hash-table))
         (factory (eval (shen/internal/make-lambda-expression
                         'shen/address-> 3 1)
                        t))
         (set-index (funcall factory vector))
         (result (funcall (funcall set-index 7) 'stored)))
    (should (eq result vector))
    (should (eq (gethash 7 vector) 'stored))))

;;; --------------------------------------------------------------------------
(provide 'test-shen-01)

;;; test-shen-01.el ends here
