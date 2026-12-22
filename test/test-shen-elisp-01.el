;;; test-shen-01.el --- Test code  -*- lexical-binding: t; -*-

;; Created   : Friday, December 18 2026.
;; Author    : Pierre Rouleau <prouleau001@gmail.com>
;; Time-stamp: <2026-12-22 14:37:44 EST, updated by Pierre Rouleau>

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
(require 'shen-elisp-primitives)


(ert-deftest shen-partial-application-preserves-arguments ()
  (let* ((vector (make-hash-table))
         (factory (eval (shen/internal/make-lambda-expression
                         'shen/address-> 3 1)
                        t))
         (set-index (funcall factory vector))
         (result (funcall (funcall set-index 7) 'stored)))
    (should (eq result vector))
    (should (eq (gethash 7 vector) 'stored))))


;; Test missing and assigned values, error handling
(ert-deftest shen-value-handles-missing-and-assigned-values ()
  (let* ((key (make-symbol (make-temp-name "ert-shen-value-")))
         (storage (intern (concat shen/prefix (symbol-name key))))
         (was-bound (boundp storage))
         (old-value (when was-bound (symbol-value storage))))
    (unwind-protect
        (progn
          (makunbound storage)
          (should-error (shen/value key))

          (shen/set key 42)
          (should (= (shen/value key) 42))

          ;; Set the storage directly to test lookup of an assigned nil.
          (set storage nil)
          (should (null (shen/value key)))

          (should-error (shen/value 42) :type 'wrong-type-argument))
      (if was-bound
          (set storage old-value)
        (makunbound storage)))))

(ert-deftest shen-trap-error-catches-shen-error ()
  (should
   (eq 'shen/error
       (shen/trap-error (shen/simple-error "test error")
                        (lambda (err) (car err))))))

(ert-deftest shen-partial-application-with-two-initial-arguments ()
  (let* ((vector (make-hash-table))
         (factory (eval (shen/internal/make-lambda-expression
                         'shen/address-> 3 2)
                        t))
         (set-value (funcall factory vector 7)))
    (should (eq (funcall set-value 'stored) vector))
    (should (eq (gethash 7 vector) 'stored))))

;;; --------------------------------------------------------------------------
(provide 'test-shen-01)

;;; test-shen-01.el ends here
