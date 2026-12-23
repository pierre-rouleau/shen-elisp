;;; shen-elisp-io-test.el --- Test shen-elisp I/O  -*- lexical-binding: t; -*-
;; Copyright (C) 2026  Pierre Rouleau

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

;;; --------------------------------------------------------------------------
;;; Code:
;;

(require 'ert)
(require 'shen-elisp-primitives)
(require 'shen-elisp)

;; Notice how rel-name ("ro-test.txt" and "rw-test.txt") matches how Shen's
;; (open "file.txt" 'in) is normally called relative to *home-directory*
;; (the Shen working directory), while shen-elisp-test--with-temp-home
;; automatically creates and deletes the entire temporary directory tree in
;; unwind-protect—leaving zero leftover files or open buffers even if a test
;; fails.

(declare-function shen/read-from-string "shen-elisp" (str))
(declare-function shen/shen.shen->kl "shen-elisp" (form))
(declare-function shen/eval-kl "shen-elisp-primitives" (kl))

(defun shen-elisp-test--eval-shen (shen-code-string)
  "Read and evaluate SHEN-CODE-STRING in the Shen runtime."
  (let* ((forms (shen/read-from-string shen-code-string))
         (result nil))
    (dolist (form forms result)
      (setq result (shen/eval-kl (shen/shen.shen->kl form))))))


(defmacro shen-elisp-test--with-temp-home (&rest body)
  "Run BODY with Shen's `*home-directory*' bound to a temporary directory."
  (declare (indent 0))
  `(let* ((temp-home (file-name-as-directory (make-temp-file "shen-home-" t)))
          (had-home (condition-case nil
                        (progn (shen/value '*home-directory*) t)
                      (error nil)))
          (old-home (and had-home (shen/value '*home-directory*))))
     (unwind-protect
         (progn
           (shen/set '*home-directory* temp-home)
           ,@body)
       (if had-home
           (shen/set '*home-directory* old-home)
         (shen/set '*home-directory* ""))
       (when (file-directory-p temp-home)
         (delete-directory temp-home t)))))

(ert-deftest shen-elisp-test-read-only-stream-error ()
  "Verify writing to an `in' stream raises Shen's read-only buffer error.
In the original Shen 17 code, `(not (local-variable-p \\='buffer-read-only S))'
evaluated to nil, bypassing Shen's error message and triggering a raw
Emacs `buffer-read-only' signal instead."
  (shen-elisp-test--with-temp-home
    (let* ((rel-name "ro-test.txt")
           (abs-file (expand-file-name rel-name (shen/value '*home-directory*))))
      (with-temp-file abs-file
        (insert "hello"))
      (let ((err (should-error
                  (shen-elisp-test--eval-shen
                   (format "(let S (open %S in)
                              (trap-error (write-byte 65 S)
                                          (lambda E (do (close S) (simple-error (error-to-string E))))))"
                           rel-name))
                  :type 'error)))
        (should (string-match-p "is read-only" (error-message-string err)))))))

(ert-deftest shen-elisp-test-byte-and-string-stream-io ()
  "Test `open', `char-stream?', `write-byte', `write-string', `read-byte', and `read-unit-string'."
  (shen-elisp-test--with-temp-home
    (let ((rel-name "rw-test.txt"))
      ;; 1. Write bytes and a Unicode string from Shen
      (let ((write-res
             (shen-elisp-test--eval-shen
              (format "(let S (open %S out)
                         (let IsChar (char-stream? S)
                           (do (write-byte 65 S)
                               (write-string \"BCé\" S)
                               (close S)
                               IsChar)))"
                      rel-name))))
        (should (eq write-res 'true)))

      ;; 2. Read back with `read-byte' and `read-unit-string'
      (let ((read-res
             (shen-elisp-test--eval-shen
              (format "(let S (open %S in)
                         (let B1 (read-byte S)
                           (let U1 (read-unit-string S)
                             (let U2 (read-unit-string S)
                               (let U3 (read-unit-string S)
                                 (let Eof (read-unit-string S)
                                   (do (close S)
                                       [B1 U1 U2 U3 Eof])))))))"
                      rel-name))))
        (should (equal read-res '(65 "B" "C" "é" "")))))))

;;; --------------------------------------------------------------------------
(provide 'shen-elisp-io-test)

;;; shen-elisp-io-test.el ends here
