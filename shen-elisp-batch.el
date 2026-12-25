;;; shen-elisp-batch.el --- Headless command-line interface for shen-elisp -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Pierre Rouleau, Reuben Brooks

;; Author: Pierre Rouleau <prouleau001@gmail.com>
;; URL: https://github.com/pierre-rouleau/shen-elisp
;; Keywords: languages, shen, elisp
;; Package-Requires: ((emacs "25.1"))
;; SPDX-License-Identifier: BSD-3-Clause

;;; Commentary:

;; Run Shen from the command line without an interactive Emacs session.
;; Used by `bin/shen-elisp' and by tools that drive a Shen port over stdio.
;;
;; Usage (normally via `bin/shen-elisp'):
;;
;;   shen-elisp eval [-q] [-l FILE]... [-e EXPR | EXPR]...
;;   shen-elisp run FILE
;;   shen-elisp repl
;;   shen-elisp --version
;;
;; `eval' reads and evaluates Shen source in order, forwards anything written to
;; `*stoutput*' to stdout, and prints the value of the last `-e' expression.
;; `-q' sets Shen's `*hush*' flag so that `*stoutput*' output is suppressed
;; (file output is unaffected); the final expression value is still printed.
;; `run' evaluates a file without echoing the value of the last form.
;; `repl' reads expressions from stdin until EOF and prints each value; on EOF
;; it exits cleanly with status 0.
;;
;;; Code:

(require 'subr-x)
(require 'shen-elisp-primitives)
(require 'shen-elisp)

(defvar shen/batch--output-buffer nil
  "Buffer collecting characters written by Shen to `*stoutput*'.")

(defvar shen/batch--last-value nil
  "Value of the last Shen form evaluated by the batch interface.")

(defvar shen/batch--had-forms nil
  "Non-nil when the most recent evaluated source contained at least one form.")

(defvar shen/batch--error nil
  "Non-nil when a Shen evaluation failed.")

(defvar shen/batch--needs-newline nil
  "Non-nil when the last flushed `*stoutput*' did not end in a newline.")

(defun shen/batch--stoutput (char)
  "Collect CHAR (a character code) into `shen/batch--output-buffer'."
  (when (and shen/batch--output-buffer
             (integerp char)
             (>= char 0))
    (with-current-buffer shen/batch--output-buffer
      (insert (char-to-string char)))))

(defun shen/batch--init (&optional hush)
  "Initialize Shen streams for headless evaluation.
When HUSH is non-nil, set Shen's `*hush*' flag to `true', else `false'."
  (setq shen/batch--output-buffer (generate-new-buffer " *shen-batch-output*")
        shen/batch--last-value nil
        shen/batch--had-forms nil
        shen/batch--error nil
        shen/batch--needs-newline nil)
  (shen/set '*home-directory* default-directory)
  (shen/set '*stinput* (vector nil))
  (shen/set '*stoutput* #'shen/batch--stoutput)
  (shen/set '*hush* (if hush 'true 'false)))

(defun shen/batch--flush-output ()
  "Write collected `*stoutput*' characters to stdout and empty the buffer."
  (when shen/batch--output-buffer
    (with-current-buffer shen/batch--output-buffer
      (let ((text (buffer-string)))
        (when (> (length text) 0)
          (princ text)
          (setq shen/batch--needs-newline
                (not (string-suffix-p "\n" text)))))
      (erase-buffer))))

(defun shen/batch--cleanup ()
  "Release the batch output buffer."
  (when (buffer-live-p shen/batch--output-buffer)
    (kill-buffer shen/batch--output-buffer))
  (setq shen/batch--output-buffer nil))

(defun shen/batch-eval-source (source)
  "Evaluate Shen source string SOURCE and return the last value.
Uses Shen's own reader and compiler so macros, type declarations and
`define' forms behave exactly as they do in the REPL."
  (let ((forms (shen/read-from-string source)))
    (setq shen/batch--had-forms (consp forms))
    (dolist (form forms)
      (setq shen/batch--last-value
            (shen/eval-kl (shen/shen.shen->kl form)))))
  shen/batch--last-value)

(defun shen/batch--princ-stderr (text)
  "Write TEXT to standard error without trailing newlines.
In batch mode `message' writes to stderr; in an interactive session it
writes to the echo area."
  (message "%s" (replace-regexp-in-string "\n+\\'" "" text)))

(defun shen/batch--eval-source (source)
  "Evaluate SOURCE, recording any error in `shen/batch--error'."
  (condition-case err
      (shen/batch-eval-source source)
    (error
     (setq shen/batch--error err)
     (shen/batch--flush-output)
     (let ((msg (string-trim (error-message-string err))))
       (shen/batch--princ-stderr
        (if (string-prefix-p "Shen error:" msg)
            msg
          (format "Shen error: %s" msg))))
     nil)))

(defun shen/batch--read-file (path)
  "Return the contents of PATH as a string."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun shen/batch--format-value (value)
  "Format VALUE the way Shen's REPL prints it (unquoted strings)."
  (shen/shen.insert value "~A"))

(defun shen/batch--print-value (value)
  "Print VALUE on its own line, separating it from any prior `*stoutput*'."
  (when shen/batch--needs-newline
    (terpri)
    (setq shen/batch--needs-newline nil))
  (princ (format "%s\n" (shen/batch--format-value value))))

(defun shen/batch--input-incomplete-p (input)
  "Return non-nil if Shen source INPUT has unclosed parens or strings."
  (let ((len (length input))
        (i 0)
        (depth 0)
        (in-string nil)
        (escaped nil))
    (while (< i len)
      (let ((ch (aref input i)))
        (cond
         (in-string
          (cond
           (escaped (setq escaped nil))
           ((= ch ?\\) (setq escaped t))
           ((= ch ?\") (setq in-string nil))))
         ((and (= ch ?\\) (< (1+ i) len) (= (aref input (1+ i)) ?\\))
          ;; Skip Shen line comment through end of line.
          (while (and (< i len) (/= (aref input i) ?\n))
            (setq i (1+ i))))
         ((= ch ?\") (setq in-string t))
         ((= ch ?\() (setq depth (1+ depth)))
         ((= ch ?\)) (setq depth (max 0 (1- depth))))))
      (setq i (1+ i)))
    (or in-string (> depth 0))))

(defun shen/batch--parse-args (args)
  "Parse ARGS for the `eval' command.
Return a plist (:hush :load :expr).  `-l FILE' loads a source file,
`-e EXPR' (or a bare argument) evaluates an expression; `-q' sets hush."
  (let ((hush nil)
        (load-files nil)
        (exprs nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((string= arg "-q") (setq hush t))
         ((string= arg "-l")
          (unless args (user-error "Missing file argument for -l"))
          (push (pop args) load-files))
         ((string= arg "-e")
          (unless args (user-error "Missing expression argument for -e"))
          (push (pop args) exprs))
         ((string-prefix-p "-" arg)
          (user-error "Unknown option: %s" arg))
         (t (push arg exprs)))))
    (list :hush hush
          :load (nreverse load-files)
          :expr (nreverse exprs))))

(defun shen/batch-eval (args)
  "Run the `eval' command with ARGS."
  (let* ((opts (shen/batch--parse-args args))
         (hush (plist-get opts :hush))
         (print-value nil))
    (shen/batch--init hush)
    (dolist (file (plist-get opts :load))
      (shen/batch--eval-source (shen/batch--read-file file))
      (shen/batch--flush-output))
    (dolist (expr (plist-get opts :expr))
      (shen/batch--eval-source expr)
      (shen/batch--flush-output)
      (setq print-value shen/batch--had-forms))
    (when (and print-value (not shen/batch--error))
      (shen/batch--print-value shen/batch--last-value))
    (shen/batch--cleanup)
    (if shen/batch--error 1 0)))

(defun shen/batch-run (args)
  "Run the `run' command with ARGS (a single Shen source file)."
  (unless (= (length args) 1)
    (user-error "Usage: shen-elisp run FILE"))
  (shen/batch--init nil)
  (shen/batch--eval-source (shen/batch--read-file (car args)))
  (shen/batch--flush-output)
  (shen/batch--cleanup)
  (if shen/batch--error 1 0))

(defun shen/batch-repl ()
  "Read Shen expressions from stdin until EOF and print their values.
Accumulates lines while parentheses or strings remain open, and exits
cleanly with status 0 on EOF."
  (shen/batch--init nil)
  (let ((pending ""))
    (catch 'eof
      (while t
        (let ((line (condition-case nil
                        (read-from-minibuffer "")
                      (end-of-file nil))))
          (unless line
            (unless (string= (string-trim-right pending) "")
              (shen/batch--eval-source pending)
              (shen/batch--flush-output)
              (when (and shen/batch--had-forms (not shen/batch--error))
                (shen/batch--print-value shen/batch--last-value)))
            (throw 'eof nil))
          (setq pending (if (string= pending "") line (concat pending "\n" line)))
          (cond
           ((string= (string-trim-right pending) "")
            (setq pending ""))
           ((not (shen/batch--input-incomplete-p pending))
            (shen/batch--eval-source pending)
            (setq pending "")
            (shen/batch--flush-output)
            (when shen/batch--error
              (throw 'eof t))
            (when shen/batch--had-forms
              (shen/batch--print-value shen/batch--last-value))))))))
  (shen/batch--cleanup)
  (if shen/batch--error 1 0))

(defun shen/batch-main ()
  "Dispatch the command line in `command-line-args-left' and exit."
  (let ((args command-line-args-left))
    (setq command-line-args-left nil)
    ;; Emacs keeps the option terminator `--' in the left-over arguments.
    (when (equal (car args) "--")
      (setq args (cdr args)))
    (condition-case err
        (cond
         ((or (null args) (equal (car args) "repl"))
          (kill-emacs (shen/batch-repl)))
         ((member (car args) '("--version" "-V" "version"))
          (princ (format "%s\n" (shen/batch--format-value
                                (shen/batch-eval-source "(version)"))))
          (kill-emacs 0))
         ((string= (car args) "eval")
          (kill-emacs (shen/batch-eval (cdr args))))
         ((string= (car args) "run")
          (kill-emacs (shen/batch-run (cdr args))))
         (t
          (shen/batch--princ-stderr (format "Unknown command: %s" (car args)))
          (kill-emacs 1)))
      (user-error
       (shen/batch--princ-stderr (error-message-string err))
       (kill-emacs 1)))))

(provide 'shen-elisp-batch)

;;; shen-elisp-batch.el ends here
