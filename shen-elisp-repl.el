;;; shen-elisp-repl.el --- Shen REPL implemented in Elisp -*- lexical-binding: t; -*-

;; Copyright (c) 2015-2026 Aditya Siram. All Rights Reserved.
;; Copyright (c) 2026, Pierre Rouleau.

;; Author: Aditya Siram
;; Maintainer: Pierre Rouleau <prouleau001@gmail.com>
;; URL: https://github.com/pierre-rouleau/shen-elisp
;; Created   : 2015
;; Version: 2.0
;; Package-Version: 20261223.1149
;; Keywords: languages, shen, elisp
;; Package-Requires: ((emacs "25.1"))
;; SPDX-License-Identifier: BSD-3-Clause

;; This file is part of the SHEN-ELISP package.
;; This file is not part of GNU Emacs.


;; [[file:shen-elisp.org::*Shen REPL][Shen REPL:2]]
;; ---------------------------------------------------------------------------
;;; Code:

(require 'comint)
(require 'shen-elisp-primitives)
(require 'shen-elisp)
(require 'shen-elisp-overlays)
(require 'shen-elisp-ffi)         ; use: `shen/ensure-environment-initialized'

;; Shen REPL:2 ends here

;; [[file:shen-elisp.org::*Credits][Credits:1]]
(defconst shen/shen.credits
  (format "%s\n%s\n%s\n%s\n\n"
          "Shen, copyright (C) 2010-2026 Mark Tarver"
          (format "www.shenlanguage.org, %s" (shen/value '*version*))
          (format "running under %s, implementation: %s" (shen/value '*language*) (shen/value '*implementation*))
          (format "port %s ported by %s" (shen/value '*port*) (shen/value '*porters*))))
;; Credits:1 ends here

;; [[file:shen-elisp.org::*Prompt][Prompt:1]]
(defconst shen/repl-prompt-regex
  (rx line-start
      "("
      (1+ digit)
      (any "-+")
      ")"
      " "))
;; Prompt:1 ends here

;; [[file:shen-elisp.org::*Prompt][Prompt:2]]
(defun shen/make-prompt nil
  (format "(%d%s) "
          (shen/length (shen/value 'shen.*history*))
          (if (shen/internal/shen->predicate (shen/value 'shen.*tc*))
              "+"
            "-")))

(defvaralias 'shen/repl-mode-map 'shen/repl-map)
;; Prompt:2 ends here


;; [[file:shen-elisp.org::*Input Events][Input Events:1]]
(defvar shen/repl-map
  (let ((map (make-sparse-keymap)))
    (define-key map "\C-j" 'shen/repl-send-input)
    (define-key map "\C-m" 'shen/repl-return)
    (define-key map "\t" 'shen/repl-tab)
    map))


(defun shen/repl-input-incomplete-p (input)
  "Return non-nil if INPUT has an unfinished delimiter or comment.
This is a continuation check, not a full Shen syntax check."
  (let ((index 0)
        (size (length input))
        (stack nil)
        (in-string nil)
        (line-comment nil)
        (block-depth 0)
        (invalid nil))
    (while (and (< index size) (not invalid))
      (let ((char (aref input index))
            (next (and (< (1+ index) size)
                       (aref input (1+ index)))))
        (cond
         ;; A line comment can also occur inside a block comment.
         (line-comment
          (when (memq char '(?\n ?\r))
            (setq line-comment nil)))
         ((> block-depth 0)
          (cond
           ((and (eq char ?\\) (eq next ?\\))
            (setq line-comment t
                  index (1+ index)))
           ((and (eq char ?\\) (eq next ?*))
            (setq block-depth (1+ block-depth)
                  index (1+ index)))
           ((and (eq char ?*) (eq next ?\\))
            (setq block-depth (1- block-depth)
                  index (1+ index)))))
         (in-string
          (when (eq char ?\")
            (setq in-string nil)))
         ((and (eq char ?\\) (eq next ?\\))
          (setq line-comment t
                index (1+ index)))
         ((and (eq char ?\\) (eq next ?*))
          (setq block-depth 1
                index (1+ index)))
         ((eq char ?\")
          (setq in-string t))
         ((memq char '(?\( ?\[))
          (push char stack))
         ((memq char '(?\) ?\]))
          (if (eq (car stack)
                  (if (eq char ?\)) ?\( ?\[))
              (pop stack)
            ;; Submit mismatched delimiters so the reader reports an error.
            (setq invalid t)))))
      (setq index (1+ index)))
    (and (not invalid)
         (or stack in-string (> block-depth 0))
         t)))

(defun shen/repl-return ()
    "Submit the current Shen REPL input or insert a newline if incomplete.
When point precedes the process mark, delegate immediately to
`shen/repl-send-input'.  Otherwise, move point to the end of the buffer
and check the editable input via `shen/repl-input-incomplete-p'; insert a
newline if more input is required, or send the input to the REPL."
  (interactive)
  (let ((process (get-buffer-process (current-buffer))))
    (unless process
      (user-error "Current buffer has no process"))
    (if (< (point) (marker-position (process-mark process)))
        ;; Keep comint's existing behavior for input in the transcript.
        (shen/repl-send-input)
      ;; Check and submit the complete editable input, not a prefix of it.
      (goto-char (point-max))
      (if (shen/repl-input-incomplete-p
           (buffer-substring-no-properties (process-mark process) (point)))
          (insert "\n")
        (shen/repl-send-input)))))

(defun shen/repl-tab ()
    "Complete the symbol or filename at point in the Shen REPL."
  (interactive)
  (completion-at-point))

(defun shen/repl-complete-filename ()
  "Complete filenames when point is inside a string literal in the Shen REPL.
Use `parse-partial-sexp' from `comint-last-input-start' to check whether
point is inside a string and delegate to `comint-filename-completion'."
  (when (nth 3 (parse-partial-sexp comint-last-input-start (point)))
    (comint-filename-completion)))

(defun shen/repl-completion-at-point ()
  "Return completion data for Shen function symbols at point.
Determine the symbol bounds around point, collect all bound symbols
prefixed with `shen/prefix' into an obarray without the prefix, and
annotate candidates with `shen/repl-annotate-type-or-arity'."
  (let* ((pos (point))
         (beg (condition-case nil
                  (save-excursion
                    (backward-sexp 1)
                    (point))
                (scan-error pos)))
         (end
          (unless (or (eq beg (point-max))
                      (member (char-syntax (char-after beg))
                              '(?\s ?\" ?\( ?\))))
            (condition-case nil
                (save-excursion
                  (goto-char beg)
                  (forward-sexp 1)
                  (when (>= (point) pos)
                    (point)))
              (scan-error pos))))
         (shen-functions
          (let ((res (make-vector 100 0)))
            (mapatoms
             (lambda (S)
               (if (and (fboundp S) (string-prefix-p shen/prefix (symbol-name S)))
                   (intern (substring (symbol-name S) (length shen/prefix))
                           res))))
            res)))
    (list beg end shen-functions
          :annotation-function #'shen/repl-annotate-type-or-arity)))

(defun shen/repl-annotate-type-or-arity (S)
    "Return a completion annotation string for Shen symbol name S.
Look up S in Shen's `shen.*signedfuncs*' alist and return its formatted
type signature if present; otherwise fall back to its arity via
`shen/arity', or return an empty string if neither is available."
  (let ((signature (condition-case nil
                       (shen/value 'shen.*signedfuncs*)
                     (error nil))))
    (while (and signature
                (not (string-equal (symbol-name (car (car signature))) S)))
      (setq signature (cdr signature)))
    (if signature
        (format " : %s" (cdr (car signature)))
      (let ((arity (condition-case nil (shen/arity (intern S)) (error -1))))
        (if (not (eq arity -1))
            (format "%d" arity)
          "")))))
;; Input Events:1 ends here

;; [[file:shen-elisp.org::*Sending Input][Sending Input:1]]
(defvar shen/repl-input)
(defconst *shen-repl* "*shen-repl*")

(defun shen/repl-send-input ()
  "Send the current REPL input to Shen and display the result or error.
Invoke `comint-send-input', reset the per-evaluation counters via
`shen/shen.initialise_environment', and evaluate `shen/repl-input'
through `shen/repl-eval'.  Handle user interruptions and evaluation
errors by emitting a prompt to the REPL process, then move point to the
end of `*shen-repl*'."
  (interactive)
  (comint-send-input)
  (let ((process (shen/repl-process)))
    (condition-case ex
        (progn
          (shen/shen.initialise_environment)
          (shen/repl-eval (string-to-list shen/repl-input)))
      (quit
       (comint-output-filter
        process (format "\nInterrupted\n\n%s" (shen/make-prompt))))
      (error
       (comint-output-filter
        process (format "%s\n%s" ex (shen/make-prompt)))
       (signal (car ex) (cdr ex)))))
  (with-current-buffer *shen-repl*
    (goto-char (point-max))))

;; Sending Input:1 ends here

;; [[file:shen-elisp.org::*Evaluating User Input][Evaluating User Input:1]]
(defun shen/repl-standard-output-impl (process)
  "Return a buffered output stream function writing to comint PROCESS.
The returned closure accepts a character to enqueue for batched emission
to PROCESS via `comint-output-filter' (flushed after 0.1 seconds), or
`t' to flush any pending output immediately and cancel the timer."
  (let* ((output-buffer nil)
         (flush-timer nil)
         (flush-buffer
          (lambda ()
            (comint-output-filter
             process
             (apply #'string (nreverse output-buffer)))
            (redisplay)
            (setf output-buffer nil)
            (when flush-timer
              (cancel-timer flush-timer)
              (setf flush-timer nil)))))
    (lambda (char)
      (cond
       ((eq char t)
        (if output-buffer
            (funcall flush-buffer)
          (when flush-timer
            (cancel-timer flush-timer)
            (setq flush-timer nil))))
       ((characterp char)
        (push char output-buffer)
        (unless flush-timer
          (setq flush-timer (run-with-timer 0.1 nil flush-buffer))))))))
;; Evaluating User Input:1 ends here

;; [[file:shen-elisp.org::*Evaluating User Input][Evaluating User Input:2]]
(defun shen/repl-process ()
  "Return the current buffer's process."
  (get-buffer-process (current-buffer)))

(defun shen/repl-eval (input-string)
  "Evaluate INPUT-STRING as a Shen expression in the REPL.
Temporarily bind Shen's `*stinput*' stream to INPUT-STRING followed by a
newline and `*stoutput*' to a comint output handler, invoke
`shen/shen.read-evaluate-print', restore the original streams, and emit
any diagnostic message followed by the next prompt."
  (let* ((active-process (shen/repl-process))
         (input-symbol (intern (concat shen/prefix "*stinput*")))
         (previous-input (symbol-value input-symbol))
         (output-symbol (intern (concat shen/prefix "*stoutput*")))
         (previous-output (symbol-value output-symbol))
         (repl-output (shen/repl-standard-output-impl active-process))
         (diagnostic nil))
    (unwind-protect
        (condition-case ex
            (progn
              (shen/set '*stinput* (vector (append input-string '(10))))
              (shen/set '*stoutput* repl-output)
              (set-buffer (get-buffer *shen-repl*))
              (shen/shen.read-evaluate-print))
          (shen/error
           (setq diagnostic (format "%s" (nth 1 ex)))))
      ;; Restore the exact previous streams even if flushing fails.
      (let ((inhibit-quit t))
        (unwind-protect
            (funcall repl-output t)
          (set output-symbol previous-output)
          (set input-symbol previous-input))))
    (comint-output-filter
     active-process
     (if diagnostic
         (format "\n%s\n\n%s" diagnostic (shen/make-prompt))
       (format "\n%s" (shen/make-prompt))))))

;; Evaluating User Input:2 ends here

;; [[file:shen-elisp.org::*The REPL Mode][The REPL Mode:1]]
(defconst shen/syntax-table
  (let ((table (make-syntax-table lisp-mode-syntax-table)))
    (modify-syntax-entry 59 "_" table) ;; semi-colon
    (modify-syntax-entry ?, "_" table)
    (modify-syntax-entry ?# "_" table)
    (modify-syntax-entry ?' "_" table)
    (modify-syntax-entry ?` "_" table)
    table))

(defun shen/repl-shen-mode-available-p ()
  "Return non-nil if Shen highlighting is available."
  (let ((available
         (condition-case nil
             (progn
               ;; The mode may be installed without an active autoload.
               (unless (and (fboundp 'shen-mode)
                            (boundp 'shen-font-lock-keywords)
                            (boundp 'shen-mode-syntax-table))
                 (require 'shen-mode nil t))
               (and (fboundp 'shen-mode)
                    (boundp 'shen-font-lock-keywords)
                    (boundp 'shen-mode-syntax-table)))
           (error nil))))
    (unless available
      (display-warning
       'shen-repl
       "shen-mode is unavailable or could not be loaded. Install it for REPL syntax highlighting."
       :warning))
    available))

;; Fontify input separately so output cannot affect its syntax.
(defvar-local shen/repl--highlighting-enabled nil)
(defvar-local shen/repl--live-overlays nil)

(defun shen/repl--enable-highlighting ()
  "Load optional Shen highlighting or warn and leave it disabled."
  (setq shen/repl--highlighting-enabled
        (condition-case nil
            (progn
              (unless (and (fboundp 'shen-mode)
                           (boundp 'shen-font-lock-keywords)
                           (boundp 'shen-mode-syntax-table))
                (require 'shen-mode nil t))
              (and (fboundp 'shen-mode)
                   (boundp 'shen-font-lock-keywords)
                   (boundp 'shen-mode-syntax-table)))
          (error nil)))
  (unless shen/repl--highlighting-enabled
    (display-warning
     'shen-repl
     "shen-mode is unavailable. Install it for REPL syntax highlighting."
     :warning)))

(defun shen/repl--clear-live-highlighting ()
  (mapc #'delete-overlay shen/repl--live-overlays)
  (setq shen/repl--live-overlays nil))

(defun shen/repl--highlight-region (beg end)
  "Return highlighting overlays for the input between BEG and END."
  (when (and (fboundp 'shen-mode)
             (boundp 'shen-font-lock-keywords)
             (boundp 'shen-mode-syntax-table))
    (condition-case err
        (let ((text (buffer-substring-no-properties beg end)))
          (let ((spans
                 (with-temp-buffer
                   (insert text)
                   (set-syntax-table shen-mode-syntax-table)
                   (setq-local font-lock-defaults '(shen-font-lock-keywords))
                   (font-lock-mode 1)
                   (font-lock-ensure)
                   (let ((pos (point-min)) spans)
                     (while (< pos (point-max))
                       (let ((next (next-single-property-change
                                    pos 'face nil (point-max)))
                             (face (get-text-property pos 'face)))
                         (when face
                           (push (list (1- pos) (1- next) face) spans))
                         (setq pos next)))
                     (nreverse spans)))))
            (mapcar
             (lambda (span)
               (let ((overlay (make-overlay (+ beg (nth 0 span))
                                            (+ beg (nth 1 span)))))
                 (overlay-put overlay 'face (nth 2 span))
                 (overlay-put overlay 'shen/repl-highlighting t)
                 (overlay-put overlay 'evaporate t)
                 overlay))
             spans)))
      (error
       (setq shen/repl--highlighting-enabled nil)
       (display-warning 'shen-repl
                        (format "Shen highlighting failed: %s"
                                (error-message-string err))
                        :warning)
       nil))))

(defun shen/repl--refresh-highlighting (&rest _ignored)
  "Rehighlight the current editable input."
  (when shen/repl--highlighting-enabled
    (shen/repl--clear-live-highlighting)
    (let ((process (get-buffer-process (current-buffer))))
      (when process
        (setq shen/repl--live-overlays
              (shen/repl--highlight-region
               (marker-position (process-mark process)) (point-max)))))))

(defun shen/repl--remove-highlighting ()
  (remove-overlays (point-min) (point-max) 'shen/repl-highlighting t)
  (setq shen/repl--live-overlays nil))

(defun shen/repl-input-sender (_proc input)
  "Set `shen/repl-input' to INPUT."
  (when shen/repl--highlighting-enabled
    (shen/repl--clear-live-highlighting)
    (shen/repl--highlight-region
     (marker-position comint-last-input-start)
     (marker-position comint-last-input-end)))
  (setq shen/repl-input input))

(defun shen/repl-pm ()
  "Return the process mark of the current buffer."
  (process-mark (get-buffer-process (current-buffer))))

(defun shen/repl-set-pm (pos)
  "Set the process mark in the current buffer to POS."
  (set-marker (process-mark (get-buffer-process (current-buffer))) pos))

(define-derived-mode shen/repl-mode comint-mode "shen-repl-mode"
  :syntax-table shen/syntax-table
  (shen/repl--enable-highlighting)
  (when shen/repl--highlighting-enabled
    (add-hook 'after-change-functions #'shen/repl--refresh-highlighting nil t)
    (add-hook 'comint-output-filter-functions
              #'shen/repl--refresh-highlighting nil t)
    (add-hook 'change-major-mode-hook #'shen/repl--remove-highlighting nil t))
  (setq-local comint-prompt-regexp shen/repl-prompt-regex)
  (setq-local comint-use-prompt-regexp t)
  (setq-local comint-prompt-read-only t)
  (setq-local comint-input-sender 'shen/repl-input-sender)
  (setq-local comint-process-echoes nil)
  (setq-local comment-use-syntax 'undecided)
  (setq-local completion-at-point-functions
              '(comint-replace-by-expanded-history
                shen/repl-complete-filename
                shen/repl-completion-at-point))
  (unless (comint-check-proc (current-buffer))
    (condition-case nil
        (start-process "shen/repl" (current-buffer) "cat")
      (file-error (start-process "shen/repl" (current-buffer) "hexl")))
    (set-process-query-on-exit-flag (shen/repl-process) nil)
    (goto-char (point-max))
    (setq-local comint-inhibit-carriage-motion t)
    (insert shen/shen.credits)
    (shen/repl-set-pm (point-max))
    (comint-output-filter (shen/repl-process) "(0-) ")
    (set-marker comint-last-input-start (shen/repl-pm))
    (set-process-filter (get-buffer-process (current-buffer)) 'comint-output-filter)))

;; The REPL Mode:1 ends here

;; [[file:shen-elisp.org::*Starting the REPL][Starting the REPL:1]]
;;;###autoload
(defun shen/repl ()
  "Shen REPL implemented in Emacs Lisp.

- Stop long running evaluation with \\[keyboard-quit].
- Stop the REPL by typing \\=C-d

Some REPL features which you might expect may not be available.  Please
report any you may find.  Currently the non-supported feature is that
line comments and complete block comments are supported, but block
comments cannot span submissions."
  (interactive)
  (let (old-point)
    (unless (get-buffer *shen-repl*)
      (with-current-buffer (get-buffer-create *shen-repl*)
        (make-local-variable 'lexical-binding)
        (load "shen-elisp-primitives")
        (load "shen-elisp")
        (load "shen-elisp-overlays")
        (setq lexical-binding 't)
        (shen/ensure-environment-initialized)
        (shen/set 'shen.*history* '())
        (shen/set '*home-directory* "")
        (shen/set 'shen.*tc* 'false)
        (unless (zerop (buffer-size))
          (setq old-point (point)))
        (shen/repl-mode)))
    (switch-to-buffer *shen-repl*)
    (when old-point (push-mark old-point))))
;; Starting the REPL:1 ends here

;; [[file:shen-elisp.org::*Provide it][Provide it:1]]
(provide 'shen-elisp-repl)
;; Provide it:1 ends here
