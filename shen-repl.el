;;; shen-repl.el --- Shen REPL -*- lexical-binding: t; -*-

;; Copyright (c) 2015-2026 Aditya Siram. All Rights Reserved.
;; BSD 3-Clause License: http://opensource.org/licenses/BSD-3-Clause

;; [[file:shen-elisp.org::*Shen REPL][Shen REPL:2]]

;; ---------------------------------------------------------------------------
;;; Code:

(require 'comint)
(require 'shen-primitives)
(require 'shen-elisp)
(require 'shen-overlays)

;; Shen REPL:2 ends here

;; [[file:shen-elisp.org::*Credits][Credits:1]]
(defconst shen/shen.credits
  (format "%s\n%s\n%s\n%s\n\n"
          "Shen, copyright (C) 2010-2015 Mark Tarver"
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

(defun shen/repl-return nil
  (interactive)
  (shen/repl-send-input))

(defun shen/repl-tab nil
  (interactive)
  (completion-at-point))

(defun shen/repl-complete-filename nil
  (when (nth 3 (parse-partial-sexp comint-last-input-start (point)))
    (comint-filename-completion)))

(defun shen/repl-completion-at-point nil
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
  (let ((signature shen/shen.*signedfuncs*))
    (while (and signature
                (not (string-equal (symbol-name (car (car signature))) S)))
      (setq signature (cdr signature)))
    (if signature
        (format " : %s" (cdr (car signature)))
      (let ((arity (condition-case nil (shen/arity S) (error -1))))
        (if (not (eq arity -1))
            (format "%d" arity)
          "")))))
;; Input Events:1 ends here

;; [[file:shen-elisp.org::*Sending Input][Sending Input:1]]
(defvar shen/repl-input)
(defconst *shen-repl* "*shen-repl*")

(defun shen/repl-send-input ()
  (interactive)
  (progn
    (comint-send-input)
    (condition-case ex
        (progn
          (shen/shen.initialise_environment)
          (shen/repl-eval (string-to-list shen/repl-input)))
      (error
       (comint-output-filter (shen/repl-process) (format "%s\n%s" ex  (shen/make-prompt)))
       (signal (car ex) (cdr ex))))
    (with-current-buffer *shen-repl*
      (goto-char (point-max)))))
;; Sending Input:1 ends here

;; [[file:shen-elisp.org::*Evaluating User Input][Evaluating User Input:1]]
(defun shen/repl-standard-output-impl (process)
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
      (let (flush-now)
        (cond ((and (eq char t) output-buffer)
               (setf flush-now t))
              ((characterp char)
               (push char output-buffer)))
        (if flush-now
            (funcall flush-buffer)
          (unless flush-timer
            (setf flush-timer (run-with-timer 0.1 nil flush-buffer))))))))
;; Evaluating User Input:1 ends here

;; [[file:shen-elisp.org::*Evaluating User Input][Evaluating User Input:2]]
(defun shen/repl-process ()
  "Return the current buffer's process."
  (get-buffer-process (current-buffer)))

(defun shen/repl-eval (input-string)
  "Evaluate INPUT-STRING as a Shen form."
  (let* ((active-process (shen/repl-process))
         ;; (shen/repl-temp-buffer)
         (clean-up (lambda (active-process &optional ex)
                     (progn
                       (funcall (shen/value '*stoutput*) t)
                       (comint-output-filter active-process
                                             (if ex
                                                 (format "\n%s\n\n%s" (nth 1 ex) (shen/make-prompt))
                                               (format "\n%s" (shen/make-prompt))))
                       (shen/set '*stoutput* standard-output)))))
    (condition-case ex
        (progn
          (shen/set '*stoutput* (shen/repl-standard-output-impl active-process))
          (set-buffer (get-buffer *shen-repl*))
          (let ((Lineread
                 (shen/compile #'shen/shen.<st_input> (append input-string '(10))
                               (lambda (Err) (signal (car Err) (cdr Err))))))
            (shen/shen.record-it input-string)
            (let* ((history (shen/value 'shen.*history*))
                   (newline-read (shen/shen.retrieve-from-history-if-needed
                                  (shen/@p Lineread input-string)
                                  history))
                   (parsed (shen/fst newline-read)))
              (if (not parsed)
                  (funcall clean-up active-process)
                (progn
                  (shen/shen.update_history newline-read history)
                  (shen/shen.toplevel parsed)
                  (funcall (shen/value '*stoutput*) t)
                  (comint-output-filter active-process
                                        (format "\n%s" (shen/make-prompt))))))))
      (shen/error (funcall clean-up active-process ex)))))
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

The port is still alpha so some REPL features which you might expect are not
available. This is being addressed. Starting with the most unpleasant:

- multi-line definitions are not allowed in the REPL. If you hit Return before
  completing a function definition, for example, the REPL spits out a cryptic
  error with a list of bytes.
- \\[keyboard-quit]  does not work and is ignore.
- When expressions/functions, etc are compiled to Elisp the byte-compiler spits
  out warnings that may steal focus away from the REPL.
- Line comments and complete block comments are supported, but block comments
  cannot span submissions.
"
  (interactive)
  (let (old-point)
    (unless (get-buffer *shen-repl*)
      (with-current-buffer (get-buffer-create *shen-repl*)
        (make-local-variable 'lexical-binding)
        (load "shen-primitives")
        (load "shen-elisp")
        (load "shen-overlays")
        (setq lexical-binding 't)
        (shen/set 'shen.*history* '())
        (shen/set '*home-directory* "")
        (shen/set 'shen.*tc* 'false)
        (unless (zerop (buffer-size)) (setq old-point (point)))
        (shen/repl-mode)))
    (switch-to-buffer *shen-repl*)
    (when old-point (push-mark old-point))))
;; Starting the REPL:1 ends here

;; [[file:shen-elisp.org::*Provide it][Provide it:1]]
(provide 'shen-repl)
;; Provide it:1 ends here
