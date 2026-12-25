;;; shen-elisp.el --- An implementation of the Shen programming language  -*- lexical-binding: t -*-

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


;; KLambda license notice:
;; Copyright (c) 2015, Mark Tarver
;; 
;; All rights reserved.
;; 
;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions are met:
;; 1. Redistributions of source code must retain the above copyright
;;    notice, this list of conditions and the following disclaimer.
;; 2. Redistributions in binary form must reproduce the above copyright
;;    notice, this list of conditions and the following disclaimer in the
;;    documentation and/or other materials provided with the distribution.
;; 3. The name of Mark Tarver may not be used to endorse or promote products
;;    derived from this software without specific prior written permission.
;; 
;; THIS SOFTWARE IS PROVIDED BY Mark Tarver ''AS IS'' AND ANY
;; EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
;; WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;; DISCLAIMED. IN NO EVENT SHALL Mark Tarver BE LIABLE FOR ANY
;; DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
;; (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
;; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND
;; ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
;; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;; SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

;;; Commentary:

;; This is an implementation of the Shen programming language in
;; Elisp.  It supports Shen 43.9 on Emacs 25.1 and later.
;;
;; The end goal is to provide:
;; 1. an easy way to play with Shen with Emacs; nothing else.
;; 2. a first-class development experience when writing Shen on Emacs,
;; 3. ability to call Emacs Lisp function from Shen and Shen code from
;;    Emacs Lisp.
;;
;; * Features
;; The *shen/repl* Emacs Lisp function that starts a Shen REPL inside Emacs.
;; It has the following features:
;;
;; 1. If shen-mode is available, the shen-elisp REPL buffer is fontified.
;; 2. Supports tab-completion of function names.
;; 3. It supports comments and expressions typed across multiple lines.
;; 4. Shen<-->Elisp FFI support:
;;    - Call Emacs Lisp function from Shen
;;      - Pre-register an Emacs Lisp function with the *shen-export-elisp* macro
;;        in your Emacs Lisp code and then call that function with the same name
;;        prefixed with ~elisp.~.
;;      - Call any Emacs Lisp function with the *elisp.call*
;;    - Call Shen functions from Emacs Lisp with *shen-funcall*
;; 5. Interrupt a long running expression in *shen/repl* by typing C-g
;; 6. Stop the *shen/repl* by typing C-d at an empty prompt or C-c C-d
;;    otherwise.
;;

;;; Code:

(require 'shen-elisp-primitives)
(setq max-lisp-eval-depth 60000)
(when (and (< emacs-major-version 29)
           (boundp 'max-specpdl-size))
  (with-no-warnings
    (setq max-specpdl-size 13000)))

(defun shen/shen.repl nil
  (shen/do (shen/shen.credits) (shen/shen.loop)))

(defun shen/shen.loop nil
  (cl-flet
      ((tail-trampoline nil
	 (shen/do (shen/shen.initialise_environment)
		  (shen/do (shen/shen.prompt)
			   (shen/do
			    (shen/trap-error
			     (shen/shen.read-evaluate-print)
			     (shen/lambda Z5815
					  (shen/shen.toplevel-display-exception
					   Z5815)))
			    (vector (list)))))))
    (let ((result (funcall #'tail-trampoline)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.toplevel-display-exception (V5816)
  (ignore V5816)
  (shen/do (shen/pr (shen/error-to-string V5816) (shen/stoutput))
	   (shen/nl 0)))

(defun shen/shen.credits nil
  (shen/do (shen/pr "
Shen, www.shenlanguage.org, copyright (C) 2010-2026, Mark Tarver
"
		    (shen/stoutput))
	   (shen/do (shen/pr (shen/cn "version: S" (shen/shen.app
						    (shen/value
						     '*version*)
						    (shen/cn
						     ", language: "
						     (shen/shen.app
						      (shen/value
						       '*language*)
						      (shen/cn
						       ", platform: "
						       (shen/shen.app
							(shen/value
							 '*implementation*)
							(shen/cn " "
								 (shen/shen.app
								  (shen/value
								   '*release*)
								  "
"
								  'shen.a))
							'shen.a))
						      'shen.a))
						    'shen.a))
			     (shen/stoutput))
		    (shen/pr (shen/cn "port " (shen/shen.app
					       (shen/value '*port*)
					       (shen/cn ", ported by "
							(shen/shen.app
							 (shen/value
							  '*porters*)
							 "

"
							 'shen.a))
					       'shen.a))
			     (shen/stoutput)))))

(defun shen/shen.initialise_environment nil
  (shen/do (shen/set 'shen.*call* 0) (shen/set 'shen.*infs* 0)))

(defun shen/shen.prompt nil
  (shen/if (shen/value 'shen.*tc*) (shen/pr (shen/cn "
("
						     (shen/shen.app
						      (shen/length
						       (shen/value
							'shen.*history*))
						      "+) " 'shen.a))
					    (shen/stoutput))
	   (shen/pr (shen/cn "
("
			     (shen/shen.app
			      (shen/length
			       (shen/value 'shen.*history*))
			      "-) " 'shen.a))
		    (shen/stoutput))))

(defun shen/shen.read-evaluate-print nil
  (shen/let W5817 (shen/value 'shen.*package*)
	    (shen/let W5818
		      (shen/shen.package-user-input W5817
						    (shen/lineread
						     (shen/stinput)))
		      (shen/let W5819 (shen/shen.update-history)
				(shen/shen.evaluate-lineread W5818
							     W5819
							     (shen/value
							      'shen.*tc*))))))

(defun shen/shen.package-user-input (V5820 V5821)
  (ignore V5820 V5821)
  (shen/cond ((shen/= 'null V5820) V5821)
	     (shen/true
	      (shen/let W5822 (shen/str V5820)
			(shen/let W5823 (shen/external V5820)
				  (shen/map
				   (shen/lambda Z5824
						(shen/shen.pui-h W5822
								 W5823
								 Z5824))
				   V5821))))))

(defun shen/shen.pui-h (V5829 V5830 V5831)
  (ignore V5829 V5830 V5831)
  (shen/cond
   ((shen/and (shen/cons? V5831)
	      (shen/and (shen/= 'fn (shen/hd V5831))
			(shen/and (shen/cons? (nthcdr 1 V5831))
				  (shen/internal/predicate->shen
				   (null (nthcdr 2 V5831))))))
    (shen/if
     (shen/shen.internal? (shen/hd (nthcdr 1 V5831)) V5829 V5830)
     (list 'fn
	   (shen/shen.intern-in-package V5829
					(shen/hd (nthcdr 1 V5831))))
     V5831))
   ((shen/cons? V5831)
    (shen/if (shen/shen.internal? (shen/hd V5831) V5829 V5830)
	     (append
	      (list
	       (shen/shen.intern-in-package V5829 (shen/hd V5831)))
	      (shen/map
	       (shen/lambda Z5832 (shen/shen.pui-h V5829 V5830 Z5832))
	       (nthcdr 1 V5831)))
	     (shen/if (shen/cons? (shen/hd V5831))
		      (shen/map
		       (shen/lambda Z5833
				    (shen/shen.pui-h V5829 V5830 Z5833))
		       V5831)
		      (append (list (shen/hd V5831))
			      (shen/map
			       (shen/lambda Z5834
					    (shen/shen.pui-h V5829
							     V5830
							     Z5834))
			       (nthcdr 1 V5831))))))
   (shen/true V5831)))

(defun shen/shen.update-history nil
  (shen/set 'shen.*history*
	    (append (list (shen/shen.trim-it (shen/it)))
		    (shen/value 'shen.*history*))))

(defun shen/shen.trim-it (V5835)
  (ignore V5835)
  (cl-flet
      ((tail-trampoline (V5835) (ignore V5835)
	 (shen/cond
	  ((shen/and (shen/shen.+string? V5835)
		     (shen/shen.whitespace?
		      (shen/string->n (shen/hdstr V5835))))
	   (vector (list (shen/tlstr V5835))))
	  (shen/true V5835))))
    (let ((result (funcall #'tail-trampoline V5835)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.evaluate-lineread (V5854 V5855 V5856)
  (ignore V5854 V5855 V5856) (cl-flet ((tail-trampoline
					 (V5854 V5855 V5856)
					 (ignore V5854 V5855 V5856)
					 (shen/cond
					  ((shen/and
					    (shen/cons? V5854)
					    (shen/and
					     (shen/internal/predicate->shen
					      (null (nthcdr 1 V5854)))
					     (shen/and
					      (shen/cons? V5855)
					      (shen/and
					       (shen/shen.+string?
						(shen/hd V5855))
					       (shen/and
						(shen/= "!"
							(shen/hdstr
							 (shen/hd
							  V5855)))
						(shen/and
						 (shen/shen.+string?
						  (shen/tlstr
						   (shen/hd V5855)))
						 (shen/and
						  (shen/= "!"
							  (shen/hdstr
							   (shen/tlstr
							    (shen/hd
							     V5855))))
						  (shen/cons?
						   (nthcdr 1 V5855)))))))))
					   (shen/let W5857
						     (shen/read-from-string
						      (shen/hd
						       (nthcdr 1 V5855)))
						     (shen/let W5858
							       (shen/set
								'shen.*history*
								(append
								 (list
								  (shen/hd
								   (nthcdr
								    1
								    V5855)))
								 (nthcdr
								  1
								  V5855)))
							       (shen/let
								W5859
								(shen/pr
								 (shen/shen.app
								  (shen/hd
								   (nthcdr
								    1
								    V5855))
								  "
"
								  'shen.a)
								 (shen/stoutput))
								(vector
								 (list
								  W5857
								  W5858
								  V5856))))))
					  ((shen/and
					    (shen/cons? V5854)
					    (shen/and
					     (shen/internal/predicate->shen
					      (null (nthcdr 1 V5854)))
					     (shen/and
					      (shen/cons? V5855)
					      (shen/and
					       (shen/shen.+string?
						(shen/hd V5855))
					       (shen/= "!"
						       (shen/hdstr
							(shen/hd V5855)))))))
					   (shen/let W5860
						     (shen/if
						      (shen/=
						       (shen/tlstr
							(shen/hd V5855))
						       "")
						      nil
						      (shen/hd
						       (shen/read-from-string
							(shen/tlstr
							 (shen/hd
							  V5855)))))
						     (shen/let W5861
							       (shen/shen.use-history
								W5860
								(shen/tlstr
								 (shen/hd
								  V5855))
								(nthcdr
								 1
								 V5855))
							       (shen/let
								W5862
								(shen/pr
								 (shen/shen.app
								  W5861
								  "
"
								  'shen.a)
								 (shen/stoutput))
								(shen/let
								 W5863
								 (shen/read-from-string
								  W5861)
								 (shen/let
								  W5864
								  (shen/set
								   'shen.*history*
								   (append
								    (list
								     W5861)
								    (nthcdr
								     1
								     V5855)))
								  (vector
								   (list
								    W5863
								    W5864
								    V5856))))))))
					  ((shen/and
					    (shen/cons? V5854)
					    (shen/and
					     (shen/internal/predicate->shen
					      (null (nthcdr 1 V5854)))
					     (shen/and
					      (shen/cons? V5855)
					      (shen/and
					       (shen/shen.+string?
						(shen/hd V5855))
					       (shen/= "%"
						       (shen/hdstr
							(shen/hd V5855)))))))
					   (shen/let W5865
						     (shen/if
						      (shen/=
						       (shen/tlstr
							(shen/hd V5855))
						       "")
						      nil
						      (shen/hd
						       (shen/read-from-string
							(shen/tlstr
							 (shen/hd
							  V5855)))))
						     (shen/let W5866
							       (shen/shen.peek-history
								W5865
								(shen/tlstr
								 (shen/hd
								  V5855))
								(nthcdr
								 1
								 V5855))
							       (shen/let
								W5867
								(shen/set
								 'shen.*history*
								 (nthcdr
								  1
								  V5855))
								(shen/abort)))))
					  ((shen/= 'true V5856)
					   (shen/shen.check-eval-and-print
					    V5854))
					  ((shen/= 'false V5856)
					   (shen/shen.eval-and-print
					    V5854))
					  (shen/true
					   (shen/simple-error
					    "implementation error in shen.evaluate-lineread")))))
			       (let
				   ((result
				     (funcall #'tail-trampoline V5854
					      V5855 V5856)))
				 (while (vectorp result)
				   (setq result
					 (apply #'tail-trampoline
						(aref result 0))))
				 result)))

(defun shen/shen.use-history (V5868 V5869 V5870)
  (ignore V5868 V5869 V5870) (shen/if (shen/integer? V5868)
				      (shen/nth (1+ V5868)
						(shen/reverse V5870))
				      (shen/if (shen/symbol? V5868)
					       (shen/shen.string-match
						V5869 V5870)
					       (shen/simple-error "! expects a number or a symbol
"))))

(defun shen/shen.peek-history (V5871 V5872 V5873)
  (ignore V5871 V5872 V5873) (shen/if (shen/integer? V5871) (shen/pr
							     (shen/cn "
"
								      (shen/shen.app
								       (shen/nth
									(1+
									 V5871)
									(shen/reverse
									 V5873))
								       ""
								       'shen.a))
							     (shen/stoutput))
				      (shen/if
				       (shen/or (shen/= V5872 "")
						(shen/symbol? V5871))
				       (shen/shen.recursive-string-match
					0 V5872 (shen/reverse V5873))
				       (shen/simple-error "% expects a number or a symbol
"))))

(defun shen/shen.string-match (V5883 V5884)
  (ignore V5883 V5884) (cl-flet ((tail-trampoline (V5883 V5884)
				   (ignore V5883 V5884) (shen/cond
							 ((shen/internal/predicate->shen
							   (null V5884))
							  (shen/simple-error
							   "
input not found"))
							 ((shen/and
							   (shen/cons?
							    V5884)
							   (shen/shen.string-prefix?
							    V5883
							    (shen/hd
							     V5884)))
							  (shen/hd
							   V5884))
							 ((shen/cons?
							   V5884)
							  (vector
							   (list V5883
								 (nthcdr
								  1
								  V5884))))
							 (shen/true
							  (shen/simple-error
							   "implementation error in shen.string-match")))))
			 (let
			     ((result
			       (funcall #'tail-trampoline V5883 V5884)))
			   (while (vectorp result)
			     (setq result
				   (apply #'tail-trampoline
					  (aref result 0))))
			   result)))

(defun shen/shen.string-prefix? (V5892 V5893)
  (ignore V5892 V5893)
  (cl-flet
      ((tail-trampoline (V5892 V5893) (ignore V5892 V5893)
	 (shen/cond ((shen/= "" V5892) 'true)
		    ((shen/and (shen/shen.+string? V5892)
			       (shen/shen.whitespace?
				(shen/string->n (shen/hdstr V5892))))
		     (vector (list (shen/tlstr V5892) V5893)))
		    ((shen/and (shen/shen.+string? V5893)
			       (shen/shen.whitespace?
				(shen/string->n (shen/hdstr V5893))))
		     (vector (list V5892 (shen/tlstr V5893))))
		    ((shen/and (shen/shen.+string? V5893)
			       (shen/= "(" (shen/hdstr V5893)))
		     (vector (list V5892 (shen/tlstr V5893))))
		    ((shen/and (shen/shen.+string? V5892)
			       (shen/and (shen/shen.+string? V5893)
					 (shen/= (shen/hdstr V5892)
						 (shen/hdstr V5893))))
		     (vector
		      (list (shen/tlstr V5892) (shen/tlstr V5893))))
		    (shen/true 'false))))
    (let ((result (funcall #'tail-trampoline V5892 V5893)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.recursive-string-match (V5904 V5905 V5906)
  (ignore V5904 V5905 V5906) (cl-flet ((tail-trampoline
					 (V5904 V5905 V5906)
					 (ignore V5904 V5905 V5906)
					 (shen/cond
					  ((shen/internal/predicate->shen
					    (null V5906))
					   'shen.skip)
					  ((shen/cons? V5906) (shen/do
							       (shen/if
								(shen/shen.string-prefix?
								 V5905
								 (shen/hd
								  V5906))
								(shen/pr
								 (shen/shen.app
								  V5904
								  (shen/cn
								   ". "
								   (shen/shen.app
								    (shen/hd
								     V5906)
								    "
"
								    'shen.a))
								  'shen.a)
								 (shen/stoutput))
								'shen.skip)
							       (vector
								(list
								 (1+
								  V5904)
								 V5905
								 (nthcdr
								  1
								  V5906)))))
					  (shen/true
					   (shen/simple-error
					    "implementation error in shen.recursive-string-match")))))
			       (let
				   ((result
				     (funcall #'tail-trampoline V5904
					      V5905 V5906)))
				 (while (vectorp result)
				   (setq result
					 (apply #'tail-trampoline
						(aref result 0))))
				 result)))

(defun shen/shen.shen->kl (V540)
  (ignore V540)
  (shen/let W541 (shen/shen.shen->kl-h V540)
	    (shen/shen.record-and-evaluate W541)))

(defun shen/shen.record-and-evaluate (V542)
  (ignore V542) (shen/cond
		 ((shen/and (shen/cons? V542)
			    (shen/and (shen/= 'defun (shen/hd V542))
				      (shen/and
				       (shen/cons? (nthcdr 1 V542))
				       (shen/and
					(shen/cons? (nthcdr 2 V542))
					(shen/and
					 (shen/cons? (nthcdr 3 V542))
					 (shen/internal/predicate->shen
					  (null (nthcdr 4 V542))))))))
		  (shen/let W543 (shen/if
				  (shen/shen.sysfunc?
				   (shen/hd (nthcdr 1 V542)))
				  (shen/simple-error (shen/shen.app
						      (shen/hd
						       (nthcdr 1 V542))
						      " is not a legitimate function name
"
						      'shen.a))
				  'shen.skip)
			    (shen/let W544
				      (shen/shen.store-arity
				       (shen/hd (nthcdr 1 V542))
				       (shen/length
					(shen/hd (nthcdr 2 V542))))
				      (shen/let W545
						(shen/shen.record-kl
						 (shen/hd
						  (nthcdr 1 V542))
						 V542)
						(shen/let W546
							  (shen/eval-kl
							   V542)
							  (shen/shen.fn-print
							   (shen/hd
							    (nthcdr 1
								    V542))))))))
		 (shen/true V542)))

(defun shen/shen.shen->kl-h (V547)
  (ignore V547)
  (shen/cond
   ((shen/and (shen/cons? V547)
	      (shen/and (shen/= 'define (shen/hd V547))
			(shen/cons? (nthcdr 1 V547))))
    (shen/shen.shendef->kldef (shen/hd (nthcdr 1 V547))
			      (nthcdr 2 V547)))
   ((shen/and (shen/cons? V547)
	      (shen/and (shen/= 'defun (shen/hd V547))
			(shen/and (shen/cons? (nthcdr 1 V547))
				  (shen/and
				   (shen/cons? (nthcdr 2 V547))
				   (shen/and
				    (shen/cons? (nthcdr 3 V547))
				    (shen/internal/predicate->shen
				     (null (nthcdr 4 V547))))))))
    V547)
   ((shen/and (shen/cons? V547)
	      (shen/and (shen/= 'type (shen/hd V547))
			(shen/and (shen/cons? (nthcdr 1 V547))
				  (shen/and
				   (shen/cons? (nthcdr 2 V547))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V547)))))))
    (list 'type (shen/hd (nthcdr 1 V547))
	  (shen/shen.rcons_form (shen/hd (nthcdr 2 V547)))))
   ((shen/and (shen/cons? V547)
	      (shen/and (shen/= 'input+ (shen/hd V547))
			(shen/and (shen/cons? (nthcdr 1 V547))
				  (shen/and
				   (shen/cons? (nthcdr 2 V547))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V547)))))))
    (append
     (list 'input+ (shen/shen.rcons_form (shen/hd (nthcdr 1 V547))))
     (nthcdr 2 V547)))
   ((shen/cons? V547)
    (shen/map (shen/lambda Z548 (shen/shen.shen->kl-h Z548)) V547))
   (shen/true V547)))

(defun shen/shen.shendef->kldef (V549 V550)
  (ignore V549 V550)
  (shen/compile (shen/lambda Z551 (shen/shen.<define> Z551))
		(append (list V549) V550)))

(defun shen/shen.<define> (V552)
  (ignore V552)
  (shen/let W553
	    (shen/let W554 (shen/shen.<name> V552)
		      (shen/if (shen/shen.parse-failure? W554)
			       (shen/shen.parse-failure)
			       (shen/let W555 (shen/shen.<-out W554)
					 (shen/let W556
						   (shen/shen.in->
						    W554)
						   (shen/if
						    (shen/shen.hds=?
						     W556 '{)
						    (shen/let W557
							      (shen/tail
							       W556)
							      (shen/let
							       W558
							       (shen/shen.<signature>
								W557)
							       (shen/if
								(shen/shen.parse-failure?
								 W558)
								(shen/shen.parse-failure)
								(shen/let
								 W559
								 (shen/shen.in->
								  W558)
								 (shen/if
								  (shen/shen.hds=?
								   W559
								   '})
								  (shen/let
								   W560
								   (shen/tail
								    W559)
								   (shen/let
								    W561
								    (shen/shen.<rules>
								     W560)
								    (shen/if
								     (shen/shen.parse-failure?
								      W561)
								     (shen/shen.parse-failure)
								     (shen/let
								      W562
								      (shen/shen.<-out
								       W561)
								      (shen/let
								       W563
								       (shen/shen.in->
									W561)
								       (shen/shen.comb
									W563
									(shen/shen.shendef->kldef-h
									 W555
									 W562)))))))
								  (shen/shen.parse-failure))))))
						    (shen/shen.parse-failure))))))
	    (shen/if (shen/shen.parse-failure? W553)
		     (shen/let W564
			       (shen/let W565 (shen/shen.<name> V552)
					 (shen/if
					  (shen/shen.parse-failure?
					   W565)
					  (shen/shen.parse-failure)
					  (shen/let W566
						    (shen/shen.<-out
						     W565)
						    (shen/let W567
							      (shen/shen.in->
							       W565)
							      (shen/let
							       W568
							       (shen/shen.<rules>
								W567)
							       (shen/if
								(shen/shen.parse-failure?
								 W568)
								(shen/shen.parse-failure)
								(shen/let
								 W569
								 (shen/shen.<-out
								  W568)
								 (shen/let
								  W570
								  (shen/shen.in->
								   W568)
								  (shen/shen.comb
								   W570
								   (shen/shen.shendef->kldef-h
								    W566
								    W569))))))))))
			       (shen/if
				(shen/shen.parse-failure? W564)
				(shen/shen.parse-failure) W564))
		     W553)))

(defun shen/shen.shendef->kldef-h (V571 V572)
  (ignore V571 V572)
  (shen/let W573 (shen/map (shen/lambda Z574 (shen/fst Z574)) V572)
	    (shen/let W575 (shen/shen.arity-chk V571 W573)
		      (shen/let W576
				(shen/map
				 (shen/lambda Z577
					      (shen/shen.free-var-chk
					       V571 Z577))
				 V572)
				(shen/let W578
					  (shen/shen.unprotect V572)
					  (shen/let W579
						    (shen/shen.factorise-code
						     (shen/shen.compile-to-kl
						      V571 W578 W575))
						    W579))))))

(defun shen/shen.unprotect (V580)
  (ignore V580)
  (cl-flet
      ((tail-trampoline (V580) (ignore V580)
	 (shen/cond
	  ((shen/tuple? V580)
	   (shen/@p (shen/shen.unprotect (shen/fst V580))
		    (shen/shen.unprotect (shen/snd V580))))
	  ((shen/and (shen/cons? V580)
		     (shen/and (shen/= 'protect (shen/hd V580))
			       (shen/and (shen/cons? (nthcdr 1 V580))
					 (shen/internal/predicate->shen
					  (null (nthcdr 2 V580))))))
	   (vector (list (shen/hd (nthcdr 1 V580)))))
	  ((shen/cons? V580)
	   (shen/map (shen/lambda Z581 (shen/shen.unprotect Z581))
		     V580))
	  (shen/true V580))))
    (let ((result (funcall #'tail-trampoline V580)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.<name> (V582)
  (ignore V582) (shen/let W583 (shen/if (shen/cons? V582) (shen/let
							   W584
							   (shen/head
							    V582)
							   (shen/let
							    W585
							    (shen/tail
							     V582)
							    (shen/shen.comb
							     W585
							     (shen/if
							      (shen/and
							       (shen/symbol?
								W584)
							       (shen/not
								(shen/variable?
								 W584)))
							      W584
							      (shen/simple-error
							       (shen/shen.app
								W584 " is not a legitimate function name.
"
								'shen.a))))))
					(shen/shen.parse-failure))
			  (shen/if (shen/shen.parse-failure? W583)
				   (shen/shen.parse-failure) W583)))

(defun shen/shen.<signature> (V586)
  (ignore V586)
  (shen/let W587
	    (shen/if (shen/cons? V586)
		     (shen/let W588 (shen/head V586)
			       (shen/let W589 (shen/tail V586)
					 (shen/let W590
						   (shen/shen.<signature>
						    W589)
						   (shen/if
						    (shen/shen.parse-failure?
						     W590)
						    (shen/shen.parse-failure)
						    (shen/let W591
							      (shen/shen.<-out
							       W590)
							      (shen/let
							       W592
							       (shen/shen.in->
								W590)
							       (shen/if
								(shen/not
								 (shen/element?
								  W588
								  (list
								   '{ '})))
								(shen/shen.comb
								 W592
								 (append
								  (list
								   W588)
								  W591))
								(shen/shen.parse-failure))))))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W587)
		     (shen/let W593
			       (shen/let W594 (shen/<e> V586)
					 (shen/if
					  (shen/shen.parse-failure?
					   W594)
					  (shen/shen.parse-failure)
					  (shen/let W595
						    (shen/shen.in->
						     W594)
						    (shen/shen.comb
						     W595 nil))))
			       (shen/if
				(shen/shen.parse-failure? W593)
				(shen/shen.parse-failure) W593))
		     W587)))

(defun shen/shen.<rules> (V596)
  (ignore V596) (shen/let W597
			  (shen/let W598 (shen/shen.<rule> V596)
				    (shen/if
				     (shen/shen.parse-failure? W598)
				     (shen/shen.parse-failure)
				     (shen/let W599
					       (shen/shen.<-out W598)
					       (shen/let W600
							 (shen/shen.in->
							  W598)
							 (shen/let
							  W601
							  (shen/shen.<rules>
							   W600)
							  (shen/if
							   (shen/shen.parse-failure?
							    W601)
							   (shen/shen.parse-failure)
							   (shen/let
							    W602
							    (shen/shen.<-out
							     W601)
							    (shen/let
							     W603
							     (shen/shen.in->
							      W601)
							     (shen/shen.comb
							      W603
							      (append
							       (list
								(shen/shen.linearise
								 W599))
							       W602))))))))))
			  (shen/if (shen/shen.parse-failure? W597)
				   (shen/let W604 (shen/let W605
							    (shen/<!>
							     V596)
							    (shen/if
							     (shen/shen.parse-failure?
							      W605)
							     (shen/shen.parse-failure)
							     (shen/let
							      W606
							      (shen/shen.<-out
							       W605)
							      (shen/let
							       W607
							       (shen/shen.in->
								W605)
							       (shen/shen.comb
								W607
								(shen/if
								 (shen/empty?
								  W606)
								 nil
								 (shen/simple-error
								  (shen/cn
								   "Shen syntax error here:
 "
								   (shen/shen.app
								    W606
								    "
 ..."
								    'shen.r)))))))))
					     (shen/if
					      (shen/shen.parse-failure?
					       W604)
					      (shen/shen.parse-failure)
					      W604))
				   W597)))

(defun shen/shen.linearise (V610)
  (ignore V610)
  (shen/cond
   ((shen/tuple? V610)
    (shen/shen.linearise-h (shen/fst V610) (shen/fst V610) nil
			   (shen/snd V610)))
   (shen/true
    (shen/simple-error "implementation error in shen.linearise"))))

(defun shen/shen.linearise-h (V623 V624 V625 V626)
  (ignore V623 V624 V625 V626)
  (cl-flet
      ((tail-trampoline (V623 V624 V625 V626)
	 (ignore V623 V624 V625 V626)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V623))
	   (shen/@p V624 V626))
	  ((shen/and (shen/cons? V623) (shen/cons? (shen/hd V623)))
	   (vector
	    (list (shen/append (shen/hd V623) (nthcdr 1 V623)) V624
		  V625 V626)))
	  ((shen/and (shen/cons? V623) (shen/variable? (shen/hd V623)))
	   (shen/if (shen/element? (shen/hd V623) V625)
		    (shen/let W627 (shen/gensym 'V)
			      (vector
			       (list (nthcdr 1 V623)
				     (shen/shen.rep-X (shen/hd V623)
						      W627 V624)
				     V625
				     (list 'where
					   (list '= W627
						 (shen/hd V623))
					   V626))))
		    (vector
		     (list (nthcdr 1 V623) V624
			   (append (list (shen/hd V623)) V625) V626))))
	  ((shen/cons? V623)
	   (vector (list (nthcdr 1 V623) V624 V625 V626)))
	  (shen/true
	   (shen/simple-error
	    "implementation error in shen.linearise-h")))))
    (let ((result (funcall #'tail-trampoline V623 V624 V625 V626)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.<rule> (V628)
  (ignore V628)
  (shen/let W629
	    (shen/let W630 (shen/shen.<patterns> V628)
		      (shen/if (shen/shen.parse-failure? W630)
			       (shen/shen.parse-failure)
			       (shen/let W631 (shen/shen.<-out W630)
					 (shen/let W632
						   (shen/shen.in->
						    W630)
						   (shen/if
						    (shen/shen.hds=?
						     W632 '->)
						    (shen/let W633
							      (shen/tail
							       W632)
							      (shen/if
							       (shen/cons?
								W633)
							       (shen/let
								W634
								(shen/head
								 W633)
								(shen/let
								 W635
								 (shen/tail
								  W633)
								 (shen/if
								  (shen/shen.hds=?
								   W635
								   'where)
								  (shen/let
								   W636
								   (shen/tail
								    W635)
								   (shen/if
								    (shen/cons?
								     W636)
								    (shen/let
								     W637
								     (shen/head
								      W636)
								     (shen/let
								      W638
								      (shen/tail
								       W636)
								      (shen/shen.comb
								       W638
								       (shen/@p
									W631
									(list
									 'where
									 W637
									 W634)))))
								    (shen/shen.parse-failure)))
								  (shen/shen.parse-failure))))
							       (shen/shen.parse-failure)))
						    (shen/shen.parse-failure))))))
	    (shen/if (shen/shen.parse-failure? W629)
		     (shen/let W639
			       (shen/let W640
					 (shen/shen.<patterns> V628)
					 (shen/if
					  (shen/shen.parse-failure?
					   W640)
					  (shen/shen.parse-failure)
					  (shen/let W641
						    (shen/shen.<-out
						     W640)
						    (shen/let W642
							      (shen/shen.in->
							       W640)
							      (shen/if
							       (shen/shen.hds=?
								W642
								'->)
							       (shen/let
								W643
								(shen/tail
								 W642)
								(shen/if
								 (shen/cons?
								  W643)
								 (shen/let
								  W644
								  (shen/head
								   W643)
								  (shen/let
								   W645
								   (shen/tail
								    W643)
								   (shen/shen.comb
								    W645
								    (shen/@p
								     W641
								     W644))))
								 (shen/shen.parse-failure)))
							       (shen/shen.parse-failure))))))
			       (shen/if
				(shen/shen.parse-failure? W639)
				(shen/let W646
					  (shen/let W647
						    (shen/shen.<patterns>
						     V628)
						    (shen/if
						     (shen/shen.parse-failure?
						      W647)
						     (shen/shen.parse-failure)
						     (shen/let W648
							       (shen/shen.<-out
								W647)
							       (shen/let
								W649
								(shen/shen.in->
								 W647)
								(shen/if
								 (shen/shen.hds=?
								  W649
								  '<-)
								 (shen/let
								  W650
								  (shen/tail
								   W649)
								  (shen/if
								   (shen/cons?
								    W650)
								   (shen/let
								    W651
								    (shen/head
								     W650)
								    (shen/let
								     W652
								     (shen/tail
								      W650)
								     (shen/if
								      (shen/shen.hds=?
								       W652
								       'where)
								      (shen/let
								       W653
								       (shen/tail
									W652)
								       (shen/if
									(shen/cons?
									 W653)
									(shen/let
									 W654
									 (shen/head
									  W653)
									 (shen/let
									  W655
									  (shen/tail
									   W653)
									  (shen/shen.comb
									   W655
									   (shen/@p
									    W648
									    (list
									     'where
									     W654
									     (list
									      'shen.choicepoint!
									      W651))))))
									(shen/shen.parse-failure)))
								      (shen/shen.parse-failure))))
								   (shen/shen.parse-failure)))
								 (shen/shen.parse-failure))))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W646)
					   (shen/let W656
						     (shen/let W657
							       (shen/shen.<patterns>
								V628)
							       (shen/if
								(shen/shen.parse-failure?
								 W657)
								(shen/shen.parse-failure)
								(shen/let
								 W658
								 (shen/shen.<-out
								  W657)
								 (shen/let
								  W659
								  (shen/shen.in->
								   W657)
								  (shen/if
								   (shen/shen.hds=?
								    W659
								    '<-)
								   (shen/let
								    W660
								    (shen/tail
								     W659)
								    (shen/if
								     (shen/cons?
								      W660)
								     (shen/let
								      W661
								      (shen/head
								       W660)
								      (shen/let
								       W662
								       (shen/tail
									W660)
								       (shen/shen.comb
									W662
									(shen/@p
									 W658
									 (list
									  'shen.choicepoint!
									  W661)))))
								     (shen/shen.parse-failure)))
								   (shen/shen.parse-failure))))))
						     (shen/if
						      (shen/shen.parse-failure?
						       W656)
						      (shen/shen.parse-failure)
						      W656))
					   W646))
				W639))
		     W629)))

(defun shen/shen.<patterns> (V663)
  (ignore V663)
  (shen/let W664
	    (shen/let W665 (shen/shen.<pattern> V663)
		      (shen/if (shen/shen.parse-failure? W665)
			       (shen/shen.parse-failure)
			       (shen/let W666 (shen/shen.<-out W665)
					 (shen/let W667
						   (shen/shen.in->
						    W665)
						   (shen/let W668
							     (shen/shen.<patterns>
							      W667)
							     (shen/if
							      (shen/shen.parse-failure?
							       W668)
							      (shen/shen.parse-failure)
							      (shen/let
							       W669
							       (shen/shen.<-out
								W668)
							       (shen/let
								W670
								(shen/shen.in->
								 W668)
								(shen/shen.comb
								 W670
								 (append
								  (list
								   W666)
								  W669))))))))))
	    (shen/if (shen/shen.parse-failure? W664)
		     (shen/let W671
			       (shen/let W672 (shen/<e> V663)
					 (shen/if
					  (shen/shen.parse-failure?
					   W672)
					  (shen/shen.parse-failure)
					  (shen/let W673
						    (shen/shen.in->
						     W672)
						    (shen/shen.comb
						     W673 nil))))
			       (shen/if
				(shen/shen.parse-failure? W671)
				(shen/shen.parse-failure) W671))
		     W664)))

(defun shen/shen.<pattern> (V674)
  (ignore V674)
  (shen/let W675
	    (shen/if (shen/shen.ccons? V674)
		     (shen/let W676 (shen/head V674)
			       (shen/let W677 (shen/tail V674)
					 (shen/if
					  (shen/shen.hds=? W676
							   'vector)
					  (shen/let W678
						    (shen/tail W676)
						    (shen/if
						     (shen/shen.hds=?
						      W678 0)
						     (shen/let W679
							       (shen/tail
								W678)
							       (shen/let
								W680
								(shen/<end>
								 W679)
								(shen/if
								 (shen/shen.parse-failure?
								  W680)
								 (shen/shen.parse-failure)
								 (shen/let
								  W681
								  (shen/shen.in->
								   W680)
								  (shen/shen.comb
								   W677
								   (list
								    'vector
								    0))))))
						     (shen/shen.parse-failure)))
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W675)
		     (shen/let W682
			       (shen/if (shen/cons? V674)
					(shen/let W683
						  (shen/head V674)
						  (shen/let W684
							    (shen/tail
							     V674)
							    (shen/if
							     (shen/cons?
							      W683)
							     (shen/shen.comb
							      W684
							      (shen/shen.compound-pattern
							       W683))
							     (shen/shen.parse-failure))))
					(shen/shen.parse-failure))
			       (shen/if
				(shen/shen.parse-failure? W682)
				(shen/let W685
					  (shen/let W686
						    (shen/shen.<simple-pattern>
						     V674)
						    (shen/if
						     (shen/shen.parse-failure?
						      W686)
						     (shen/shen.parse-failure)
						     (shen/let W687
							       (shen/shen.<-out
								W686)
							       (shen/let
								W688
								(shen/shen.in->
								 W686)
								(shen/shen.comb
								 W688
								 W687)))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W685)
					   (shen/shen.parse-failure)
					   W685))
				W682))
		     W675)))

(defun shen/shen.<constructor> (V689)
  (ignore V689)
  (shen/let W690
	    (shen/if (shen/cons? V689)
		     (shen/let W691 (shen/head V689)
			       (shen/let W692 (shen/tail V689)
					 (shen/if
					  (shen/shen.constructor? W691)
					  (shen/shen.comb W692 W691)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W690)
		     (shen/shen.parse-failure) W690)))

(defun shen/shen.constructor? (V693)
  (ignore V693) (shen/element? V693 (list 'cons '@p '@s '@v)))

(defun shen/shen.constructor-error (V694)
  (ignore V694) (shen/simple-error (shen/shen.app V694 " is not a legitimate constructor
"
						  'shen.r)))

(defun shen/shen.custom-pattern-compiler (V695 V696)
  (ignore V695 V696)
  (shen/let W697 (shen/value 'shen.*custom-pattern-compiler*)
	    (shen/if (shen/= W697 'false) (shen/thaw V696)
		     (shen/internal/apply-function-expression
		      (shen/internal/apply-higher-order-function W697
								 (list
								  V695))
		      (list V696)))))

(defun shen/shen.custom-pattern-reducer (V698)
  (ignore V698)
  (shen/let W699 (shen/value 'shen.*custom-pattern-reducer*)
	    (shen/if (shen/= W699 'false) (shen/fail)
		     (shen/internal/apply-higher-order-function W699
								(list
								 V698)))))

(defun shen/shen.compound-pattern (V700)
  (ignore V700)
  (shen/shen.custom-pattern-compiler V700
				     (shen/freeze
				      (shen/shen.compound-pattern-h
				       V700))))

(defun shen/shen.compound-pattern-h (V701)
  (ignore V701)
  (shen/cond
   ((shen/and (shen/cons? V701)
	      (shen/and (shen/cons? (nthcdr 1 V701))
			(shen/and (shen/cons? (nthcdr 2 V701))
				  (shen/and
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V701)))
				   (shen/shen.constructor?
				    (shen/hd V701))))))
    (list (shen/hd V701)
	  (shen/shen.compile-pattern-fragment
	   (shen/hd (nthcdr 1 V701)))
	  (shen/shen.compile-pattern-fragment
	   (shen/hd (nthcdr 2 V701)))))
   (shen/true (shen/shen.constructor-error V701))))

(defun shen/shen.compile-pattern-fragment (V702)
  (ignore V702)
  (shen/cond
   ((shen/and (shen/cons? V702)
	      (shen/and (shen/= 'vector (shen/hd V702))
			(shen/and (shen/cons? (nthcdr 1 V702))
				  (shen/and
				   (shen/= 0 (shen/hd (nthcdr 1 V702)))
				   (shen/internal/predicate->shen
				    (null (nthcdr 2 V702)))))))
    V702)
   ((shen/cons? V702) (shen/shen.compound-pattern V702))
   ((shen/= V702 '_) (shen/gensym 'Y))
   ((shen/not (shen/element? V702 (list '-> '<-))) V702)
   (shen/true (shen/shen.constructor-error V702))))

(defun shen/shen.custom-pattern? (V707)
  (ignore V707)
  (shen/cond
   ((shen/and (shen/cons? V707)
	      (shen/and (shen/= '@p (shen/hd V707))
			(shen/and (shen/cons? (nthcdr 1 V707))
				  (shen/and
				   (shen/= 'shen.custom-pattern
					   (shen/hd (nthcdr 1 V707)))
				   (shen/and
				    (shen/cons? (nthcdr 2 V707))
				    (shen/internal/predicate->shen
				     (null (nthcdr 3 V707))))))))
    'true)
   (shen/true 'false)))

(defun shen/shen.custom-pattern-body (V710)
  (ignore V710)
  (shen/cond
   ((shen/and (shen/cons? V710)
	      (shen/and (shen/= '@p (shen/hd V710))
			(shen/and (shen/cons? (nthcdr 1 V710))
				  (shen/and
				   (shen/= 'shen.custom-pattern
					   (shen/hd (nthcdr 1 V710)))
				   (shen/and
				    (shen/cons? (nthcdr 2 V710))
				    (shen/internal/predicate->shen
				     (null (nthcdr 3 V710))))))))
    (shen/hd (nthcdr 2 V710)))
   (shen/true
    (shen/simple-error
     "implementation error in shen.custom-pattern-body"))))

(defun shen/shen.<simple-pattern> (V711)
  (ignore V711)
  (shen/let W712
	    (shen/if (shen/cons? V711)
		     (shen/let W713 (shen/head V711)
			       (shen/let W714 (shen/tail V711)
					 (shen/if (shen/= W713 '_)
						  (shen/shen.comb W714
								  (shen/gensym
								   'Y))
						  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W712)
		     (shen/let W715
			       (shen/if (shen/cons? V711)
					(shen/let W716
						  (shen/head V711)
						  (shen/let W717
							    (shen/tail
							     V711)
							    (shen/if
							     (shen/not
							      (shen/element?
							       W716
							       (list
								'->
								'<-)))
							     (shen/shen.comb
							      W717
							      W716)
							     (shen/shen.parse-failure))))
					(shen/shen.parse-failure))
			       (shen/if
				(shen/shen.parse-failure? W715)
				(shen/shen.parse-failure) W715))
		     W712)))

(defun shen/shen.<pattern1> (V718)
  (ignore V718)
  (shen/let W719
	    (shen/let W720 (shen/shen.<pattern> V718)
		      (shen/if (shen/shen.parse-failure? W720)
			       (shen/shen.parse-failure)
			       (shen/let W721 (shen/shen.<-out W720)
					 (shen/let W722
						   (shen/shen.in->
						    W720)
						   (shen/shen.comb
						    W722 W721)))))
	    (shen/if (shen/shen.parse-failure? W719)
		     (shen/shen.parse-failure) W719)))

(defun shen/shen.<pattern2> (V723)
  (ignore V723)
  (shen/let W724
	    (shen/let W725 (shen/shen.<pattern> V723)
		      (shen/if (shen/shen.parse-failure? W725)
			       (shen/shen.parse-failure)
			       (shen/let W726 (shen/shen.<-out W725)
					 (shen/let W727
						   (shen/shen.in->
						    W725)
						   (shen/shen.comb
						    W727 W726)))))
	    (shen/if (shen/shen.parse-failure? W724)
		     (shen/shen.parse-failure) W724)))

(defun shen/shen.fn-print (V728)
  (ignore V728)
  (shen/let W729 (shen/absvector 2)
	    (shen/let W730 (shen/address-> W729 0 'shen.printF)
		      (shen/let W731
				(shen/address-> W730 1
						(concat
						 (concat "(" "f" "n"
							 " "
							 (shen/str
							  V728))
						 ")"))
				W731))))

(defun shen/shen.printF (V732) (ignore V732) (shen/<-address V732 1))

(defun shen/shen.arity-chk (V737 V738)
  (ignore V737 V738) (cl-flet ((tail-trampoline (V737 V738)
				 (ignore V737 V738) (shen/cond
						     ((shen/and
						       (shen/cons?
							V738)
						       (shen/internal/predicate->shen
							(null
							 (nthcdr 1
								 V738))))
						      (shen/length
						       (shen/hd V738)))
						     ((shen/and
						       (shen/cons?
							V738)
						       (shen/and
							(shen/cons?
							 (nthcdr 1
								 V738))
							(shen/=
							 (shen/length
							  (shen/hd
							   V738))
							 (shen/length
							  (shen/hd
							   (nthcdr 1
								   V738))))))
						      (vector
						       (list V737
							     (nthcdr 1
								     V738))))
						     (shen/true
						      (shen/simple-error
						       (shen/cn
							"arity error in "
							(shen/shen.app
							 V737 "
"
							 'shen.a)))))))
		       (let
			   ((result
			     (funcall #'tail-trampoline V737 V738)))
			 (while (vectorp result)
			   (setq result
				 (apply #'tail-trampoline
					(aref result 0))))
			 result)))

(defun shen/shen.free-var-chk (V739 V740)
  (ignore V739 V740)
  (shen/cond
   ((shen/tuple? V740)
    (shen/shen.free-variable-error-message V739
					   (shen/shen.find-free-vars
					    (shen/shen.extract-vars
					     (shen/fst V740))
					    (shen/snd V740))))
   (shen/true (shen/shen.f-error 'shen.free-var-chk))))

(defun shen/shen.free-variable-error-message (V741 V742)
  (ignore V741 V742)
  (shen/if (shen/empty? V742) 'shen.skip
	   (shen/do
	    (shen/pr
	     (shen/cn "free variables in "
		      (shen/shen.app V741 ":" 'shen.a))
	     (shen/stoutput))
	    (shen/do
	     (shen/shen.for-each
	      (shen/lambda Z743
			   (shen/pr
			    (shen/cn " "
				     (shen/shen.app Z743 "" 'shen.a))
			    (shen/stoutput)))
	      V742)
	     (shen/do (shen/nl 1) (shen/abort))))))

(defun shen/shen.extract-vars (V746)
  (ignore V746)
  (shen/cond ((shen/variable? V746) (list V746))
	     ((shen/cons? V746)
	      (shen/union (shen/shen.extract-vars (shen/hd V746))
			  (shen/shen.extract-vars (nthcdr 1 V746))))
	     (shen/true nil)))

(defun shen/shen.find-free-vars (V751 V752)
  (ignore V751 V752)
  (cl-flet
      ((tail-trampoline (V751 V752) (ignore V751 V752)
	 (shen/cond
	  ((shen/and (shen/cons? V752)
		     (shen/and (shen/= 'protect (shen/hd V752))
			       (shen/and (shen/cons? (nthcdr 1 V752))
					 (shen/internal/predicate->shen
					  (null (nthcdr 2 V752))))))
	   nil)
	  ((shen/and (shen/cons? V752)
		     (shen/and (shen/= 'let (shen/hd V752))
			       (shen/and (shen/cons? (nthcdr 1 V752))
					 (shen/and
					  (shen/cons? (nthcdr 2 V752))
					  (shen/and
					   (shen/cons? (nthcdr 3 V752))
					   (shen/internal/predicate->shen
					    (null (nthcdr 4 V752))))))))
	   (shen/union
	    (shen/shen.find-free-vars V751 (shen/hd (nthcdr 2 V752)))
	    (shen/shen.find-free-vars
	     (append (list (shen/hd (nthcdr 1 V752))) V751)
	     (shen/hd (nthcdr 3 V752)))))
	  ((shen/and (shen/cons? V752)
		     (shen/and (shen/= 'lambda (shen/hd V752))
			       (shen/and (shen/cons? (nthcdr 1 V752))
					 (shen/and
					  (shen/cons? (nthcdr 2 V752))
					  (shen/internal/predicate->shen
					   (null (nthcdr 3 V752)))))))
	   (vector
	    (list (append (list (shen/hd (nthcdr 1 V752))) V751)
		  (shen/hd (nthcdr 2 V752)))))
	  ((shen/cons? V752)
	   (shen/union (shen/shen.find-free-vars V751 (shen/hd V752))
		       (shen/shen.find-free-vars V751 (nthcdr 1 V752))))
	  ((shen/shen.free-variable? V752 V751) (list V752))
	  (shen/true nil))))
    (let ((result (funcall #'tail-trampoline V751 V752)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.free-variable? (V753 V754)
  (ignore V753 V754)
  (shen/and (shen/variable? V753) (shen/not (shen/element? V753 V754))))

(defun shen/shen.record-kl (V755 V756)
  (ignore V755 V756)
  (shen/do
   (shen/set 'shen.*userdefs*
	     (shen/adjoin V755 (shen/value 'shen.*userdefs*)))
   (shen/put V755 'shen.source V756 (shen/value '*property-vector*))))

(defun shen/shen.compile-to-kl (V757 V758 V759)
  (ignore V757 V758 V759)
  (shen/let W760 (shen/shen.parameters V759)
	    (shen/let W761
		      (shen/shen.scan-body V757
					   (shen/shen.kl-body V758
							      W760))
		      (shen/let W762
				(list 'defun V757 W760
				      (shen/shen.cond-form W761))
				W762))))

(defun shen/shen.parameters (V763)
  (ignore V763)
  (shen/cond ((shen/= 0 V763) nil)
	     (shen/true
	      (append (list (shen/gensym 'V))
		      (shen/shen.parameters (shen/- V763 1))))))

(defun shen/shen.cond-form (V766)
  (ignore V766)
  (shen/cond
   ((shen/and (shen/cons? V766)
	      (shen/and (shen/cons? (shen/hd V766))
			(shen/and
			 (shen/= 'true (shen/hd (shen/hd V766)))
			 (shen/and
			  (shen/cons? (nthcdr 1 (shen/hd V766)))
			  (shen/internal/predicate->shen
			   (null (nthcdr 2 (shen/hd V766))))))))
    (shen/hd (nthcdr 1 (shen/hd V766))))
   (shen/true (append (list 'cond) V766))))

(defun shen/shen.scan-body (V775 V776)
  (ignore V775 V776)
  (shen/cond
   ((shen/internal/predicate->shen (null V776))
    (list (list 'true (list 'shen.f-error V775))))
   ((shen/and (shen/cons? V776)
	      (shen/shen.choicepoint? (shen/hd V776)))
    (shen/shen.choicepoint V775 (shen/gensym 'Freeze)
			   (shen/gensym 'Result) (shen/hd V776)
			   (nthcdr 1 V776)))
   ((shen/and (shen/cons? V776)
	      (shen/and (shen/cons? (shen/hd V776))
			(shen/and
			 (shen/= 'true (shen/hd (shen/hd V776)))
			 (shen/and
			  (shen/cons? (nthcdr 1 (shen/hd V776)))
			  (shen/internal/predicate->shen
			   (null (nthcdr 2 (shen/hd V776))))))))
    (list (shen/hd V776)))
   ((shen/cons? V776)
    (append (list (shen/hd V776))
	    (shen/shen.scan-body V775 (nthcdr 1 V776))))
   (shen/true
    (shen/simple-error "implementation error in shen.scan-body"))))

(defun shen/shen.choicepoint? (V783)
  (ignore V783)
  (shen/cond
   ((shen/and (shen/cons? V783)
	      (shen/and (shen/cons? (nthcdr 1 V783))
			(shen/and
			 (shen/cons? (shen/hd (nthcdr 1 V783)))
			 (shen/and
			  (shen/= 'shen.choicepoint!
				  (shen/hd (shen/hd (nthcdr 1 V783))))
			  (shen/and
			   (shen/cons?
			    (nthcdr 1 (shen/hd (nthcdr 1 V783))))
			   (shen/and
			    (shen/internal/predicate->shen
			     (null
			      (nthcdr 2 (shen/hd (nthcdr 1 V783)))))
			    (shen/internal/predicate->shen
			     (null (nthcdr 2 V783)))))))))
    'true)
   (shen/true 'false)))

(defun shen/shen.choicepoint (V799 V800 V801 V802 V803)
  (ignore V799 V800 V801 V802 V803)
  (shen/cond
   ((shen/and (shen/cons? V802)
	      (shen/and (shen/cons? (nthcdr 1 V802))
			(shen/and
			 (shen/cons? (shen/hd (nthcdr 1 V802)))
			 (shen/and
			  (shen/cons?
			   (nthcdr 1 (shen/hd (nthcdr 1 V802))))
			  (shen/and
			   (shen/cons?
			    (shen/hd
			     (nthcdr 1 (shen/hd (nthcdr 1 V802)))))
			   (shen/and
			    (shen/= 'fail-if
				    (shen/hd
				     (shen/hd
				      (nthcdr 1
					      (shen/hd (nthcdr 1 V802))))))
			    (shen/and
			     (shen/cons?
			      (nthcdr 1
				      (shen/hd
				       (nthcdr 1
					       (shen/hd
						(nthcdr 1 V802))))))
			     (shen/and
			      (shen/cons?
			       (nthcdr 2
				       (shen/hd
					(nthcdr 1
						(shen/hd
						 (nthcdr 1 V802))))))
			      (shen/and
			       (shen/internal/predicate->shen
				(null
				 (nthcdr 3
					 (shen/hd
					  (nthcdr 1
						  (shen/hd
						   (nthcdr 1 V802)))))))
			       (shen/and
				(shen/internal/predicate->shen
				 (null
				  (nthcdr 2 (shen/hd (nthcdr 1 V802)))))
				(shen/and
				 (shen/internal/predicate->shen
				  (null (nthcdr 2 V802)))
				 (shen/= V799
					 (shen/hd
					  (nthcdr 1
						  (shen/hd
						   (nthcdr 1
							   (shen/hd
							    (nthcdr 1
								    V802))))))))))))))))))
    (list
     (list 'true
	   (list 'let V800
		 (list 'freeze
		       (append (list 'cond)
			       (shen/shen.scan-body
				(shen/hd
				 (nthcdr 1
					 (shen/hd
					  (nthcdr 1
						  (shen/hd
						   (nthcdr 1 V802))))))
				V803)))
		 (list 'if (shen/hd V802)
		       (list 'let V801
			     (shen/hd
			      (nthcdr 2
				      (shen/hd
				       (nthcdr 1
					       (shen/hd
						(nthcdr 1 V802))))))
			     (list 'if
				   (list
				    (shen/hd
				     (nthcdr 1
					     (shen/hd
					      (nthcdr 1
						      (shen/hd
						       (nthcdr 1 V802))))))
				    V801)
				   (list 'thaw V800) V801))
		       (list 'thaw V800))))))
   ((shen/and (shen/cons? V802)
	      (shen/and (shen/cons? (nthcdr 1 V802))
			(shen/and
			 (shen/cons? (shen/hd (nthcdr 1 V802)))
			 (shen/and
			  (shen/cons?
			   (nthcdr 1 (shen/hd (nthcdr 1 V802))))
			  (shen/and
			   (shen/internal/predicate->shen
			    (null (nthcdr 2 (shen/hd (nthcdr 1 V802)))))
			   (shen/internal/predicate->shen
			    (null (nthcdr 2 V802))))))))
    (list
     (list 'true
	   (list 'let V800
		 (list 'freeze
		       (append (list 'cond)
			       (shen/shen.scan-body V799 V803)))
		 (list 'if (shen/hd V802)
		       (list 'let V801
			     (shen/hd
			      (nthcdr 1 (shen/hd (nthcdr 1 V802))))
			     (list 'if (list '= V801 (list 'fail))
				   (list 'thaw V800) V801))
		       (list 'thaw V800))))))
   (shen/true
    (shen/simple-error "implementation error in shen.choicepoint"))))

(defun shen/shen.rep-X (V805 V806 V807)
  (ignore V805 V806 V807)
  (shen/cond ((shen/= V805 V807) V806)
	     ((shen/cons? V807)
	      (shen/let W808
			(shen/shen.rep-X V805 V806 (shen/hd V807))
			(shen/if (shen/= W808 (shen/hd V807))
				 (append (list (shen/hd V807))
					 (shen/shen.rep-X V805 V806
							  (nthcdr 1
								  V807)))
				 (append (list W808) (nthcdr 1 V807)))))
	     (shen/true V807)))

(defun shen/shen.alpha-convert (V809)
  (ignore V809)
  (shen/cond
   ((shen/and (shen/cons? V809)
	      (shen/and (shen/= 'lambda (shen/hd V809))
			(shen/and (shen/cons? (nthcdr 1 V809))
				  (shen/and
				   (shen/cons? (nthcdr 2 V809))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V809)))))))
    (shen/let W810 (shen/gensym 'Z)
	      (shen/let W811
			(list 'lambda W810
			      (shen/shen.beta
			       (shen/hd (nthcdr 1 V809)) W810
			       (shen/hd (nthcdr 2 V809))))
			(shen/map
			 (shen/lambda Z812
				      (shen/shen.alpha-convert Z812))
			 W811))))
   ((shen/and (shen/cons? V809)
	      (shen/and (shen/= 'let (shen/hd V809))
			(shen/and (shen/cons? (nthcdr 1 V809))
				  (shen/and
				   (shen/cons? (nthcdr 2 V809))
				   (shen/and
				    (shen/cons? (nthcdr 3 V809))
				    (shen/internal/predicate->shen
				     (null (nthcdr 4 V809))))))))
    (shen/let W813 (shen/gensym 'W)
	      (shen/let W814
			(list 'let W813 (shen/hd (nthcdr 2 V809))
			      (shen/shen.beta
			       (shen/hd (nthcdr 1 V809)) W813
			       (shen/hd (nthcdr 3 V809))))
			(shen/map
			 (shen/lambda Z815
				      (shen/shen.alpha-convert Z815))
			 W814))))
   ((shen/cons? V809)
    (shen/map (shen/lambda Z816 (shen/shen.alpha-convert Z816)) V809))
   (shen/true V809)))

(defun shen/shen.kl-body (V817 V818)
  (ignore V817 V818)
  (shen/map
   (shen/lambda Z819
		(shen/shen.triple-stack nil (shen/fst Z819) V818
					(shen/shen.alpha-convert
					 (shen/snd Z819))))
   V817))

(defun shen/shen.triple-stack (V828 V829 V830 V831)
  (ignore V828 V829 V830 V831)
  (cl-flet
      ((tail-trampoline (V828 V829 V830 V831)
	 (ignore V828 V829 V830 V831)
	 (shen/cond
	  ((shen/and (shen/internal/predicate->shen (null V829))
		     (shen/and
		      (shen/internal/predicate->shen (null V830))
		      (shen/and (shen/cons? V831)
				(shen/and
				 (shen/= 'where (shen/hd V831))
				 (shen/and
				  (shen/cons? (nthcdr 1 V831))
				  (shen/and
				   (shen/cons? (nthcdr 2 V831))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V831)))))))))
	   (vector
	    (list (append (list (shen/hd (nthcdr 1 V831))) V828) nil
		  nil (shen/hd (nthcdr 2 V831)))))
	  ((shen/and (shen/internal/predicate->shen (null V829))
		     (shen/internal/predicate->shen (null V830)))
	   (list (shen/shen.rectify-test (shen/reverse V828)) V831))
	  ((shen/and (shen/cons? V829)
		     (shen/and (shen/cons? V830)
			       (shen/variable? (shen/hd V829))))
	   (vector
	    (list V828 (nthcdr 1 V829) (nthcdr 1 V830)
		  (shen/shen.beta (shen/hd V829) (shen/hd V830) V831))))
	  ((shen/and (shen/cons? V829)
		     (shen/and (shen/cons? V830)
			       (shen/shen.custom-pattern?
				(shen/hd V829))))
	   (shen/shen.custom-pattern-triple-stack V828
						  (shen/shen.custom-pattern-body
						   (shen/hd V829))
						  (nthcdr 1 V829)
						  (shen/hd V830)
						  (nthcdr 1 V830) V831))
	  ((shen/and (shen/cons? V829)
		     (shen/and (shen/cons? (shen/hd V829))
			       (shen/and
				(shen/cons? (nthcdr 1 (shen/hd V829)))
				(shen/and
				 (shen/cons? (nthcdr 2 (shen/hd V829)))
				 (shen/and
				  (shen/internal/predicate->shen
				   (null (nthcdr 3 (shen/hd V829))))
				  (shen/and (shen/cons? V830)
					    (shen/shen.constructor?
					     (shen/hd (shen/hd V829)))))))))
	   (vector
	    (list
	     (append
	      (list
	       (list (shen/shen.op-test (shen/hd (shen/hd V829)))
		     (shen/hd V830)))
	      V828)
	     (append
	      (list (shen/hd (nthcdr 1 (shen/hd V829)))
		    (shen/hd (nthcdr 2 (shen/hd V829))))
	      (nthcdr 1 V829))
	     (append
	      (list
	       (list (shen/shen.op1 (shen/hd (shen/hd V829)))
		     (shen/hd V830))
	       (list (shen/shen.op2 (shen/hd (shen/hd V829)))
		     (shen/hd V830)))
	      (nthcdr 1 V830))
	     (shen/shen.beta (shen/hd V829) (shen/hd V830) V831))))
	  ((shen/and (shen/cons? V829) (shen/cons? V830))
	   (vector
	    (list
	     (append (list (list '= (shen/hd V829) (shen/hd V830)))
		     V828)
	     (nthcdr 1 V829) (nthcdr 1 V830) V831)))
	  (shen/true
	   (shen/simple-error
	    "implementation error in shen.triple-stack")))))
    (let ((result (funcall #'tail-trampoline V828 V829 V830 V831)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.custom-pattern-triple-stack
    (V832 V833 V834 V835 V836 V837)
  (ignore V832 V833 V834 V835 V836 V837)
  (shen/let W838
	    (shen/shen.custom-pattern-reducer (shen/@p V833 V835))
	    (shen/if (shen/tuple? W838)
		     (shen/let W839 (shen/fst W838)
			       (shen/let W840 (shen/snd W838)
					 (shen/shen.triple-stack
					  (shen/append
					   (shen/reverse W839) V832)
					  (shen/append
					   (shen/map
					    (shen/lambda Z841
							 (shen/fst
							  Z841))
					    W840)
					   V834)
					  (shen/append
					   (shen/map
					    (shen/lambda Z842
							 (shen/snd
							  Z842))
					    W840)
					   V836)
					  (shen/shen.beta V833 V835
							  V837))))
		     (shen/shen.constructor-error V833))))

(defun shen/shen.rectify-test (V845)
  (ignore V845)
  (shen/cond ((shen/internal/predicate->shen (null V845)) 'true)
	     ((shen/and (shen/cons? V845)
			(shen/internal/predicate->shen
			 (null (nthcdr 1 V845))))
	      (shen/hd V845))
	     ((shen/and (shen/cons? V845) (shen/cons? (nthcdr 1 V845)))
	      (list 'and (shen/hd V845)
		    (shen/shen.rectify-test (nthcdr 1 V845))))
	     (shen/true
	      (shen/simple-error
	       "implementation error in shen.rectify-test"))))

(defun shen/shen.beta (V855 V856 V857)
  (ignore V855 V856 V857)
  (shen/cond ((shen/= V855 V857) V856)
	     ((shen/and (shen/cons? V857)
			(shen/and (shen/= 'lambda (shen/hd V857))
				  (shen/and
				   (shen/cons? (nthcdr 1 V857))
				   (shen/and
				    (shen/cons? (nthcdr 2 V857))
				    (shen/and
				     (shen/internal/predicate->shen
				      (null (nthcdr 3 V857)))
				     (shen/= V855
					     (shen/hd (nthcdr 1 V857))))))))
	      V857)
	     ((shen/and (shen/cons? V857)
			(shen/and (shen/= 'let (shen/hd V857))
				  (shen/and
				   (shen/cons? (nthcdr 1 V857))
				   (shen/and
				    (shen/cons? (nthcdr 2 V857))
				    (shen/and
				     (shen/cons? (nthcdr 3 V857))
				     (shen/and
				      (shen/internal/predicate->shen
				       (null (nthcdr 4 V857)))
				      (shen/= V855
					      (shen/hd (nthcdr 1 V857)))))))))
	      (append
	       (list 'let (shen/hd (nthcdr 1 V857))
		     (shen/shen.beta (shen/hd (nthcdr 1 V857)) V856
				     (shen/hd (nthcdr 2 V857))))
	       (nthcdr 3 V857)))
	     ((shen/cons? V857)
	      (shen/map
	       (shen/lambda Z858 (shen/shen.beta V855 V856 Z858)) V857))
	     (shen/true V857)))

(defun shen/shen.op1 (V861)
  (ignore V861)
  (shen/cond ((shen/= 'cons V861) 'hd) ((shen/= '@s V861) 'hdstr)
	     ((shen/= '@p V861) 'fst) ((shen/= '@v V861) 'hdv)
	     (shen/true
	      (shen/simple-error "implementation error in shen.op1"))))

(defun shen/shen.op2 (V864)
  (ignore V864)
  (shen/cond ((shen/= 'cons V864) 'tl) ((shen/= '@s V864) 'tlstr)
	     ((shen/= '@p V864) 'snd) ((shen/= '@v V864) 'tlv)
	     (shen/true
	      (shen/simple-error "implementation error in shen.op2"))))

(defun shen/shen.op-test (V867)
  (ignore V867)
  (shen/cond ((shen/= 'cons V867) 'cons?)
	     ((shen/= '@s V867) 'shen.+string?)
	     ((shen/= '@p V867) 'tuple?)
	     ((shen/= '@v V867) 'shen.+vector?)
	     (shen/true
	      (shen/simple-error
	       "implementation error in shen.op-test"))))

(defun shen/shen.+string? (V868)
  (ignore V868)
  (shen/cond ((shen/= "" V868) 'false) (shen/true (shen/string? V868))))

(defun shen/shen.+vector? (V869)
  (ignore V869)
  (shen/cond ((shen/= V869 (shen/vector 0)) 'false)
	     (shen/true (shen/vector? V869))))

(defun shen/factorise (V872)
  (ignore V872) (shen/cond
		 ((shen/= '+ V872) (shen/set 'shen.*factorise?* 'true))
		 ((shen/= '- V872)
		  (shen/set 'shen.*factorise?* 'false))
		 (shen/true (shen/simple-error "factorise expects a + or a -
"))))

(defun shen/shen.factorise-code (V873)
  (ignore V873)
  (shen/cond ((shen/value 'shen.*factorise?*) (shen/shen.factor V873))
	     (shen/true V873)))

(defun shen/shen.factor (V874)
  (ignore V874)
  (shen/cond
   ((shen/and (shen/cons? V874)
	      (shen/and (shen/= 'defun (shen/hd V874))
			(shen/and (shen/cons? (nthcdr 1 V874))
				  (shen/and
				   (shen/cons? (nthcdr 2 V874))
				   (shen/and
				    (shen/cons? (nthcdr 3 V874))
				    (shen/and
				     (shen/cons?
				      (shen/hd (nthcdr 3 V874)))
				     (shen/and
				      (shen/= 'cond
					      (shen/hd
					       (shen/hd
						(nthcdr 3 V874))))
				      (shen/internal/predicate->shen
				       (null (nthcdr 4 V874))))))))))
    (list 'defun (shen/hd (nthcdr 1 V874)) (shen/hd (nthcdr 2 V874))
	  (shen/shen.factor-recognisors
	   (nthcdr 1 (shen/hd (nthcdr 3 V874))))))
   (shen/true V874)))

(defun shen/shen.factor-recognisors (V877)
  (ignore V877)
  (shen/cond
   ((shen/and (shen/cons? V877)
	      (shen/and (shen/cons? (shen/hd V877))
			(shen/and
			 (shen/= 'true (shen/hd (shen/hd V877)))
			 (shen/and
			  (shen/cons? (nthcdr 1 (shen/hd V877)))
			  (shen/internal/predicate->shen
			   (null (nthcdr 2 (shen/hd V877))))))))
    (shen/hd (nthcdr 1 (shen/hd V877))))
   ((shen/and (shen/cons? V877)
	      (shen/and (shen/cons? (shen/hd V877))
			(shen/and
			 (shen/cons? (shen/hd (shen/hd V877)))
			 (shen/and
			  (shen/= 'and
				  (shen/hd (shen/hd (shen/hd V877))))
			  (shen/and
			   (shen/cons?
			    (nthcdr 1 (shen/hd (shen/hd V877))))
			   (shen/and
			    (shen/cons?
			     (nthcdr 2 (shen/hd (shen/hd V877))))
			    (shen/and
			     (shen/internal/predicate->shen
			      (null
			       (nthcdr 3 (shen/hd (shen/hd V877)))))
			     (shen/and
			      (shen/cons? (nthcdr 1 (shen/hd V877)))
			      (shen/internal/predicate->shen
			       (null (nthcdr 2 (shen/hd V877))))))))))))
    (shen/let W878
	      (shen/shen.pivot-on
	       (shen/hd (nthcdr 1 (shen/hd (shen/hd V877)))) V877 nil)
	      (shen/let W879 (shen/fst W878)
			(shen/if (shen/shen.bad-pivot? W879)
				 (shen/append (list 'if)
					      (shen/append
					       (shen/shen.recursively-factor-selectors
						(shen/hd
						 (shen/hd V877))
						(shen/hd
						 (nthcdr 1
							 (shen/hd V877))))
					       (list
						(shen/shen.factor-recognisors
						 (nthcdr 1 V877)))))
				 (shen/let W880 (shen/snd W878)
					   (shen/let W881
						     (shen/shen.factor-recognisors
						      W880)
						     (shen/let W882
							       (shen/gensym
								'GoTo)
							       (shen/let
								W883
								(shen/reverse
								 (append
								  (list
								   (list
								    'true
								    (list
								     'thaw
								     W882)))
								  W879))
								(shen/let
								 W884
								 (list
								  'let
								  W882
								  (list
								   'freeze
								   W881)
								  (list
								   'if
								   (shen/hd
								    (nthcdr
								     1
								     (shen/hd
								      (shen/hd
								       V877))))
								   (shen/shen.factor-selectors
								    (shen/hd
								     (nthcdr
								      1
								      (shen/hd
								       (shen/hd
									V877))))
								    (shen/shen.factor-recognisors
								     W883))
								   (list
								    'thaw
								    W882)))
								 (shen/shen.remove-indirection
								  W884))))))))))
   ((shen/and (shen/cons? V877)
	      (shen/and (shen/cons? (shen/hd V877))
			(shen/and
			 (shen/cons? (nthcdr 1 (shen/hd V877)))
			 (shen/internal/predicate->shen
			  (null (nthcdr 2 (shen/hd V877)))))))
    (list 'if (shen/hd (shen/hd V877))
	  (shen/hd (nthcdr 1 (shen/hd V877)))
	  (shen/shen.factor-recognisors (nthcdr 1 V877))))
   ((shen/internal/predicate->shen (null V877))
    (list 'simple-error "condition failure"))
   (shen/true (shen/shen.f-error 'shen.factor-recognisors))))

(defun shen/shen.recursively-factor-selectors (V885 V886)
  (ignore V885 V886)
  (shen/cond
   ((shen/and (shen/cons? V885)
	      (shen/and (shen/= 'let (shen/hd V885))
			(shen/and (shen/cons? (nthcdr 1 V885))
				  (shen/and
				   (shen/cons? (nthcdr 2 V885))
				   (shen/and
				    (shen/cons? (nthcdr 3 V885))
				    (shen/internal/predicate->shen
				     (null (nthcdr 4 V885))))))))
    (shen/shen.restore-local (shen/hd (nthcdr 1 V885))
			     (shen/hd (nthcdr 2 V885))
			     (shen/shen.recursively-factor-selectors
			      (shen/hd (nthcdr 3 V885)) V886)))
   ((shen/and (shen/cons? V885)
	      (shen/and (shen/= 'and (shen/hd V885))
			(shen/and (shen/cons? (nthcdr 1 V885))
				  (shen/and
				   (shen/cons? (nthcdr 2 V885))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V885)))))))
    (shen/shen.restore-P (shen/hd (nthcdr 1 V885))
			 (shen/shen.recursively-factor-selectors
			  (shen/shen.factor-selectors
			   (shen/hd (nthcdr 1 V885))
			   (shen/hd (nthcdr 2 V885)))
			  (shen/shen.factor-selectors
			   (shen/hd (nthcdr 1 V885)) V886))))
   (shen/true (list V885 V886))))

(defun shen/shen.restore-P (V887 V888)
  (ignore V887 V888)
  (shen/cond
   ((shen/and (shen/cons? V888)
	      (shen/and (shen/cons? (nthcdr 1 V888))
			(shen/internal/predicate->shen
			 (null (nthcdr 2 V888)))))
    (append (list (list 'and V887 (shen/hd V888))) (nthcdr 1 V888)))
   (shen/true (shen/shen.f-error 'shen.restore-P))))

(defun shen/shen.restore-local (V889 V890 V891)
  (ignore V889 V890 V891)
  (shen/cond
   ((shen/and (shen/cons? V891)
	      (shen/and (shen/cons? (nthcdr 1 V891))
			(shen/internal/predicate->shen
			 (null (nthcdr 2 V891)))))
    (append (list (list 'let V889 V890 (shen/hd V891)))
	    (nthcdr 1 V891)))
   (shen/true (shen/shen.f-error 'shen.restore-local))))

(defun shen/shen.bad-pivot? (V896)
  (ignore V896)
  (shen/cond
   ((shen/and (shen/cons? V896)
	      (shen/internal/predicate->shen (null (nthcdr 1 V896))))
    'true)
   (shen/true 'false)))

(defun shen/shen.remove-indirection (V897)
  (ignore V897)
  (shen/cond
   ((shen/and (shen/cons? V897)
	      (shen/and (shen/= 'let (shen/hd V897))
			(shen/and (shen/cons? (nthcdr 1 V897))
				  (shen/and
				   (shen/cons? (nthcdr 2 V897))
				   (shen/and
				    (shen/cons?
				     (shen/hd (nthcdr 2 V897)))
				    (shen/and
				     (shen/= 'freeze
					     (shen/hd
					      (shen/hd (nthcdr 2 V897))))
				     (shen/and
				      (shen/cons?
				       (nthcdr 1
					       (shen/hd
						(nthcdr 2 V897))))
				      (shen/and
				       (shen/cons?
					(shen/hd
					 (nthcdr 1
						 (shen/hd
						  (nthcdr 2 V897)))))
				       (shen/and
					(shen/= 'thaw
						(shen/hd
						 (shen/hd
						  (nthcdr 1
							  (shen/hd
							   (nthcdr 2
								   V897))))))
					(shen/and
					 (shen/cons?
					  (nthcdr 1
						  (shen/hd
						   (nthcdr 1
							   (shen/hd
							    (nthcdr 2
								    V897))))))
					 (shen/and
					  (shen/internal/predicate->shen
					   (null
					    (nthcdr 2
						    (shen/hd
						     (nthcdr 1
							     (shen/hd
							      (nthcdr
							       2 V897)))))))
					  (shen/and
					   (shen/internal/predicate->shen
					    (null
					     (nthcdr 2
						     (shen/hd
						      (nthcdr 2 V897)))))
					   (shen/and
					    (shen/cons?
					     (nthcdr 3 V897))
					    (shen/and
					     (shen/internal/predicate->shen
					      (null (nthcdr 4 V897)))
					     (shen/symbol?
					      (shen/hd
					       (nthcdr 1
						       (shen/hd
							(nthcdr 1
								(shen/hd
								 (nthcdr
								  2
								  V897)))))))))))))))))))))
    (shen/subst
     (shen/hd
      (nthcdr 1 (shen/hd (nthcdr 1 (shen/hd (nthcdr 2 V897))))))
     (shen/hd (nthcdr 1 V897)) (shen/hd (nthcdr 3 V897))))
   (shen/true V897)))

(defun shen/shen.pivot-on (V900 V901 V902)
  (ignore V900 V901 V902)
  (cl-flet
      ((tail-trampoline (V900 V901 V902) (ignore V900 V901 V902)
	 (shen/cond
	  ((shen/and (shen/cons? V901)
		     (shen/and (shen/cons? (shen/hd V901))
			       (shen/and
				(shen/cons? (shen/hd (shen/hd V901)))
				(shen/and
				 (shen/= 'and
					 (shen/hd
					  (shen/hd (shen/hd V901))))
				 (shen/and
				  (shen/cons?
				   (nthcdr 1 (shen/hd (shen/hd V901))))
				  (shen/and
				   (shen/cons?
				    (nthcdr 2 (shen/hd (shen/hd V901))))
				   (shen/and
				    (shen/internal/predicate->shen
				     (null
				      (nthcdr 3
					      (shen/hd (shen/hd V901)))))
				    (shen/and
				     (shen/cons?
				      (nthcdr 1 (shen/hd V901)))
				     (shen/and
				      (shen/internal/predicate->shen
				       (null (nthcdr 2 (shen/hd V901))))
				      (shen/= V900
					      (shen/hd
					       (nthcdr 1
						       (shen/hd
							(shen/hd V901))))))))))))))
	   (vector
	    (list (shen/hd (nthcdr 1 (shen/hd (shen/hd V901))))
		  (nthcdr 1 V901)
		  (append
		   (list
		    (append
		     (list
		      (shen/hd (nthcdr 2 (shen/hd (shen/hd V901)))))
		     (nthcdr 1 (shen/hd V901))))
		   V902))))
	  ((shen/and (shen/cons? V901)
		     (shen/and (shen/cons? (shen/hd V901))
			       (shen/and
				(shen/cons? (nthcdr 1 (shen/hd V901)))
				(shen/and
				 (shen/internal/predicate->shen
				  (null (nthcdr 2 (shen/hd V901))))
				 (shen/= V900 (shen/hd (shen/hd V901)))))))
	   (vector
	    (list (shen/hd (shen/hd V901)) (nthcdr 1 V901)
		  (append
		   (list
		    (append (list 'true) (nthcdr 1 (shen/hd V901))))
		   V902))))
	  (shen/true (shen/@p V902 V901)))))
    (let ((result (funcall #'tail-trampoline V900 V901 V902)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.factor-selectors (V905 V906)
  (ignore V905 V906)
  (shen/cond
   ((shen/and (shen/cons? V905)
	      (shen/and (shen/cons? (nthcdr 1 V905))
			(shen/internal/predicate->shen
			 (null (nthcdr 2 V905)))))
    (shen/let W907 (shen/shen.op (shen/hd V905))
	      (shen/if (shen/= 'shen.skip W907) V906
		       (shen/shen.factor-selectors-h
			(list
			 (append (list (shen/shen.op1 W907))
				 (nthcdr 1 V905))
			 (append (list (shen/shen.op2 W907))
				 (nthcdr 1 V905)))
			V906))))
   (shen/true V906)))

(defun shen/shen.op (V910)
  (ignore V910)
  (shen/cond ((shen/= 'cons? V910) 'cons)
	     ((shen/= 'shen.+string? V910) '@s)
	     ((shen/= 'shen.+vector? V910) '@v)
	     ((shen/= 'tuple? V910) '@p) (shen/true 'shen.skip)))

(defun shen/shen.factor-selectors-h (V911 V912)
  (ignore V911 V912)
  (cl-flet
      ((tail-trampoline (V911 V912) (ignore V911 V912)
	 (shen/cond ((shen/internal/predicate->shen (null V911)) V912)
		    ((shen/cons? V911)
		     (shen/if
		      (shen/> (shen/occurrences (shen/hd V911) V912) 1)
		      (shen/let W913 (shen/gensym 'Select)
				(list 'let W913 (shen/hd V911)
				      (shen/shen.factor-selectors-h
				       (nthcdr 1 V911)
				       (shen/subst W913 (shen/hd V911)
						   V912))))
		      (vector (list (nthcdr 1 V911) V912))))
		    (shen/true
		     (shen/shen.f-error 'shen.factor-selectors-h)))))
    (let ((result (funcall #'tail-trampoline V911 V912)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/thaw (V3830)
  (ignore V3830)
  (shen/internal/apply-higher-order-function V3830 (list)))

(defun shen/eval (V3831)
  (ignore V3831)
  (shen/eval-kl
   (shen/shen.shen->kl
    (shen/shen.process-applications (shen/macroexpand V3831)
				    (shen/shen.find-types V3831)))))

(defun shen/external (V3832)
  (ignore V3832) (shen/cond ((shen/= 'null V3832) nil) (shen/true
							(shen/trap-error
							 (shen/get
							  V3832
							  'shen.external-symbols
							  (shen/value
							   '*property-vector*))
							 (shen/lambda
							  Z3833
							  (shen/simple-error
							   (shen/cn
							    "package "
							    (shen/shen.app
							     V3832 " does not exist.
;"
							     'shen.a))))))))

(defun shen/internal (V3834)
  (ignore V3834) (shen/cond ((shen/= 'null V3834) nil) (shen/true
							(shen/trap-error
							 (shen/get
							  V3834
							  'shen.internal-symbols
							  (shen/value
							   '*property-vector*))
							 (shen/lambda
							  Z3835
							  (shen/simple-error
							   (shen/cn
							    "package "
							    (shen/shen.app
							     V3834 " does not exist.
;"
							     'shen.a))))))))

(defun shen/fail-if (V3836 V3837)
  (ignore V3836 V3837)
  (shen/if
   (shen/internal/apply-higher-order-function V3836 (list V3837))
   (shen/fail) V3837))

(defun shen/@s (V3838 V3839)
  (ignore V3838 V3839) (shen/cn V3838 V3839))

(defun shen/tc? nil (shen/value 'shen.*tc*))

(defun shen/occurs? nil (shen/value 'shen.*occurs*))

(defun shen/factorise? nil (shen/value 'shen.*factorise?*))

(defun shen/tracked nil (shen/value 'shen.*tracking*))

(defun shen/ps (V3840)
  (ignore V3840) (shen/trap-error
		  (shen/get V3840 'shen.source
			    (shen/value '*property-vector*))
		  (shen/lambda Z3841 (shen/simple-error (shen/shen.app
							 V3840 " not found.
"
							 'shen.a)))))

(defun shen/stinput nil (shen/value '*stinput*))

(defun shen/vector (V3842)
  (ignore V3842)
  (shen/let W3843 (shen/absvector (1+ V3842))
	    (shen/let W3844 (shen/address-> W3843 0 V3842)
		      (shen/let W3845
				(shen/if (shen/= V3842 0) W3844
					 (shen/shen.fillvector W3844 1
							       V3842
							       (shen/fail)))
				W3845))))

(defun shen/shen.fillvector (V3847 V3848 V3849 V3850)
  (ignore V3847 V3848 V3849 V3850)
  (cl-flet
      ((tail-trampoline (V3847 V3848 V3849 V3850)
	 (ignore V3847 V3848 V3849 V3850)
	 (shen/cond
	  ((shen/= V3848 V3849) (shen/address-> V3847 V3849 V3850))
	  (shen/true
	   (vector
	    (list (shen/address-> V3847 V3848 V3850) (1+ V3848) V3849
		  V3850))))))
    (let
	((result (funcall #'tail-trampoline V3847 V3848 V3849 V3850)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/vector? (V3851)
  (ignore V3851)
  (shen/and (shen/absvector? V3851)
	    (shen/let W3852
		      (shen/trap-error (shen/<-address V3851 0)
				       (shen/lambda Z3853 -1))
		      (shen/and (shen/number? W3852) (shen/>= W3852 0)))))

(defun shen/vector-> (V3854 V3855 V3856)
  (ignore V3854 V3855 V3856) (shen/if (shen/= V3855 0)
				      (shen/simple-error "cannot access 0th element of a vector
")
				      (shen/address-> V3854 V3855
						      V3856)))

(defun shen/<-vector (V3857 V3858)
  (ignore V3857 V3858) (shen/if (shen/= V3858 0) (shen/simple-error "cannot access 0th element of a vector
")
				(shen/let W3859
					  (shen/<-address V3857 V3858)
					  (shen/if
					   (shen/= W3859 (shen/fail))
					   (shen/simple-error "vector element not found
")
					   W3859))))

(defun shen/shen.posint? (V3860)
  (ignore V3860) (shen/and (shen/integer? V3860) (shen/>= V3860 0)))

(defun shen/limit (V3861) (ignore V3861) (shen/<-address V3861 0))

(defun shen/symbol? (V3862)
  (ignore V3862)
  (shen/cond
   ((shen/or (shen/boolean? V3862)
	     (shen/or (shen/number? V3862)
		      (shen/or (shen/string? V3862)
			       (shen/or (shen/cons? V3862)
					(shen/or (shen/empty? V3862)
						 (shen/vector? V3862))))))
    'false)
   ((shen/element? V3862
		   (list '{ '} (shen/intern ":") (shen/intern ";")
			 (shen/intern ",")))
    'true)
   (shen/true
    (shen/trap-error
     (shen/let W3863 (shen/str V3862)
	       (shen/shen.analyse-symbol? W3863))
     (shen/lambda Z3864 'false)))))

(defun shen/shen.analyse-symbol? (V3867)
  (ignore V3867)
  (shen/cond
   ((shen/shen.+string? V3867)
    (shen/and (shen/shen.alpha? (shen/string->n (shen/hdstr V3867)))
	      (shen/shen.alphanums? (shen/tlstr V3867))))
   (shen/true
    (shen/simple-error "implementation error in shen.analyse-symbol?"))))

(defun shen/shen.alphanums? (V3870)
  (ignore V3870)
  (shen/cond ((shen/= "" V3870) 'true)
	     ((shen/shen.+string? V3870)
	      (shen/let W3871 (shen/string->n (shen/hdstr V3870))
			(shen/and
			 (shen/or (shen/shen.alpha? W3871)
				  (shen/shen.digit? W3871))
			 (shen/shen.alphanums? (shen/tlstr V3870)))))
	     (shen/true
	      (shen/simple-error
	       "implementation error in shen.alphanums?"))))

(defun shen/variable? (V3872)
  (ignore V3872)
  (shen/cond
   ((shen/or (shen/boolean? V3872)
	     (shen/or (shen/number? V3872) (shen/string? V3872)))
    'false)
   (shen/true
    (shen/trap-error
     (shen/let W3873 (shen/str V3872)
	       (shen/shen.analyse-variable? W3873))
     (shen/lambda Z3874 'false)))))

(defun shen/shen.analyse-variable? (V3877)
  (ignore V3877)
  (shen/cond
   ((shen/shen.+string? V3877)
    (shen/and
     (shen/shen.uppercase? (shen/string->n (shen/hdstr V3877)))
     (shen/shen.alphanums? (shen/tlstr V3877))))
   (shen/true
    (shen/simple-error
     "implementation error in shen.analyse-variable?"))))

(defun shen/gensym (V3878)
  (ignore V3878)
  (shen/concat V3878
	       (shen/set 'shen.*gensym*
			 (1+ (shen/value 'shen.*gensym*)))))

(defun shen/concat (V3879 V3880)
  (ignore V3879 V3880)
  (shen/intern (shen/cn (shen/str V3879) (shen/str V3880))))

(defun shen/@p (V3881 V3882)
  (ignore V3881 V3882)
  (shen/let W3883 (shen/absvector 3)
	    (shen/let W3884 (shen/address-> W3883 0 'shen.tuple)
		      (shen/let W3885 (shen/address-> W3883 1 V3881)
				(shen/let W3886
					  (shen/address-> W3883 2
							  V3882)
					  W3883)))))

(defun shen/fst (V3887) (ignore V3887) (shen/<-address V3887 1))

(defun shen/snd (V3888) (ignore V3888) (shen/<-address V3888 2))

(defun shen/tuple? (V3889)
  (ignore V3889)
  (shen/and (shen/absvector? V3889)
	    (shen/= 'shen.tuple
		    (shen/trap-error (shen/<-address V3889 0)
				     (shen/lambda Z3890
						  'shen.not-tuple)))))

(defun shen/append (Xs Ys) (append Xs Ys))

(defun shen/@v (V3897 V3898)
  (ignore V3897 V3898)
  (shen/let W3899 (shen/limit V3898)
	    (shen/let W3900 (shen/vector (1+ W3899))
		      (shen/let W3901 (shen/vector-> W3900 1 V3897)
				(shen/if (shen/= W3899 0) W3901
					 (shen/shen.@v-help V3898 1
							    W3899
							    W3901))))))

(defun shen/shen.@v-help (V3903 V3904 V3905 V3906)
  (ignore V3903 V3904 V3905 V3906)
  (cl-flet
      ((tail-trampoline (V3903 V3904 V3905 V3906)
	 (ignore V3903 V3904 V3905 V3906)
	 (shen/cond
	  ((shen/= V3904 V3905)
	   (shen/shen.copyfromvector V3903 V3906 V3905 (1+ V3905)))
	  (shen/true
	   (vector
	    (list V3903 (1+ V3904) V3905
		  (shen/shen.copyfromvector V3903 V3906 V3904
					    (1+ V3904))))))))
    (let
	((result (funcall #'tail-trampoline V3903 V3904 V3905 V3906)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.copyfromvector (V3907 V3908 V3909 V3910)
  (ignore V3907 V3908 V3909 V3910)
  (shen/trap-error
   (shen/vector-> V3908 V3910 (shen/<-vector V3907 V3909))
   (shen/lambda Z3911 V3908)))

(defun shen/hdv (V3912)
  (ignore V3912) (shen/trap-error (shen/<-vector V3912 1) (shen/lambda
							   Z3913
							   (shen/simple-error
							    "hdv needs a non-empty vector as an argument
"))))

(defun shen/tlv (V3914)
  (ignore V3914) (shen/let W3915 (shen/limit V3914) (shen/if
						     (shen/= W3915 0)
						     (shen/simple-error
						      "cannot take the tail of the empty vector
")
						     (shen/if
						      (shen/= W3915 1)
						      (shen/vector 0)
						      (shen/let W3916
								(shen/vector
								 (shen/-
								  W3915
								  1))
								(shen/shen.tlv-help
								 V3914
								 2
								 W3915
								 (shen/vector
								  (shen/-
								   W3915
								   1))))))))

(defun shen/shen.tlv-help (V3918 V3919 V3920 V3921)
  (ignore V3918 V3919 V3920 V3921)
  (cl-flet
      ((tail-trampoline (V3918 V3919 V3920 V3921)
	 (ignore V3918 V3919 V3920 V3921)
	 (shen/cond
	  ((shen/= V3919 V3920)
	   (shen/shen.copyfromvector V3918 V3921 V3920
				     (shen/- V3920 1)))
	  (shen/true
	   (vector
	    (list V3918 (1+ V3919) V3920
		  (shen/shen.copyfromvector V3918 V3921 V3919
					    (shen/- V3919 1))))))))
    (let
	((result (funcall #'tail-trampoline V3918 V3919 V3920 V3921)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/assoc (V3933 V3934)
  (ignore V3933 V3934) (cl-flet ((tail-trampoline (V3933 V3934)
				   (ignore V3933 V3934) (shen/cond
							 ((shen/internal/predicate->shen
							   (null V3934))
							  nil)
							 ((shen/and
							   (shen/cons?
							    V3934)
							   (shen/and
							    (shen/cons?
							     (shen/hd
							      V3934))
							    (shen/=
							     V3933
							     (shen/hd
							      (shen/hd
							       V3934)))))
							  (shen/hd
							   V3934))
							 ((shen/cons?
							   V3934)
							  (vector
							   (list V3933
								 (nthcdr
								  1
								  V3934))))
							 (shen/true
							  (shen/simple-error
							   "attempt to search a non-list with assoc
")))))
			 (let
			     ((result
			       (funcall #'tail-trampoline V3933 V3934)))
			   (while (vectorp result)
			     (setq result
				   (apply #'tail-trampoline
					  (aref result 0))))
			   result)))

(defun shen/shen.assoc-set (V3938 V3939 V3940)
  (ignore V3938 V3939 V3940)
  (shen/cond
   ((shen/internal/predicate->shen (null V3940))
    (list (append (list V3938) V3939)))
   ((shen/and (shen/cons? V3940)
	      (shen/and (shen/cons? (shen/hd V3940))
			(shen/= V3938 (shen/hd (shen/hd V3940)))))
    (append (list (append (list (shen/hd (shen/hd V3940))) V3939))
	    (nthcdr 1 V3940)))
   ((shen/cons? V3940)
    (append (list (shen/hd V3940))
	    (shen/shen.assoc-set V3938 V3939 (nthcdr 1 V3940))))
   (shen/true (shen/shen.f-error 'shen.assoc-set))))

(defun shen/shen.assoc-rm (V3944 V3945)
  (ignore V3944 V3945)
  (shen/cond ((shen/internal/predicate->shen (null V3945)) nil)
	     ((shen/and (shen/cons? V3945)
			(shen/and (shen/cons? (shen/hd V3945))
				  (shen/= V3944
					  (shen/hd (shen/hd V3945)))))
	      (nthcdr 1 V3945))
	     ((shen/cons? V3945)
	      (append (list (shen/hd V3945))
		      (shen/shen.assoc-rm V3944 (nthcdr 1 V3945))))
	     (shen/true (shen/shen.f-error 'shen.assoc-rm))))

(defun shen/boolean? (V3948)
  (ignore V3948)
  (shen/cond ((shen/= 'true V3948) 'true)
	     ((shen/= 'false V3948) 'true) (shen/true 'false)))

(defun shen/nl (V3949)
  (ignore V3949) (cl-flet ((tail-trampoline (V3949) (ignore V3949)
			     (shen/cond ((shen/= 0 V3949) 0)
					(shen/true (shen/do (shen/pr "
"
								     (shen/stoutput))
							    (vector
							     (list
							      (shen/-
							       V3949 1))))))))
		   (let ((result (funcall #'tail-trampoline V3949)))
		     (while (vectorp result)
		       (setq result
			     (apply #'tail-trampoline (aref result 0))))
		     result)))

(defun shen/difference (V3956 V3957)
  (ignore V3956 V3957) (cl-flet ((tail-trampoline (V3956 V3957)
				   (ignore V3956 V3957) (shen/cond
							 ((shen/internal/predicate->shen
							   (null V3956))
							  nil)
							 ((shen/cons?
							   V3956)
							  (shen/if
							   (shen/element?
							    (shen/hd
							     V3956)
							    V3957)
							   (vector
							    (list
							     (nthcdr 1
								     V3956)
							     V3957))
							   (append
							    (list
							     (shen/hd
							      V3956))
							    (shen/difference
							     (nthcdr 1
								     V3956)
							     V3957))))
							 (shen/true
							  (shen/simple-error
							   "attempt to find the difference with a non-list
")))))
			 (let
			     ((result
			       (funcall #'tail-trampoline V3956 V3957)))
			   (while (vectorp result)
			     (setq result
				   (apply #'tail-trampoline
					  (aref result 0))))
			   result)))

(defun shen/do (V3958 V3959) (ignore V3958 V3959) V3959)

(defun shen/element? (Element Xs)
  (let ((SearchList Xs) (Found nil))
    (while (and (not Found) SearchList)
      (setq Found (shen/internal/= Element (pop SearchList))))
    (shen/internal/predicate->shen Found)))

(defun shen/empty? (V3975)
  (ignore V3975)
  (shen/cond ((shen/internal/predicate->shen (null V3975)) 'true)
	     (shen/true 'false)))

(defun shen/fix (V3976 V3977)
  (ignore V3976 V3977)
  (shen/shen.fix-help V3976 V3977
		      (shen/internal/apply-higher-order-function V3976
								 (list
								  V3977))))

(defun shen/shen.fix-help (V3983 V3984 V3985)
  (ignore V3983 V3984 V3985)
  (cl-flet
      ((tail-trampoline (V3983 V3984 V3985) (ignore V3983 V3984 V3985)
	 (shen/cond ((shen/= V3984 V3985) V3985)
		    (shen/true
		     (vector
		      (list V3983 V3985
			    (shen/internal/apply-higher-order-function
			     V3983 (list V3985))))))))
    (let ((result (funcall #'tail-trampoline V3983 V3984 V3985)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/put (X Pointer Y Dict)
  (let*
      ((Contents (shen/<-address Dict 3))
       (X-Contents (shen/<-address Contents X)))
    (if X-Contents (progn (puthash Pointer Y X-Contents) Y)
      (progn
	(setq X-Contents (shen/absvector 100))
	(puthash X X-Contents Contents) (puthash Pointer Y X-Contents)
	Y))))

(defun shen/unput (X Pointer Dict)
  (let*
      ((Contents (shen/<-address Dict 3))
       (X-Contents (shen/<-address Contents X)))
    (progn (if X-Contents (remhash Pointer X-Contents)) X)))

(defun shen/get (X Pointer Dict)
  (let*
      ((Contents (shen/<-address Dict 3))
       (X-Contents (shen/<-address Contents X))
       (Pointer-Contents
	(if X-Contents (shen/<-address X-Contents Pointer))))
    (if (not Pointer-Contents) (shen/simple-error "value not found")
      Pointer-Contents)))

(defun shen/hash (N Div)
  "Hash N into [0,DIV), agreeing with Shen equality.
Integral floats and their corresponding integers are equal in Shen, so
normalize them to the same key before hashing."
  (let
      ((key
	(if
	    (and (floatp N) (not (isnan N)) (not (= (abs N) 1.0e+INF))
		 (= N (ffloor N))
		 (or shen/has-bignums
		     (and (>= N most-negative-fixnum)
			  (<= N most-positive-fixnum))))
	    (truncate N)
	  N)))
    (mod (sxhash key) Div)))

(defun shen/shen.hashkey (V4010)
  (ignore V4010)
  (shen/let W4011
	    (shen/map (shen/lambda Z4012 (shen/string->n Z4012))
		      (shen/explode V4010))
	    (shen/shen.prodbutzero W4011 1)))

(defun shen/shen.prodbutzero (V4013 V4014)
  (ignore V4013 V4014)
  (cl-flet
      ((tail-trampoline (V4013 V4014) (ignore V4013 V4014)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V4013)) V4014)
	  ((shen/and (shen/cons? V4013) (shen/= 0 (shen/hd V4013)))
	   (vector (list (nthcdr 1 V4013) V4014)))
	  ((shen/cons? V4013)
	   (shen/if (shen/> V4014 10000000000)
		    (vector
		     (list (nthcdr 1 V4013)
			   (shen/+ V4014 (shen/hd V4013))))
		    (vector
		     (list (nthcdr 1 V4013)
			   (shen/* V4014 (shen/hd V4013))))))
	  (shen/true (shen/shen.f-error 'shen.prodbutzero)))))
    (let ((result (funcall #'tail-trampoline V4013 V4014)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.mod (N Div) (mod N Div))

(defun shen/shen.multiples (V4021 V4022)
  (ignore V4021 V4022)
  (cl-flet
      ((tail-trampoline (V4021 V4022) (ignore V4021 V4022)
	 (shen/cond
	  ((shen/and (shen/cons? V4022) (shen/> (shen/hd V4022) V4021))
	   (nthcdr 1 V4022))
	  ((shen/cons? V4022)
	   (vector
	    (list V4021
		  (append (list (shen/* 2 (shen/hd V4022))) V4022))))
	  (shen/true
	   (shen/simple-error "implementation error in shen.multiples")))))
    (let ((result (funcall #'tail-trampoline V4021 V4022)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.modh (V4029 V4030)
  (ignore V4029 V4030)
  (cl-flet
      ((tail-trampoline (V4029 V4030) (ignore V4029 V4030)
	 (shen/cond ((shen/= 0 V4029) 0)
		    ((shen/internal/predicate->shen (null V4030))
		     V4029)
		    ((shen/and (shen/cons? V4030)
			       (shen/> (shen/hd V4030) V4029))
		     (shen/if (shen/empty? (nthcdr 1 V4030)) V4029
			      (vector (list V4029 (nthcdr 1 V4030)))))
		    ((shen/cons? V4030)
		     (vector
		      (list (shen/- V4029 (shen/hd V4030)) V4030)))
		    (shen/true
		     (shen/simple-error
		      "implementation error in shen.modh")))))
    (let ((result (funcall #'tail-trampoline V4029 V4030)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/sum (Xs) (apply #'+ Xs))

(defun shen/head (V4038)
  (ignore V4038) (shen/cond ((shen/cons? V4038) (shen/hd V4038))
			    (shen/true (shen/simple-error "head expects a non-empty list
"))))

(defun shen/tail (V4043)
  (ignore V4043) (shen/cond ((shen/cons? V4043) (nthcdr 1 V4043))
			    (shen/true (shen/simple-error "tail expects a non-empty list
"))))

(defun shen/hdstr (V4044) (ignore V4044) (shen/pos V4044 0))

(defun shen/intersection (V4051 V4052)
  (ignore V4051 V4052) (cl-flet ((tail-trampoline (V4051 V4052)
				   (ignore V4051 V4052) (shen/cond
							 ((shen/internal/predicate->shen
							   (null V4051))
							  nil)
							 ((shen/cons?
							   V4051)
							  (shen/if
							   (shen/element?
							    (shen/hd
							     V4051)
							    V4052)
							   (append
							    (list
							     (shen/hd
							      V4051))
							    (shen/intersection
							     (nthcdr 1
								     V4051)
							     V4052))
							   (vector
							    (list
							     (nthcdr 1
								     V4051)
							     V4052))))
							 (shen/true
							  (shen/simple-error
							   "attempt to find the intersection with a non-list
")))))
			 (let
			     ((result
			       (funcall #'tail-trampoline V4051 V4052)))
			   (while (vectorp result)
			     (setq result
				   (apply #'tail-trampoline
					  (aref result 0))))
			   result)))

(defun shen/reverse (V4053)
  (ignore V4053) (shen/shen.reverse-help V4053 nil))

(defun shen/shen.reverse-help (V4058 V4059)
  (ignore V4058 V4059) (cl-flet ((tail-trampoline (V4058 V4059)
				   (ignore V4058 V4059) (shen/cond
							 ((shen/internal/predicate->shen
							   (null V4058))
							  V4059)
							 ((shen/cons?
							   V4058)
							  (vector
							   (list
							    (nthcdr 1
								    V4058)
							    (append
							     (list
							      (shen/hd
							       V4058))
							     V4059))))
							 (shen/true
							  (shen/simple-error
							   "attempt to reverse a non-list
")))))
			 (let
			     ((result
			       (funcall #'tail-trampoline V4058 V4059)))
			   (while (vectorp result)
			     (setq result
				   (apply #'tail-trampoline
					  (aref result 0))))
			   result)))

(defun shen/union (V4064 V4065)
  (ignore V4064 V4065) (cl-flet ((tail-trampoline (V4064 V4065)
				   (ignore V4064 V4065) (shen/cond
							 ((shen/internal/predicate->shen
							   (null V4064))
							  V4065)
							 ((shen/cons?
							   V4064)
							  (shen/if
							   (shen/element?
							    (shen/hd
							     V4064)
							    V4065)
							   (vector
							    (list
							     (nthcdr 1
								     V4064)
							     V4065))
							   (append
							    (list
							     (shen/hd
							      V4064))
							    (shen/union
							     (nthcdr 1
								     V4064)
							     V4065))))
							 (shen/true
							  (shen/simple-error
							   "attempt to find the union with a non-list
")))))
			 (let
			     ((result
			       (funcall #'tail-trampoline V4064 V4065)))
			   (while (vectorp result)
			     (setq result
				   (apply #'tail-trampoline
					  (aref result 0))))
			   result)))

(defun shen/y-or-n? (V4066)
  (ignore V4066) (cl-flet ((tail-trampoline (V4066) (ignore V4066)
			     (shen/let W4067
				       (shen/pr
					(shen/shen.proc-nl V4066)
					(shen/stoutput))
				       (shen/let W4068
						 (shen/pr " (y/n) "
							  (shen/stoutput))
						 (shen/let W4069
							   (shen/shen.app
							    (shen/read
							     (shen/stinput))
							    "" 'shen.s)
							   (shen/if
							    (shen/=
							     "y" W4069)
							    'true
							    (shen/if
							     (shen/=
							      "n"
							      W4069)
							     'false
							     (shen/do
							      (shen/pr "please answer y or n
"
								       (shen/stoutput))
							      (vector
							       (list
								V4066))))))))))
		   (let ((result (funcall #'tail-trampoline V4066)))
		     (while (vectorp result)
		       (setq result
			     (apply #'tail-trampoline (aref result 0))))
		     result)))

(defun shen/not (V4070) (ignore V4070) (shen/if V4070 'false 'true))

(defun shen/abort nil (shen/simple-error ""))

(defun shen/subst (V4076 V4077 V4078)
  (ignore V4076 V4077 V4078)
  (shen/cond ((shen/= V4077 V4078) V4076)
	     ((shen/cons? V4078)
	      (append (list (shen/subst V4076 V4077 (shen/hd V4078)))
		      (shen/subst V4076 V4077 (nthcdr 1 V4078))))
	     (shen/true V4078)))

(defun shen/explode (V4079)
  (ignore V4079)
  (shen/shen.explode-h (shen/shen.app V4079 "" 'shen.a)))

(defun shen/shen.explode-h (V4082)
  (ignore V4082)
  (shen/cond ((shen/= "" V4082) nil)
	     ((shen/shen.+string? V4082)
	      (append (list (shen/hdstr V4082))
		      (shen/shen.explode-h (shen/tlstr V4082))))
	     (shen/true
	      (shen/simple-error "implementation error in explode-h"))))

(defun shen/cd (V4083)
  (ignore V4083)
  (shen/set '*home-directory*
	    (shen/if (shen/= V4083 "") ""
		     (shen/shen.app V4083 "/" 'shen.a))))

(defun shen/shen.for-each (V4084 V4085)
  (ignore V4084 V4085)
  (cl-flet
      ((tail-trampoline (V4084 V4085) (ignore V4084 V4085)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V4085)) 'true)
	  ((shen/cons? V4085)
	   (shen/let W4086
		     (shen/internal/apply-higher-order-function V4084
								(list
								 (shen/hd
								  V4085)))
		     (vector (list V4084 (nthcdr 1 V4085)))))
	  (shen/true (shen/shen.f-error 'shen.for-each)))))
    (let ((result (funcall #'tail-trampoline V4084 V4085)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/map (F Xs)
  (mapcar
   (lambda (X) (shen/internal/apply-higher-order-function F (list X)))
   Xs))

(defun shen/shen.map-h (V4089 V4090 V4091)
  (ignore V4089 V4090 V4091)
  (cl-flet
      ((tail-trampoline (V4089 V4090 V4091) (ignore V4089 V4090 V4091)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V4090))
	   (shen/reverse V4091))
	  ((shen/cons? V4090)
	   (vector
	    (list V4089 (nthcdr 1 V4090)
		  (append
		   (list
		    (shen/internal/apply-higher-order-function V4089
							       (list
								(shen/hd
								 V4090))))
		   V4091))))
	  (shen/true (shen/shen.f-error 'shen.map-h)))))
    (let ((result (funcall #'tail-trampoline V4089 V4090 V4091)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/length (V4092)
  (ignore V4092) (shen/shen.length-h V4092 0))

(defun shen/shen.length-h (V4097 V4098)
  (ignore V4097 V4098)
  (cl-flet
      ((tail-trampoline (V4097 V4098) (ignore V4097 V4098)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V4097)) V4098)
	  (shen/true (vector (list (nthcdr 1 V4097) (1+ V4098)))))))
    (let ((result (funcall #'tail-trampoline V4097 V4098)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/occurrences (V4104 V4105)
  (ignore V4104 V4105)
  (shen/cond ((shen/= V4104 V4105) 1)
	     ((shen/cons? V4105)
	      (shen/+ (shen/occurrences V4104 (shen/hd V4105))
		      (shen/occurrences V4104 (nthcdr 1 V4105))))
	     (shen/true 0)))

(defun shen/nth (I Xs) (nth I Xs))

(defun shen/integer? (N)
  "Shen integrality: 4.0 is an integer, 4.5 and Inf/NaN are not."
  (shen/internal/predicate->shen
   (and (numberp N)
	(or (integerp N)
	    (and (not (isnan N)) (not (= (abs N) 1.0e+INF))
		 (= N (ffloor N)))))))

(defun shen/shen.abs (V4114)
  (ignore V4114) (shen/if (shen/> V4114 0) V4114 (shen/- 0 V4114)))

(defun shen/shen.magless (V4115 V4116)
  (ignore V4115 V4116)
  (cl-flet
      ((tail-trampoline (V4115 V4116) (ignore V4115 V4116)
	 (shen/let W4117 (shen/* V4116 2)
		   (shen/if (shen/> W4117 V4115) V4116
			    (vector (list V4115 W4117))))))
    (let ((result (funcall #'tail-trampoline V4115 V4116)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.integer-test? (V4121 V4122)
  (ignore V4121 V4122)
  (cl-flet
      ((tail-trampoline (V4121 V4122) (ignore V4121 V4122)
	 (shen/cond ((shen/= 0 V4121) 'true) ((shen/> 1 V4121) 'false)
		    (shen/true
		     (shen/let W4123 (shen/- V4121 V4122)
			       (shen/if (shen/> 0 W4123)
					(shen/integer? V4121)
					(vector (list W4123 V4122))))))))
    (let ((result (funcall #'tail-trampoline V4121 V4122)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/mapcan (V4130 V4131)
  (ignore V4130 V4131) (shen/cond
			((shen/internal/predicate->shen (null V4131))
			 nil)
			((shen/cons? V4131)
			 (shen/append
			  (shen/internal/apply-higher-order-function
			   V4130 (list (shen/hd V4131)))
			  (shen/mapcan V4130 (nthcdr 1 V4131))))
			(shen/true (shen/simple-error "attempt to mapcan over a non-list
"))))

(defun shen/== (V4137 V4138)
  (ignore V4137 V4138)
  (shen/cond ((shen/= V4137 V4138) 'true) (shen/true 'false)))

(defun shen/bound? (V4139)
  (ignore V4139)
  (shen/and (shen/symbol? V4139)
	    (shen/let W4140
		      (shen/trap-error (shen/value V4139)
				       (shen/lambda Z4141
						    'shen.this-symbol-is-unbound))
		      (shen/if
		       (shen/= W4140 'shen.this-symbol-is-unbound)
		       'false 'true))))

(defun shen/shen.string->bytes (S)
  (string-to-list (encode-coding-string S 'utf-8)))

(defun shen/maxinferences (V4143)
  (ignore V4143) (shen/if (shen/< V4143 0)
			  (shen/value 'shen.*maxinferences*) (shen/if
							      (shen/integer?
							       V4143)
							      (shen/set
							       'shen.*maxinferences*
							       V4143)
							      (shen/simple-error
							       "maxinferences expects an integer value
"))))

(defun shen/inferences nil (shen/value 'shen.*infs*))

(defun shen/protect (V4144) (ignore V4144) V4144)

(defun shen/sterror nil (shen/value '*sterror*))

(defun shen/stoutput nil (shen/value '*stoutput*))

(defun shen/string->symbol (V4145)
  (ignore V4145)
  (shen/let W4146 (shen/intern V4145)
	    (shen/if (shen/symbol? W4146) W4146
		     (shen/simple-error
		      (shen/cn "cannot intern "
			       (shen/shen.app V4145 " to a symbol"
					      'shen.s))))))

(defun shen/optimise (V4149)
  (ignore V4149) (shen/cond
		  ((shen/= '+ V4149) (shen/set 'shen.*optimise* 'true))
		  ((shen/= '- V4149)
		   (shen/set 'shen.*optimise* 'false))
		  (shen/true (shen/simple-error "optimise expects a + or a -.
"))))

(defun shen/os nil (shen/value '*os*))

(defun shen/language nil (shen/value '*language*))

(defun shen/version nil (shen/value '*version*))

(defun shen/port nil (shen/value '*port*))

(defun shen/porters nil (shen/value '*porters*))

(defun shen/implementation nil (shen/value '*implementation*))

(defun shen/release nil (shen/value '*release*))

(defun shen/package? (V4150)
  (ignore V4150)
  (shen/cond ((shen/= 'null V4150) 'true)
	     (shen/true
	      (shen/trap-error (shen/do (shen/external V4150) 'true)
			       (shen/lambda Z4151 'false)))))

(defun shen/fail nil 'shen.fail!)

(defun shen/userdefs nil (shen/value 'shen.*userdefs*))

(defun shen/optimise? nil (shen/value 'shen.*optimise*))

(defun shen/hush? nil (shen/value '*hush*))

(defun shen/system-S? nil
  (shen/value 'shen.*shen-type-theory-enabled?*))

(defun shen/enable-type-theory (V4154)
  (ignore V4154) (shen/cond
		  ((shen/= '+ V4154)
		   (shen/set 'shen.*shen-type-theory-enabled?* 'true))
		  ((shen/= '- V4154)
		   (shen/set 'shen.*shen-type-theory-enabled?* 'false))
		  (shen/true (shen/simple-error "enable-type-theory expects a + or a -
"))))

(defun shen/hush (V4157)
  (ignore V4157) (shen/cond
		  ((shen/= '+ V4157) (shen/set '*hush* 'true))
		  ((shen/= '- V4157) (shen/set '*hush* 'false))
		  (shen/true (shen/simple-error "hush expects a + or a -
"))))

(defun shen/tc (V4160)
  (ignore V4160)
  (shen/cond ((shen/= '+ V4160) (shen/set 'shen.*tc* 'true))
	     ((shen/= '- V4160) (shen/set 'shen.*tc* 'false))
	     (shen/true (shen/simple-error "tc expects a + or -"))))

(defun shen/destroy (V4161)
  (ignore V4161)
  (shen/do
   (shen/set 'shen.*sigf*
	     (shen/shen.unassoc V4161 (shen/value 'shen.*sigf*)))
   V4161))

(defun shen/shen.unassoc (V4171 V4172)
  (ignore V4171 V4172)
  (shen/cond ((shen/internal/predicate->shen (null V4172)) nil)
	     ((shen/and (shen/cons? V4172)
			(shen/and (shen/cons? (shen/hd V4172))
				  (shen/= V4171
					  (shen/hd (shen/hd V4172)))))
	      (nthcdr 1 V4172))
	     ((shen/cons? V4172)
	      (append (list (shen/hd V4172))
		      (shen/shen.unassoc V4171 (nthcdr 1 V4172))))
	     (shen/true
	      (shen/simple-error
	       "implementation error in shen.unassoc"))))

(defun shen/in-package (V4173)
  (ignore V4173) (shen/if (shen/package? V4173)
			  (shen/set 'shen.*package* V4173)
			  (shen/simple-error (shen/cn "package "
						      (shen/shen.app
						       V4173 " does not exist
"
						       'shen.a)))))

(defun shen/write-to-file (V4174 V4175)
  (ignore V4174 V4175)
  (shen/let W4176 (shen/open V4174 'out)
	    (shen/let W4177
		      (shen/if (shen/string? V4175) V4175
			       (shen/shen.app V4175 "" 'shen.s))
		      (shen/let W4178 (shen/pr W4177 W4176)
				(shen/let W4179 (shen/close W4176)
					  V4175)))))

(defun shen/fresh nil (shen/shen.freshterm (shen/gensym 'shen.t)))

(defun shen/update-lambda-table (V4180 V4181)
  (ignore V4180 V4181)
  (shen/let W4182
	    (shen/put V4180 'arity V4181
		      (shen/value '*property-vector*))
	    (shen/let W4183 (shen/shen.lambda-entry V4180)
		      (shen/let W4184
				(shen/if (shen/empty? W4183)
					 (shen/unput V4180
						     'shen.lambda-form
						     (shen/value
						      '*property-vector*))
					 (shen/shen.set-lambda-form-entry
					  W4183))
				V4180))))

(defun shen/shen.precompiled-function? (V4187) (ignore V4187) 'false)

(defun shen/shen.update-lambda-table/precompiled
    (V4188 V4189 V4190 V4191)
  (ignore V4188 V4189 V4190 V4191)
  (shen/if V4191
	   (shen/let W4192
		     (shen/put V4188 'arity V4189
			       (shen/value '*property-vector*))
		     (shen/let W4193 (shen/thaw V4190)
			       (shen/let W4194
					 (shen/if (shen/= V4189 0)
						  (shen/unput V4188
							      'shen.lambda-form
							      (shen/value
							       '*property-vector*))
						  (shen/shen.set-lambda-form-entry
						   (append
						    (list V4188) W4193)))
					 V4188)))
	   (shen/update-lambda-table V4188 V4189)))

(defun shen/specialise (V4197 V4198)
  (ignore V4197 V4198) (shen/cond
			((shen/= 0 V4198)
			 (shen/do
			  (shen/set 'shen.*special*
				    (shen/remove V4197
						 (shen/value
						  'shen.*special*)))
			  (shen/do
			   (shen/set 'shen.*extraspecial*
				     (shen/remove V4197
						  (shen/value
						   'shen.*extraspecial*)))
			   V4197)))
			((shen/= 1 V4198)
			 (shen/do
			  (shen/set 'shen.*special*
				    (shen/adjoin V4197
						 (shen/value
						  'shen.*special*)))
			  (shen/do
			   (shen/set 'shen.*extraspecial*
				     (shen/remove V4197
						  (shen/value
						   'shen.*extraspecial*)))
			   V4197)))
			((shen/= 2 V4198)
			 (shen/do
			  (shen/set 'shen.*special*
				    (shen/remove V4197
						 (shen/value
						  'shen.*special*)))
			  (shen/do
			   (shen/set 'shen.*extraspecial*
				     (shen/adjoin V4197
						  (shen/value
						   'shen.*extraspecial*)))
			   V4197)))
			(shen/true (shen/simple-error "specialise requires values of 0, 1 or 2
"))))

(defun shen/absolute (V4199)
  (ignore V4199)
  (shen/set '*absolute* (append (list V4199) (shen/value '*absolute*))))

(defun shen/unabsolute (V4200)
  (ignore V4200)
  (shen/set '*absolute* (shen/remove V4200 (shen/value '*absolute*))))

(defun shen/shen.dict (Size)
  (let ((Dict (shen/absvector 4)) (Contents (shen/absvector Size)))
    (progn
      (shen/address-> Dict 0 'dictionary) (shen/address-> Dict 1 Size)
      (shen/address-> Dict 2 0) (shen/address-> Dict 3 Contents) Dict)))

(defun shen/shen.dict? (V4228)
  (ignore V4228)
  (shen/and (shen/absvector? V4228)
	    (shen/=
	     (shen/trap-error (shen/<-address V4228 0)
			      (shen/lambda Z4229 'shen.not-dictionary))
	     'shen.dictionary)))

(defun shen/shen.dict-capacity (V4230)
  (ignore V4230) (shen/<-address V4230 1))

(defun shen/shen.dict-count (V4231)
  (ignore V4231) (shen/<-address V4231 2))

(defun shen/shen.dict-count-> (V4232 V4233)
  (ignore V4232 V4233) (shen/address-> V4232 2 V4233))

(defun shen/shen.<-dict-bucket (V4234 V4235)
  (ignore V4234 V4235) (shen/<-address V4234 (shen/+ 3 V4235)))

(defun shen/shen.dict-bucket-> (V4236 V4237 V4238)
  (ignore V4236 V4237 V4238)
  (shen/address-> V4236 (shen/+ 3 V4237) V4238))

(defun shen/shen.dict-update-count (V4239 V4240 V4241)
  (ignore V4239 V4240 V4241)
  (shen/let W4242 (shen/- (shen/length V4241) (shen/length V4240))
	    (shen/shen.dict-count-> V4239
				    (shen/+ W4242
					    (shen/shen.dict-count
					     V4239)))))

(defun shen/shen.dict-index (V4243 V4244)
  (ignore V4243 V4244)
  (shen/let W4245 (shen/shen.dict-capacity V4243)
	    (shen/let W4246 (shen/hash V4244 (1+ W4245))
		      (shen/if
		       (shen/and (shen/> W4246 0)
				 (shen/<= W4246 W4245))
		       (shen/- W4246 1) 0))))

(defun shen/shen.dict-> (Dict Key Value)
  (let*
      ((Count (shen/shen.dict-count Dict))
       (Contents (shen/<-address Dict 3))
       (Exists (shen/<-address Contents Key)))
    (progn
      (if (not Exists) (shen/address-> Dict 2 (1+ Count)))
      (shen/address-> Contents Key Value))))

(defun shen/shen.<-dict (Dict Key)
  (let*
      ((Contents (shen/<-address Dict 3))
       (Existing (shen/<-address Contents Key)))
    (if (not Existing)
	(shen/freeze (shen/simple-error "value not found"))
      Existing)))

(defun shen/shen.dict-rm (Dict Key)
  (let*
      ((Count (shen/shen.dict-count Dict))
       (Contents (shen/<-address Dict 3))
       (Exists (shen/<-address Contents Key)))
    (if (not Exists) Key
      (progn
	(remhash Key Contents) (shen/address-> Dict 2 (1- Count)) Key))))

(defun shen/shen.dict-fold (F Dict Acc)
  (let ((Contents (shen/<-address Dict 3)) (NewAcc Acc))
    (maphash
     (lambda (Key Value)
       (setq NewAcc
	     (shen/internal/apply-higher-order-function F
							(list Key
							      Value
							      NewAcc))))
     Contents)
    NewAcc))

(defun shen/shen.dict-fold-h (V4272 V4273 V4274 V4275 V4276)
  (ignore V4272 V4273 V4274 V4275 V4276)
  (cl-flet
      ((tail-trampoline (V4272 V4273 V4274 V4275 V4276)
	 (ignore V4272 V4273 V4274 V4275 V4276)
	 (shen/cond ((shen/= V4275 V4276) V4274)
		    (shen/true
		     (shen/let W4277
			       (shen/shen.<-dict-bucket V4273 V4275)
			       (shen/let W4278
					 (shen/shen.bucket-fold V4272
								W4277
								V4274)
					 (vector
					  (list V4272 V4273 W4278
						(1+ V4275) V4276))))))))
    (let
	((result
	  (funcall #'tail-trampoline V4272 V4273 V4274 V4275 V4276)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.bucket-fold (V4279 V4280 V4281)
  (ignore V4279 V4280 V4281)
  (cl-flet
      ((tail-trampoline (V4279 V4280 V4281) (ignore V4279 V4280 V4281)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V4280)) V4281)
	  ((shen/and (shen/cons? V4280) (shen/cons? (shen/hd V4280)))
	   (shen/internal/apply-function-expression
	    (shen/internal/apply-function-expression
	     (shen/internal/apply-higher-order-function V4279
							(list
							 (shen/hd
							  (shen/hd
							   V4280))))
	     (list (nthcdr 1 (shen/hd V4280))))
	    (list (vector (list V4279 (nthcdr 1 V4280) V4281)))))
	  (shen/true (shen/shen.f-error 'shen.bucket-fold)))))
    (let ((result (funcall #'tail-trampoline V4279 V4280 V4281)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.dict-keys (Dict)
  (let ((Contents (shen/<-address Dict 3)) (keys nil))
    (maphash (lambda (key _value) (push key keys)) Contents) keys))

(defun shen/shen.dict-values (Dict)
  (let ((Contents (shen/<-address Dict 3)) (values nil))
    (maphash (lambda (_key value) (push value values)) Contents)
    values))

(defun shen/shen.<datatype> (V3418)
  (ignore V3418)
  (shen/let W3419
	    (shen/if (shen/cons? V3418)
		     (shen/let W3420 (shen/head V3418)
			       (shen/let W3421 (shen/tail V3418)
					 (shen/let W3422
						   (shen/shen.<datatype-rules>
						    W3421)
						   (shen/if
						    (shen/shen.parse-failure?
						     W3422)
						    (shen/shen.parse-failure)
						    (shen/let W3423
							      (shen/shen.<-out
							       W3422)
							      (shen/let
							       W3424
							       (shen/shen.in->
								W3422)
							       (shen/shen.comb
								W3424
								(shen/let
								 W3425
								 (shen/shen.rules->prolog
								  W3420
								  W3423)
								 (shen/shen.remember-datatype
								  W3420
								  (shen/fn
								   W3420))))))))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3419)
		     (shen/shen.parse-failure) W3419)))

(defun shen/shen.remember-datatype (V3426 V3427)
  (ignore V3426 V3427)
  (shen/do
   (shen/set 'shen.*datatypes*
	     (shen/shen.assoc-> V3426 V3427
				(shen/value 'shen.*datatypes*)))
   (shen/do
    (shen/set 'shen.*alldatatypes*
	      (shen/shen.assoc-> V3426 V3427
				 (shen/value 'shen.*alldatatypes*)))
    V3426)))

(defun shen/shen.<datatype-rules> (V3428)
  (ignore V3428) (shen/let W3429
			   (shen/let W3430
				     (shen/shen.<datatype-rule> V3428)
				     (shen/if
				      (shen/shen.parse-failure? W3430)
				      (shen/shen.parse-failure)
				      (shen/let W3431
						(shen/shen.<-out W3430)
						(shen/let W3432
							  (shen/shen.in->
							   W3430)
							  (shen/let
							   W3433
							   (shen/shen.<datatype-rules>
							    W3432)
							   (shen/if
							    (shen/shen.parse-failure?
							     W3433)
							    (shen/shen.parse-failure)
							    (shen/let
							     W3434
							     (shen/shen.<-out
							      W3433)
							     (shen/let
							      W3435
							      (shen/shen.in->
							       W3433)
							      (shen/shen.comb
							       W3435
							       (shen/append
								W3431
								W3434))))))))))
			   (shen/if (shen/shen.parse-failure? W3429)
				    (shen/let W3436 (shen/let W3437
							      (shen/<!>
							       V3428)
							      (shen/if
							       (shen/shen.parse-failure?
								W3437)
							       (shen/shen.parse-failure)
							       (shen/let
								W3438
								(shen/shen.<-out
								 W3437)
								(shen/let
								 W3439
								 (shen/shen.in->
								  W3437)
								 (shen/shen.comb
								  W3439
								  (shen/if
								   (shen/empty?
								    W3438)
								   nil
								   (shen/simple-error
								    (shen/cn
								     "datatype syntax error here:
 "
								     (shen/shen.app
								      W3438
								      "
 ..."
								      'shen.r)))))))))
					      (shen/if
					       (shen/shen.parse-failure?
						W3436)
					       (shen/shen.parse-failure)
					       W3436))
				    W3429)))

(defun shen/shen.<datatype-rule> (V3440)
  (ignore V3440)
  (shen/let W3441
	    (shen/let W3442 (shen/shen.<single> V3440)
		      (shen/if (shen/shen.parse-failure? W3442)
			       (shen/shen.parse-failure)
			       (shen/let W3443 (shen/shen.<-out W3442)
					 (shen/let W3444
						   (shen/shen.in->
						    W3442)
						   (shen/shen.comb
						    W3444 W3443)))))
	    (shen/if (shen/shen.parse-failure? W3441)
		     (shen/let W3445
			       (shen/let W3446
					 (shen/shen.<double> V3440)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3446)
					  (shen/shen.parse-failure)
					  (shen/let W3447
						    (shen/shen.<-out
						     W3446)
						    (shen/let W3448
							      (shen/shen.in->
							       W3446)
							      (shen/shen.comb
							       W3448
							       W3447)))))
			       (shen/if
				(shen/shen.parse-failure? W3445)
				(shen/shen.parse-failure) W3445))
		     W3441)))

(defun shen/shen.<single> (V3449)
  (ignore V3449)
  (shen/let W3450
	    (shen/let W3451 (shen/shen.<sides> V3449)
		      (shen/if (shen/shen.parse-failure? W3451)
			       (shen/shen.parse-failure)
			       (shen/let W3452 (shen/shen.<-out W3451)
					 (shen/let W3453
						   (shen/shen.in->
						    W3451)
						   (shen/let W3454
							     (shen/shen.<prems>
							      W3453)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3454)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3455
							       (shen/shen.<-out
								W3454)
							       (shen/let
								W3456
								(shen/shen.in->
								 W3454)
								(shen/let
								 W3457
								 (shen/shen.<sng>
								  W3456)
								 (shen/if
								  (shen/shen.parse-failure?
								   W3457)
								  (shen/shen.parse-failure)
								  (shen/let
								   W3458
								   (shen/shen.in->
								    W3457)
								   (shen/let
								    W3459
								    (shen/shen.<conc>
								     W3458)
								    (shen/if
								     (shen/shen.parse-failure?
								      W3459)
								     (shen/shen.parse-failure)
								     (shen/let
								      W3460
								      (shen/shen.<-out
								       W3459)
								      (shen/let
								       W3461
								       (shen/shen.in->
									W3459)
								       (shen/let
									W3462
									(shen/shen.<sc>
									 W3461)
									(shen/if
									 (shen/shen.parse-failure?
									  W3462)
									 (shen/shen.parse-failure)
									 (shen/let
									  W3463
									  (shen/shen.in->
									   W3462)
									  (shen/shen.comb
									   W3463
									   (list
									    (list
									     W3452
									     W3455
									     W3460)))))))))))))))))))))
	    (shen/if (shen/shen.parse-failure? W3450)
		     (shen/shen.parse-failure) W3450)))

(defun shen/shen.<double> (V3464)
  (ignore V3464)
  (shen/let W3465
	    (shen/let W3466 (shen/shen.<sides> V3464)
		      (shen/if (shen/shen.parse-failure? W3466)
			       (shen/shen.parse-failure)
			       (shen/let W3467 (shen/shen.<-out W3466)
					 (shen/let W3468
						   (shen/shen.in->
						    W3466)
						   (shen/let W3469
							     (shen/shen.<formulae>
							      W3468)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3469)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3470
							       (shen/shen.<-out
								W3469)
							       (shen/let
								W3471
								(shen/shen.in->
								 W3469)
								(shen/let
								 W3472
								 (shen/shen.<dbl>
								  W3471)
								 (shen/if
								  (shen/shen.parse-failure?
								   W3472)
								  (shen/shen.parse-failure)
								  (shen/let
								   W3473
								   (shen/shen.in->
								    W3472)
								   (shen/let
								    W3474
								    (shen/shen.<formula>
								     W3473)
								    (shen/if
								     (shen/shen.parse-failure?
								      W3474)
								     (shen/shen.parse-failure)
								     (shen/let
								      W3475
								      (shen/shen.<-out
								       W3474)
								      (shen/let
								       W3476
								       (shen/shen.in->
									W3474)
								       (shen/let
									W3477
									(shen/shen.<sc>
									 W3476)
									(shen/if
									 (shen/shen.parse-failure?
									  W3477)
									 (shen/shen.parse-failure)
									 (shen/let
									  W3478
									  (shen/shen.in->
									   W3477)
									  (shen/shen.comb
									   W3478
									   (shen/shen.lr-rule
									    W3467
									    W3470
									    (list
									     nil
									     W3475)))))))))))))))))))))
	    (shen/if (shen/shen.parse-failure? W3465)
		     (shen/shen.parse-failure) W3465)))

(defun shen/shen.<formulae> (V3479)
  (ignore V3479)
  (shen/let W3480
	    (shen/let W3481 (shen/shen.<formula> V3479)
		      (shen/if (shen/shen.parse-failure? W3481)
			       (shen/shen.parse-failure)
			       (shen/let W3482 (shen/shen.<-out W3481)
					 (shen/let W3483
						   (shen/shen.in->
						    W3481)
						   (shen/let W3484
							     (shen/shen.<sc>
							      W3483)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3484)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3485
							       (shen/shen.in->
								W3484)
							       (shen/let
								W3486
								(shen/shen.<formulae>
								 W3485)
								(shen/if
								 (shen/shen.parse-failure?
								  W3486)
								 (shen/shen.parse-failure)
								 (shen/let
								  W3487
								  (shen/shen.<-out
								   W3486)
								  (shen/let
								   W3488
								   (shen/shen.in->
								    W3486)
								   (shen/shen.comb
								    W3488
								    (append
								     (list
								      (list
								       nil
								       W3482))
								     W3487)))))))))))))
	    (shen/if (shen/shen.parse-failure? W3480)
		     (shen/let W3489
			       (shen/let W3490
					 (shen/shen.<formula> V3479)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3490)
					  (shen/shen.parse-failure)
					  (shen/let W3491
						    (shen/shen.<-out
						     W3490)
						    (shen/let W3492
							      (shen/shen.in->
							       W3490)
							      (shen/let
							       W3493
							       (shen/shen.<sc>
								W3492)
							       (shen/if
								(shen/shen.parse-failure?
								 W3493)
								(shen/shen.parse-failure)
								(shen/let
								 W3494
								 (shen/shen.in->
								  W3493)
								 (shen/shen.comb
								  W3494
								  (list
								   (list
								    nil
								    W3491))))))))))
			       (shen/if
				(shen/shen.parse-failure? W3489)
				(shen/shen.parse-failure) W3489))
		     W3480)))

(defun shen/shen.<conc> (V3495)
  (ignore V3495)
  (shen/let W3496
	    (shen/let W3497 (shen/shen.<ass> V3495)
		      (shen/if (shen/shen.parse-failure? W3497)
			       (shen/shen.parse-failure)
			       (shen/let W3498 (shen/shen.<-out W3497)
					 (shen/let W3499
						   (shen/shen.in->
						    W3497)
						   (shen/if
						    (shen/shen.hds=?
						     W3499 '>>)
						    (shen/let W3500
							      (shen/tail
							       W3499)
							      (shen/let
							       W3501
							       (shen/shen.<formula>
								W3500)
							       (shen/if
								(shen/shen.parse-failure?
								 W3501)
								(shen/shen.parse-failure)
								(shen/let
								 W3502
								 (shen/shen.<-out
								  W3501)
								 (shen/let
								  W3503
								  (shen/shen.in->
								   W3501)
								  (shen/shen.comb
								   W3503
								   (list
								    W3498
								    W3502)))))))
						    (shen/shen.parse-failure))))))
	    (shen/if (shen/shen.parse-failure? W3496)
		     (shen/let W3504
			       (shen/let W3505
					 (shen/shen.<formula> V3495)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3505)
					  (shen/shen.parse-failure)
					  (shen/let W3506
						    (shen/shen.<-out
						     W3505)
						    (shen/let W3507
							      (shen/shen.in->
							       W3505)
							      (shen/shen.comb
							       W3507
							       (list
								nil
								W3506))))))
			       (shen/if
				(shen/shen.parse-failure? W3504)
				(shen/shen.parse-failure) W3504))
		     W3496)))

(defun shen/shen.<prems> (V3508)
  (ignore V3508)
  (shen/let W3509
	    (shen/let W3510 (shen/shen.<prem> V3508)
		      (shen/if (shen/shen.parse-failure? W3510)
			       (shen/shen.parse-failure)
			       (shen/let W3511 (shen/shen.<-out W3510)
					 (shen/let W3512
						   (shen/shen.in->
						    W3510)
						   (shen/let W3513
							     (shen/shen.<sc>
							      W3512)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3513)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3514
							       (shen/shen.in->
								W3513)
							       (shen/let
								W3515
								(shen/shen.<prems>
								 W3514)
								(shen/if
								 (shen/shen.parse-failure?
								  W3515)
								 (shen/shen.parse-failure)
								 (shen/let
								  W3516
								  (shen/shen.<-out
								   W3515)
								  (shen/let
								   W3517
								   (shen/shen.in->
								    W3515)
								   (shen/shen.comb
								    W3517
								    (append
								     (list
								      W3511)
								     W3516)))))))))))))
	    (shen/if (shen/shen.parse-failure? W3509)
		     (shen/let W3518
			       (shen/let W3519 (shen/<e> V3508)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3519)
					  (shen/shen.parse-failure)
					  (shen/let W3520
						    (shen/shen.in->
						     W3519)
						    (shen/shen.comb
						     W3520 nil))))
			       (shen/if
				(shen/shen.parse-failure? W3518)
				(shen/shen.parse-failure) W3518))
		     W3509)))

(defun shen/shen.<prem> (V3521)
  (ignore V3521)
  (shen/let W3522
	    (shen/if (shen/shen.hds=? V3521 '!)
		     (shen/let W3523 (shen/tail V3521)
			       (shen/shen.comb W3523 '!))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3522)
		     (shen/let W3524
			       (shen/let W3525 (shen/shen.<ass> V3521)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3525)
					  (shen/shen.parse-failure)
					  (shen/let W3526
						    (shen/shen.<-out
						     W3525)
						    (shen/let W3527
							      (shen/shen.in->
							       W3525)
							      (shen/if
							       (shen/shen.hds=?
								W3527
								'>>)
							       (shen/let
								W3528
								(shen/tail
								 W3527)
								(shen/let
								 W3529
								 (shen/shen.<formula>
								  W3528)
								 (shen/if
								  (shen/shen.parse-failure?
								   W3529)
								  (shen/shen.parse-failure)
								  (shen/let
								   W3530
								   (shen/shen.<-out
								    W3529)
								   (shen/let
								    W3531
								    (shen/shen.in->
								     W3529)
								    (shen/shen.comb
								     W3531
								     (list
								      W3526
								      W3530)))))))
							       (shen/shen.parse-failure))))))
			       (shen/if
				(shen/shen.parse-failure? W3524)
				(shen/let W3532
					  (shen/let W3533
						    (shen/shen.<formula>
						     V3521)
						    (shen/if
						     (shen/shen.parse-failure?
						      W3533)
						     (shen/shen.parse-failure)
						     (shen/let W3534
							       (shen/shen.<-out
								W3533)
							       (shen/let
								W3535
								(shen/shen.in->
								 W3533)
								(shen/shen.comb
								 W3535
								 (list
								  nil
								  W3534))))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W3532)
					   (shen/shen.parse-failure)
					   W3532))
				W3524))
		     W3522)))

(defun shen/shen.<ass> (V3536)
  (ignore V3536)
  (shen/let W3537
	    (shen/let W3538 (shen/shen.<formula> V3536)
		      (shen/if (shen/shen.parse-failure? W3538)
			       (shen/shen.parse-failure)
			       (shen/let W3539 (shen/shen.<-out W3538)
					 (shen/let W3540
						   (shen/shen.in->
						    W3538)
						   (shen/let W3541
							     (shen/shen.<iscomma>
							      W3540)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3541)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3542
							       (shen/shen.in->
								W3541)
							       (shen/let
								W3543
								(shen/shen.<ass>
								 W3542)
								(shen/if
								 (shen/shen.parse-failure?
								  W3543)
								 (shen/shen.parse-failure)
								 (shen/let
								  W3544
								  (shen/shen.<-out
								   W3543)
								  (shen/let
								   W3545
								   (shen/shen.in->
								    W3543)
								   (shen/shen.comb
								    W3545
								    (append
								     (list
								      W3539)
								     W3544)))))))))))))
	    (shen/if (shen/shen.parse-failure? W3537)
		     (shen/let W3546
			       (shen/let W3547
					 (shen/shen.<formula> V3536)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3547)
					  (shen/shen.parse-failure)
					  (shen/let W3548
						    (shen/shen.<-out
						     W3547)
						    (shen/let W3549
							      (shen/shen.in->
							       W3547)
							      (shen/shen.comb
							       W3549
							       (list
								W3548))))))
			       (shen/if
				(shen/shen.parse-failure? W3546)
				(shen/let W3550
					  (shen/let W3551
						    (shen/<e> V3536)
						    (shen/if
						     (shen/shen.parse-failure?
						      W3551)
						     (shen/shen.parse-failure)
						     (shen/let W3552
							       (shen/shen.in->
								W3551)
							       (shen/shen.comb
								W3552
								nil))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W3550)
					   (shen/shen.parse-failure)
					   W3550))
				W3546))
		     W3537)))

(defun shen/shen.<iscomma> (V3553)
  (ignore V3553)
  (shen/let W3554
	    (shen/if (shen/cons? V3553)
		     (shen/let W3555 (shen/head V3553)
			       (shen/let W3556 (shen/tail V3553)
					 (shen/if
					  (shen/= W3555
						  (shen/intern ","))
					  (shen/shen.comb W3556
							  'shen.skip)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3554)
		     (shen/shen.parse-failure) W3554)))

(defun shen/shen.<formula> (V3557)
  (ignore V3557)
  (shen/let W3558
	    (shen/let W3559 (shen/shen.<expr> V3557)
		      (shen/if (shen/shen.parse-failure? W3559)
			       (shen/shen.parse-failure)
			       (shen/let W3560 (shen/shen.<-out W3559)
					 (shen/let W3561
						   (shen/shen.in->
						    W3559)
						   (shen/let W3562
							     (shen/shen.<iscolon>
							      W3561)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3562)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3563
							       (shen/shen.in->
								W3562)
							       (shen/let
								W3564
								(shen/shen.<type>
								 W3563)
								(shen/if
								 (shen/shen.parse-failure?
								  W3564)
								 (shen/shen.parse-failure)
								 (shen/let
								  W3565
								  (shen/shen.<-out
								   W3564)
								  (shen/let
								   W3566
								   (shen/shen.in->
								    W3564)
								   (shen/shen.comb
								    W3566
								    (list
								     (shen/shen.curry
								      W3560)
								     (shen/intern
								      ":")
								     (shen/shen.rectify-type
								      W3565))))))))))))))
	    (shen/if (shen/shen.parse-failure? W3558)
		     (shen/let W3567
			       (shen/let W3568
					 (shen/shen.<expr> V3557)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3568)
					  (shen/shen.parse-failure)
					  (shen/let W3569
						    (shen/shen.<-out
						     W3568)
						    (shen/let W3570
							      (shen/shen.in->
							       W3568)
							      (shen/shen.comb
							       W3570
							       W3569)))))
			       (shen/if
				(shen/shen.parse-failure? W3567)
				(shen/shen.parse-failure) W3567))
		     W3558)))

(defun shen/shen.<iscolon> (V3571)
  (ignore V3571)
  (shen/let W3572
	    (shen/if (shen/cons? V3571)
		     (shen/let W3573 (shen/head V3571)
			       (shen/let W3574 (shen/tail V3571)
					 (shen/if
					  (shen/= W3573
						  (shen/intern ":"))
					  (shen/shen.comb W3574
							  'shen.skip)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3572)
		     (shen/shen.parse-failure) W3572)))

(defun shen/shen.<sides> (V3575)
  (ignore V3575)
  (shen/let W3576
	    (shen/let W3577 (shen/shen.<side> V3575)
		      (shen/if (shen/shen.parse-failure? W3577)
			       (shen/shen.parse-failure)
			       (shen/let W3578 (shen/shen.<-out W3577)
					 (shen/let W3579
						   (shen/shen.in->
						    W3577)
						   (shen/let W3580
							     (shen/shen.<sides>
							      W3579)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3580)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3581
							       (shen/shen.<-out
								W3580)
							       (shen/let
								W3582
								(shen/shen.in->
								 W3580)
								(shen/shen.comb
								 W3582
								 (append
								  (list
								   W3578)
								  W3581))))))))))
	    (shen/if (shen/shen.parse-failure? W3576)
		     (shen/let W3583
			       (shen/let W3584 (shen/<e> V3575)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3584)
					  (shen/shen.parse-failure)
					  (shen/let W3585
						    (shen/shen.in->
						     W3584)
						    (shen/shen.comb
						     W3585 nil))))
			       (shen/if
				(shen/shen.parse-failure? W3583)
				(shen/shen.parse-failure) W3583))
		     W3576)))

(defun shen/shen.<side> (V3586)
  (ignore V3586)
  (shen/let W3587
	    (shen/if (shen/shen.hds=? V3586 'if)
		     (shen/let W3588 (shen/tail V3586)
			       (shen/if (shen/cons? W3588)
					(shen/let W3589
						  (shen/head W3588)
						  (shen/let W3590
							    (shen/tail
							     W3588)
							    (shen/shen.comb
							     W3590
							     (list 'if
								   W3589))))
					(shen/shen.parse-failure)))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3587)
		     (shen/let W3591
			       (shen/if (shen/shen.hds=? V3586 'let)
					(shen/let W3592
						  (shen/tail V3586)
						  (shen/if
						   (shen/cons? W3592)
						   (shen/let W3593
							     (shen/head
							      W3592)
							     (shen/let
							      W3594
							      (shen/tail
							       W3592)
							      (shen/if
							       (shen/cons?
								W3594)
							       (shen/let
								W3595
								(shen/head
								 W3594)
								(shen/let
								 W3596
								 (shen/tail
								  W3594)
								 (shen/shen.comb
								  W3596
								  (list
								   'let
								   W3593
								   W3595))))
							       (shen/shen.parse-failure))))
						   (shen/shen.parse-failure)))
					(shen/shen.parse-failure))
			       (shen/if
				(shen/shen.parse-failure? W3591)
				(shen/let W3597
					  (shen/if
					   (shen/shen.hds=? V3586
							    'ctxt)
					   (shen/let W3598
						     (shen/tail V3586)
						     (shen/if
						      (shen/cons?
						       W3598)
						      (shen/let W3599
								(shen/head
								 W3598)
								(shen/let
								 W3600
								 (shen/tail
								  W3598)
								 (shen/if
								  (shen/variable?
								   W3599)
								  (shen/shen.comb
								   W3600
								   (list
								    'ctxt
								    W3599))
								  (shen/shen.parse-failure))))
						      (shen/shen.parse-failure)))
					   (shen/shen.parse-failure))
					  (shen/if
					   (shen/shen.parse-failure?
					    W3597)
					   (shen/let W3601
						     (shen/if
						      (shen/shen.hds=?
						       V3586 'sqts)
						      (shen/let W3602
								(shen/tail
								 V3586)
								(shen/if
								 (shen/cons?
								  W3602)
								 (shen/let
								  W3603
								  (shen/head
								   W3602)
								  (shen/let
								   W3604
								   (shen/tail
								    W3602)
								   (shen/if
								    (shen/variable?
								     W3603)
								    (shen/shen.comb
								     W3604
								     (list
								      'sqts
								      W3603))
								    (shen/shen.parse-failure))))
								 (shen/shen.parse-failure)))
						      (shen/shen.parse-failure))
						     (shen/if
						      (shen/shen.parse-failure?
						       W3601)
						      (shen/shen.parse-failure)
						      W3601))
					   W3597))
				W3591))
		     W3587)))

(defun shen/shen.lr-rule (V3611 V3612 V3613)
  (ignore V3611 V3612 V3613)
  (shen/cond
   ((shen/and (shen/cons? V3613)
	      (shen/and
	       (shen/internal/predicate->shen (null (shen/hd V3613)))
	       (shen/and (shen/cons? (nthcdr 1 V3613))
			 (shen/internal/predicate->shen
			  (null (nthcdr 2 V3613))))))
    (shen/let W3614 (shen/gensym 'P)
	      (shen/let W3615 (list (nthcdr 1 V3613) W3614)
			(shen/let W3616
				  (list
				   (shen/shen.coll-formulae V3612)
				   W3614)
				  (shen/let W3617
					    (list V3611 (list W3616)
						  W3615)
					    (shen/let W3618
						      (list V3611
							    V3612
							    V3613)
						      (list W3618
							    W3617)))))))
   (shen/true
    (shen/simple-error "implementation error in shen.lr-rule"))))

(defun shen/shen.coll-formulae (V3621)
  (ignore V3621)
  (shen/cond ((shen/internal/predicate->shen (null V3621)) nil)
	     ((shen/and (shen/cons? V3621)
			(shen/and (shen/cons? (shen/hd V3621))
				  (shen/and
				   (shen/internal/predicate->shen
				    (null (shen/hd (shen/hd V3621))))
				   (shen/and
				    (shen/cons?
				     (nthcdr 1 (shen/hd V3621)))
				    (shen/internal/predicate->shen
				     (null (nthcdr 2 (shen/hd V3621))))))))
	      (append (list (shen/hd (nthcdr 1 (shen/hd V3621))))
		      (shen/shen.coll-formulae (nthcdr 1 V3621))))
	     (shen/true
	      (shen/simple-error
	       "implementation error in shen.coll-formulae"))))

(defun shen/shen.<expr> (V3622)
  (ignore V3622)
  (shen/let W3623
	    (shen/if (shen/cons? V3622)
		     (shen/let W3624 (shen/head V3622)
			       (shen/let W3625 (shen/tail V3622)
					 (shen/if
					  (shen/not
					   (shen/shen.key-in-sequent-calculus?
					    W3624))
					  (shen/shen.comb W3625
							  (shen/macroexpand
							   W3624))
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3623)
		     (shen/shen.parse-failure) W3623)))

(defun shen/shen.key-in-sequent-calculus? (V3626)
  (ignore V3626)
  (shen/or
   (shen/element? V3626
		  (list '>> (shen/intern ";") (shen/intern ",")
			(shen/intern ":") '<--))
   (shen/or (shen/shen.sng? V3626) (shen/shen.dbl? V3626))))

(defun shen/shen.<type> (V3627)
  (ignore V3627)
  (shen/let W3628
	    (shen/let W3629 (shen/shen.<expr> V3627)
		      (shen/if (shen/shen.parse-failure? W3629)
			       (shen/shen.parse-failure)
			       (shen/let W3630 (shen/shen.<-out W3629)
					 (shen/let W3631
						   (shen/shen.in->
						    W3629)
						   (shen/shen.comb
						    W3631 W3630)))))
	    (shen/if (shen/shen.parse-failure? W3628)
		     (shen/shen.parse-failure) W3628)))

(defun shen/shen.<dbl> (V3632)
  (ignore V3632)
  (shen/let W3633
	    (shen/if (shen/cons? V3632)
		     (shen/let W3634 (shen/head V3632)
			       (shen/let W3635 (shen/tail V3632)
					 (shen/if
					  (shen/shen.dbl? W3634)
					  (shen/shen.comb W3635 W3634)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3633)
		     (shen/shen.parse-failure) W3633)))

(defun shen/shen.<sng> (V3636)
  (ignore V3636)
  (shen/let W3637
	    (shen/if (shen/cons? V3636)
		     (shen/let W3638 (shen/head V3636)
			       (shen/let W3639 (shen/tail V3636)
					 (shen/if
					  (shen/shen.sng? W3638)
					  (shen/shen.comb W3639 W3638)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3637)
		     (shen/shen.parse-failure) W3637)))

(defun shen/shen.sng? (V3640)
  (ignore V3640)
  (shen/and (shen/symbol? V3640) (shen/shen.sng-h? (shen/str V3640))))

(defun shen/shen.sng-h? (V3643)
  (ignore V3643)
  (cl-flet
      ((tail-trampoline (V3643) (ignore V3643)
	 (shen/cond ((shen/= "___" V3643) 'true)
		    ((shen/and (shen/shen.+string? V3643)
			       (shen/= "_" (shen/hdstr V3643)))
		     (vector (list (shen/tlstr V3643))))
		    (shen/true 'false))))
    (let ((result (funcall #'tail-trampoline V3643)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.dbl? (V3644)
  (ignore V3644)
  (shen/and (shen/symbol? V3644) (shen/shen.dbl-h? (shen/str V3644))))

(defun shen/shen.dbl-h? (V3647)
  (ignore V3647)
  (cl-flet
      ((tail-trampoline (V3647) (ignore V3647)
	 (shen/cond ((shen/= "===" V3647) 'true)
		    ((shen/and (shen/shen.+string? V3647)
			       (shen/= "=" (shen/hdstr V3647)))
		     (vector (list (shen/tlstr V3647))))
		    (shen/true 'false))))
    (let ((result (funcall #'tail-trampoline V3647)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.rules->prolog (V3648 V3649)
  (ignore V3648 V3649)
  (shen/let W3650
	    (shen/mapcan
	     (shen/lambda Z3651 (shen/shen.rule->clause Z3651)) V3649)
	    (shen/let W3652 (append (list 'defprolog V3648) W3650)
		      (shen/eval W3652))))

(defun shen/shen.rule->clause (V3653)
  (ignore V3653)
  (shen/cond
   ((shen/and (shen/cons? V3653)
	      (shen/and (shen/cons? (nthcdr 1 V3653))
			(shen/and (shen/cons? (nthcdr 2 V3653))
				  (shen/and
				   (shen/cons?
				    (shen/hd (nthcdr 2 V3653)))
				   (shen/and
				    (shen/cons?
				     (nthcdr 1
					     (shen/hd (nthcdr 2 V3653))))
				    (shen/and
				     (shen/internal/predicate->shen
				      (null
				       (nthcdr 2
					       (shen/hd
						(nthcdr 2 V3653)))))
				     (shen/internal/predicate->shen
				      (null (nthcdr 3 V3653)))))))))
    (shen/let W3654
	      (shen/shen.extract-vars
	       (shen/hd (nthcdr 1 (shen/hd (nthcdr 2 V3653)))))
	      (shen/append
	       (shen/shen.rule->head
		(shen/hd (nthcdr 1 (shen/hd (nthcdr 2 V3653)))))
	       (shen/append (list '<--)
			    (shen/shen.rule->body W3654 'Assumptions
						  (shen/hd V3653)
						  (shen/hd
						   (nthcdr 1 V3653))
						  (shen/hd
						   (shen/hd
						    (nthcdr 2 V3653))))))))
   (shen/true (shen/shen.f-error 'shen.rule->clause))))

(defun shen/shen.rule->head (V3655)
  (ignore V3655) (list (shen/shen.macro-@ch V3655) 'Assumptions))

(defun shen/shen.macro-@ch (V3656)
  (ignore V3656) (list 'shen.@ch V3656))

(defun shen/shen.macro-@c (V3657)
  (ignore V3657) (list 'shen.@c V3657))

(defun shen/shen.rule->body (V3658 V3659 V3660 V3661 V3662)
  (ignore V3658 V3659 V3660 V3661 V3662)
  (shen/cond
   ((shen/internal/predicate->shen (null V3662))
    (shen/shen.side-conditions->goals nil V3658 V3659 V3660 V3661))
   ((shen/and (shen/internal/predicate->shen (null V3661))
	      (shen/and (shen/cons? V3662)
			(shen/internal/predicate->shen
			 (null (nthcdr 1 V3662)))))
    (shen/let W3663
	      (shen/shen.passive-variables (shen/hd V3662) V3658)
	      (shen/let W3664
			(shen/shen.remove-bystanders V3658
						     (shen/hd V3662))
			(append
			 (list
			  (shen/shen.specialise-member (shen/hd V3662)
						       V3659 W3664
						       W3663))
			 (shen/shen.side-conditions->goals nil V3658
							   V3659 V3660
							   nil)))))
   ((shen/cons? V3662)
    (shen/let W3665 (shen/gensym 'NewAssumptions)
	      (shen/let W3666
			(shen/shen.passive-variables (shen/hd V3662)
						     V3658)
			(shen/let W3667
				  (shen/shen.remove-bystanders V3658
							       (shen/hd
								V3662))
				  (append
				   (list
				    (shen/shen.specialise-consume
				     (shen/hd V3662) V3659 W3667 W3666
				     W3665))
				   (shen/shen.rule->body
				    (shen/append V3658 W3666) W3665
				    V3660 V3661 (nthcdr 1 V3662)))))))
   (shen/true (shen/shen.f-error 'shen.rule->body))))

(defun shen/shen.specialise-member (V3668 V3669 V3670 V3671)
  (ignore V3668 V3669 V3670 V3671)
  (shen/let W3672 (shen/gensym 'shen.member)
	    (shen/let W3673
		      (shen/shen.member-clause W3672 V3668 V3670 V3671)
		      (append (list W3672 V3669)
			      (shen/append V3670 V3671)))))

(defun shen/shen.remove-bystanders (V3676 V3677)
  (ignore V3676 V3677)
  (cl-flet
      ((tail-trampoline (V3676 V3677) (ignore V3676 V3677)
	 (shen/cond ((shen/internal/predicate->shen (null V3676)) nil)
		    ((shen/and (shen/cons? V3676)
			       (shen/shen.occurs-check?
				(shen/hd V3676) V3677))
		     (append (list (shen/hd V3676))
			     (shen/shen.remove-bystanders
			      (nthcdr 1 V3676) V3677)))
		    ((shen/cons? V3676)
		     (vector (list (nthcdr 1 V3676) V3677)))
		    (shen/true
		     (shen/shen.f-error 'shen.remove-bystanders)))))
    (let ((result (funcall #'tail-trampoline V3676 V3677)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.member-clause (V3678 V3679 V3680 V3681)
  (ignore V3678 V3679 V3680 V3681)
  (shen/let W3682 (shen/shen.nvars (shen/length V3681))
	    (shen/let W3683
		      (shen/append
		       (list
			(list '-
			      (list 'cons (shen/shen.macro-@ch V3679)
				    '_)))
		       (shen/append V3680
				    (shen/append W3682
						 (shen/append
						  (list '<--)
						  (shen/append
						   (shen/shen.passive-bind
						    V3681 W3682)
						   (list
						    (shen/intern ";")))))))
		      (shen/let W3684
				(shen/let W3685
					  (shen/gensym 'Hypotheses)
					  (shen/let W3686
						    (shen/append V3680
								 V3681)
						    (shen/let W3687
							      (shen/append
							       (list
								(list
								 '-
								 (list
								  'cons
								  '_
								  W3685)))
							       W3686)
							      (shen/let
							       W3688
							       (list
								(append
								 (list
								  V3678
								  W3685)
								 W3686))
							       (shen/append
								W3687
								(shen/append
								 (list
								  '<--)
								 (shen/append
								  W3688
								  (list
								   (shen/intern
								    ";")))))))))
				(shen/let W3689
					  (append
					   (list 'defprolog V3678)
					   (shen/append W3683 W3684))
					  (shen/eval W3689))))))

(defun shen/shen.nvars (V3690)
  (ignore V3690)
  (shen/cond ((shen/= 0 V3690) nil)
	     (shen/true
	      (append (list (shen/gensym 'NewV))
		      (shen/shen.nvars (shen/- V3690 1))))))

(defun shen/shen.passive-bind (V3691 V3692)
  (ignore V3691 V3692)
  (shen/cond
   ((shen/and (shen/internal/predicate->shen (null V3691))
	      (shen/internal/predicate->shen (null V3692)))
    nil)
   ((shen/and (shen/cons? V3691) (shen/cons? V3692))
    (append (list (list 'bind (shen/hd V3692) (shen/hd V3691)))
	    (shen/shen.passive-bind (nthcdr 1 V3691) (nthcdr 1 V3692))))
   (shen/true (shen/shen.f-error 'shen.passive-bind))))

(defun shen/shen.specialise-consume (V3693 V3694 V3695 V3696 V3697)
  (ignore V3693 V3694 V3695 V3696 V3697)
  (shen/let W3698 (shen/gensym 'shen.consume)
	    (shen/let W3699
		      (shen/shen.consume-clause W3698 V3693 V3695
						V3696 V3697)
		      (append (list W3698 V3694 V3697)
			      (shen/append V3695 V3696)))))

(defun shen/shen.consume-clause (V3700 V3701 V3702 V3703 V3704)
  (ignore V3700 V3701 V3702 V3703 V3704)
  (shen/let W3705 (shen/shen.nvars (shen/length V3703))
	    (shen/let W3706 (shen/gensym 'Assumption)
		      (shen/let W3707
				(append
				 (list
				  (list '-
					(list 'cons
					      (shen/shen.macro-@ch
					       V3701)
					      W3706))
				  V3704)
				 (shen/append V3702
					      (shen/append W3705
							   (shen/append
							    (list '<--)
							    (shen/append
							     (shen/shen.passive-bind
							      V3703
							      W3705)
							     (list
							      (list
							       'bind
							       V3704
							       W3706)
							      (shen/intern
							       ";")))))))
				(shen/let W3708
					  (shen/let W3709
						    (shen/gensym
						     'Hypotheses)
						    (shen/let W3710
							      (shen/append
							       V3702
							       V3703)
							      (shen/let
							       W3711
							       (shen/gensym
								'Assumptions)
							       (shen/let
								W3712
								(append
								 (list
								  (list
								   '-
								   (list
								    'cons
								    W3706
								    W3709))
								  (list
								   'cons
								   W3711
								   V3704))
								 W3710)
								(shen/let
								 W3713
								 (list
								  (list
								   'bind
								   W3711
								   W3706)
								  (append
								   (list
								    V3700
								    W3709
								    V3704)
								   W3710))
								 (shen/append
								  W3712
								  (shen/append
								   (list
								    '<--)
								   (shen/append
								    W3713
								    (list
								     (shen/intern
								      ";"))))))))))
					  (shen/let W3714
						    (append
						     (list 'defprolog
							   V3700)
						     (shen/append
						      W3707 W3708))
						    (shen/eval W3714)))))))

(defun shen/shen.passive-variables (V3715 V3716)
  (ignore V3715 V3716)
  (shen/difference (shen/shen.extract-vars V3715) V3716))

(defun shen/shen.side-conditions->goals
    (V3721 V3722 V3723 V3724 V3725)
  (ignore V3721 V3722 V3723 V3724 V3725)
  (cl-flet
      ((tail-trampoline (V3721 V3722 V3723 V3724 V3725)
	 (ignore V3721 V3722 V3723 V3724 V3725)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V3724))
	   (shen/shen.premises->goals V3721 V3723 V3725))
	  ((shen/and (shen/cons? V3724)
		     (shen/and (shen/cons? (shen/hd V3724))
			       (shen/and
				(shen/= 'if (shen/hd (shen/hd V3724)))
				(shen/and
				 (shen/cons?
				  (nthcdr 1 (shen/hd V3724)))
				 (shen/internal/predicate->shen
				  (null (nthcdr 2 (shen/hd V3724))))))))
	   (append
	    (list (append (list 'when) (nthcdr 1 (shen/hd V3724))))
	    (shen/shen.side-conditions->goals V3721 V3722 V3723
					      (nthcdr 1 V3724) V3725)))
	  ((shen/and (shen/cons? V3724)
		     (shen/and (shen/cons? (shen/hd V3724))
			       (shen/and
				(shen/= 'let (shen/hd (shen/hd V3724)))
				(shen/and
				 (shen/cons?
				  (nthcdr 1 (shen/hd V3724)))
				 (shen/and
				  (shen/cons?
				   (nthcdr 2 (shen/hd V3724)))
				  (shen/internal/predicate->shen
				   (null (nthcdr 3 (shen/hd V3724)))))))))
	   (shen/if
	    (shen/element? (shen/hd (nthcdr 1 (shen/hd V3724))) V3722)
	    (append
	     (list (append (list 'is!) (nthcdr 1 (shen/hd V3724))))
	     (shen/shen.side-conditions->goals V3721 V3722 V3723
					       (nthcdr 1 V3724) V3725))
	    (append
	     (list (append (list 'bind) (nthcdr 1 (shen/hd V3724))))
	     (shen/shen.side-conditions->goals V3721
					       (append
						(list
						 (shen/hd
						  (nthcdr 1
							  (shen/hd
							   V3724))))
						V3722)
					       V3723 (nthcdr 1 V3724)
					       V3725))))
	  ((shen/and (shen/cons? V3724)
		     (shen/and (shen/cons? (shen/hd V3724))
			       (shen/and
				(shen/= 'ctxt
					(shen/hd (shen/hd V3724)))
				(shen/and
				 (shen/cons?
				  (nthcdr 1 (shen/hd V3724)))
				 (shen/internal/predicate->shen
				  (null (nthcdr 2 (shen/hd V3724))))))))
	   (shen/if
	    (shen/element? (shen/hd (nthcdr 1 (shen/hd V3724))) V3722)
	    (vector
	     (list
	      (append (list (shen/hd (nthcdr 1 (shen/hd V3724))))
		      V3721)
	      V3722 V3723 (nthcdr 1 V3724) V3725))
	    (append
	     (list
	      (list 'bind (shen/hd (nthcdr 1 (shen/hd V3724))) V3723))
	     (shen/shen.side-conditions->goals
	      (append (list (shen/hd (nthcdr 1 (shen/hd V3724))))
		      V3721)
	      (append (list (shen/hd (nthcdr 1 (shen/hd V3724))))
		      V3722)
	      (shen/hd (nthcdr 1 (shen/hd V3724))) (nthcdr 1 V3724)
	      V3725))))
	  ((shen/and (shen/cons? V3724)
		     (shen/and (shen/cons? (shen/hd V3724))
			       (shen/and
				(shen/= 'sqts
					(shen/hd (shen/hd V3724)))
				(shen/and
				 (shen/cons?
				  (nthcdr 1 (shen/hd V3724)))
				 (shen/internal/predicate->shen
				  (null (nthcdr 2 (shen/hd V3724))))))))
	   (vector (list V3721 V3722 V3723 (nthcdr 1 V3724) V3725)))
	  (shen/true (shen/shen.f-error 'shen.side-conditions->goals)))))
    (let
	((result
	  (funcall #'tail-trampoline V3721 V3722 V3723 V3724 V3725)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.premises->goals (V3730 V3731 V3732)
  (ignore V3730 V3731 V3732)
  (shen/cond
   ((shen/internal/predicate->shen (null V3732))
    (list (shen/intern ";")))
   ((shen/and (shen/cons? V3732) (shen/= '! (shen/hd V3732)))
    (append (list '!)
	    (shen/shen.premises->goals V3730 V3731 (nthcdr 1 V3732))))
   ((shen/and (shen/cons? V3732) (shen/= 'fail (shen/hd V3732)))
    (append (list (list 'when 'false))
	    (shen/shen.premises->goals V3730 V3731 (nthcdr 1 V3732))))
   ((shen/and (shen/cons? V3732)
	      (shen/and (shen/cons? (shen/hd V3732))
			(shen/and
			 (shen/cons? (nthcdr 1 (shen/hd V3732)))
			 (shen/internal/predicate->shen
			  (null (nthcdr 2 (shen/hd V3732)))))))
    (append
     (list
      (list 'shen.system-S
	    (shen/shen.macro-@c (shen/hd (nthcdr 1 (shen/hd V3732))))
	    (shen/shen.construct-context V3730
					 (shen/hd (shen/hd V3732))
					 V3731)))
     (shen/shen.premises->goals V3730 V3731 (nthcdr 1 V3732))))
   (shen/true (shen/shen.f-error 'shen.premises->goals))))

(defun shen/shen.construct-context (V3736 V3737 V3738)
  (ignore V3736 V3737 V3738)
  (shen/cond ((shen/internal/predicate->shen (null V3737)) V3738)
	     ((shen/and (shen/cons? V3737)
			(shen/and
			 (shen/internal/predicate->shen
			  (null (nthcdr 1 V3737)))
			 (shen/element? (shen/hd V3737) V3736)))
	      (shen/hd V3737))
	     ((shen/cons? V3737)
	      (list 'cons (shen/shen.macro-@c (shen/hd V3737))
		    (shen/shen.construct-context V3736
						 (nthcdr 1 V3737)
						 V3738)))
	     (shen/true (shen/shen.f-error 'shen.construct-context))))

(defun shen/preclude (V3739)
  (ignore V3739)
  (shen/let W3740
	    (shen/map
	     (shen/lambda Z3741 (shen/shen.intern-type Z3741)) V3739)
	    (shen/let W3742 (shen/value 'shen.*datatypes*)
		      (shen/let W3743
				(shen/shen.remove-datatypes W3740
							    W3742)
				(shen/let W3744
					  (shen/set 'shen.*datatypes*
						    W3743)
					  (shen/shen.show-datatypes
					   W3744))))))

(defun shen/shen.remove-datatypes (V3749 V3750)
  (ignore V3749 V3750)
  (cl-flet
      ((tail-trampoline (V3749 V3750) (ignore V3749 V3750)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V3749)) V3750)
	  ((shen/cons? V3749)
	   (vector
	    (list (nthcdr 1 V3749)
		  (shen/shen.unassoc (shen/hd V3749) V3750))))
	  (shen/true
	   (shen/simple-error
	    "implementation error in shen.remove-datatypes")))))
    (let ((result (funcall #'tail-trampoline V3749 V3750)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.show-datatypes (V3751)
  (ignore V3751) (shen/map (shen/lambda Z3752 (shen/hd Z3752)) V3751))

(defun shen/include (V3753)
  (ignore V3753)
  (shen/let W3754
	    (shen/map
	     (shen/lambda Z3755 (shen/shen.intern-type Z3755)) V3753)
	    (shen/let W3756
		      (shen/map
		       (shen/lambda Z3757
				    (shen/shen.remember-datatype Z3757
								 (shen/fn
								  Z3757)))
		       W3754)
		      (shen/let W3758 (shen/value 'shen.*datatypes*)
				(shen/shen.show-datatypes W3758)))))

(defun shen/preclude-all-but (V3759)
  (ignore V3759)
  (shen/let W3760 (shen/set 'shen.*datatypes* nil)
	    (shen/let W3761
		      (shen/map
		       (shen/lambda Z3762
				    (shen/shen.intern-type Z3762))
		       V3759)
		      (shen/let W3763
				(shen/map
				 (shen/lambda Z3764
					      (shen/shen.remember-datatype
					       Z3764 (shen/fn Z3764)))
				 W3761)
				(shen/shen.show-datatypes
				 (shen/value 'shen.*datatypes*))))))

(defun shen/include-all-but (V3765)
  (ignore V3765)
  (shen/let W3766
	    (shen/map
	     (shen/lambda Z3767 (shen/shen.intern-type Z3767)) V3765)
	    (shen/let W3768 (shen/value 'shen.*alldatatypes*)
		      (shen/let W3769
				(shen/set 'shen.*datatypes*
					  (shen/shen.remove-datatypes
					   W3766 W3768))
				(shen/shen.show-datatypes W3769)))))

(defun shen/compile (V112 V113)
  (ignore V112 V113) (shen/let W114
			       (shen/internal/apply-higher-order-function
				V112 (list V113))
			       (shen/if
				(shen/shen.parse-failure? W114)
				(shen/simple-error "parse failure
")
				(shen/if
				 (shen/shen.partial-parse-failure?
				  W114)
				 (shen/do
				  (shen/set 'shen.*residue*
					    (shen/shen.in-> W114))
				  (shen/shen.raise-syntax-error
				   (shen/value 'shen.*residue*)))
				 (shen/shen.<-out W114)))))

(defun shen/shen.raise-syntax-error (V115)
  (ignore V115)
  (shen/simple-error
   (shen/shen.proc-nl
    (shen/cn "syntax error here: "
	     (shen/shen.syntax-error-message
	      (shen/value '*maximum-print-sequence-size*) 0 V115)))))

(defun shen/shen.syntax-error-message (V123 V124 V125)
  (ignore V123 V124 V125) (shen/cond
			   ((shen/internal/predicate->shen (null V125))
			    "
")
			   ((shen/= V123 V124) "...etc 
")
			   ((shen/cons? V125)
			    (shen/cn
			     (shen/shen.app (shen/hd V125) " " 'shen.s)
			     (shen/shen.syntax-error-message V123
							     (1+ V124)
							     (nthcdr 1
								     V125))))
			   (shen/true
			    (shen/shen.f-error
			     'shen.syntax-error-message))))

(defun shen/shen.parse-failure? (V126)
  (ignore V126) (shen/= V126 (shen/fail)))

(defun shen/shen.partial-parse-failure? (V127)
  (ignore V127) (shen/cons? (shen/shen.in-> V127)))

(defun shen/shen.objectcode (V130)
  (ignore V130) (shen/cond
		 ((shen/and (shen/cons? V130)
			    (shen/and (shen/cons? (nthcdr 1 V130))
				      (shen/internal/predicate->shen
				       (null (nthcdr 2 V130)))))
		  (shen/hd (nthcdr 1 V130)))
		 (shen/true (shen/simple-error (shen/shen.app V130 " is not a YACC stream
"
							      'shen.s)))))

(defun shen/shen.yacc->shen (V131)
  (ignore V131)
  (shen/compile (shen/lambda Z132 (shen/shen.<yacc> Z132)) V131))

(defun shen/shen.<yacc> (V133)
  (ignore V133)
  (shen/let W134
	    (shen/if (shen/cons? V133)
		     (shen/let W135 (shen/head V133)
			       (shen/let W136 (shen/tail V133)
					 (shen/let W137
						   (shen/shen.<yaccsig>
						    W136)
						   (shen/if
						    (shen/shen.parse-failure?
						     W137)
						    (shen/shen.parse-failure)
						    (shen/let W138
							      (shen/shen.<-out
							       W137)
							      (shen/let
							       W139
							       (shen/shen.in->
								W137)
							       (shen/let
								W140
								(shen/shen.<c-rules>
								 W139)
								(shen/if
								 (shen/shen.parse-failure?
								  W140)
								 (shen/shen.parse-failure)
								 (shen/let
								  W141
								  (shen/shen.<-out
								   W140)
								  (shen/let
								   W142
								   (shen/shen.in->
								    W140)
								   (shen/shen.comb
								    W142
								    (shen/let
								     W143
								     (shen/gensym
								      'S)
								     (shen/let
								      W144
								      (shen/append
								       (list
									'define
									W135)
								       (shen/append
									W138
									(list
									 W143
									 '->
									 (shen/shen.c-rules->shen
									  W138
									  W143
									  W141))))
								      W144)))))))))))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W134)
		     (shen/shen.parse-failure) W134)))

(defun shen/shen.<yaccsig> (V145)
  (ignore V145)
  (shen/let W146
	    (shen/if (shen/cons? V145)
		     (shen/let W147 (shen/head V145)
			       (shen/let W148 (shen/tail V145)
					 (shen/if
					  (shen/shen.ccons? W148)
					  (shen/let W149
						    (shen/head W148)
						    (shen/let W150
							      (shen/tail
							       W148)
							      (shen/if
							       (shen/shen.hds=?
								W149
								'list)
							       (shen/let
								W151
								(shen/tail
								 W149)
								(shen/if
								 (shen/cons?
								  W151)
								 (shen/let
								  W152
								  (shen/head
								   W151)
								  (shen/let
								   W153
								   (shen/tail
								    W151)
								   (shen/let
								    W154
								    (shen/<end>
								     W153)
								    (shen/if
								     (shen/shen.parse-failure?
								      W154)
								     (shen/shen.parse-failure)
								     (shen/let
								      W155
								      (shen/shen.in->
								       W154)
								      (shen/if
								       (shen/shen.hds=?
									W150
									'==>)
								       (shen/let
									W156
									(shen/tail
									 W150)
									(shen/if
									 (shen/cons?
									  W156)
									 (shen/let
									  W157
									  (shen/head
									   W156)
									  (shen/let
									   W158
									   (shen/tail
									    W156)
									   (shen/if
									    (shen/cons?
									     W158)
									    (shen/let
									     W159
									     (shen/head
									      W158)
									     (shen/let
									      W160
									      (shen/tail
									       W158)
									      (shen/if
									       (shen/and
										(shen/=
										 '{
										 W147)
										(shen/=
										 '}
										 W159))
									       (shen/shen.comb
										W160
										(list
										 '{
										 (list
										  'list
										  W152)
										 '-->
										 (list
										  'str
										  (list
										   'list
										   W152)
										  W157)
										 '}))
									       (shen/shen.parse-failure))))
									    (shen/shen.parse-failure))))
									 (shen/shen.parse-failure)))
								       (shen/shen.parse-failure)))))))
								 (shen/shen.parse-failure)))
							       (shen/shen.parse-failure))))
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W146)
		     (shen/let W161
			       (shen/let W162 (shen/<e> V145)
					 (shen/if
					  (shen/shen.parse-failure?
					   W162)
					  (shen/shen.parse-failure)
					  (shen/let W163
						    (shen/shen.in->
						     W162)
						    (shen/shen.comb
						     W163 nil))))
			       (shen/if
				(shen/shen.parse-failure? W161)
				(shen/shen.parse-failure) W161))
		     W146)))

(defun shen/shen.<c-rules> (V164)
  (ignore V164) (shen/let W165
			  (shen/let W166 (shen/shen.<c-rule> V164)
				    (shen/if
				     (shen/shen.parse-failure? W166)
				     (shen/shen.parse-failure)
				     (shen/let W167
					       (shen/shen.<-out W166)
					       (shen/let W168
							 (shen/shen.in->
							  W166)
							 (shen/let
							  W169
							  (shen/shen.<c-rules>
							   W168)
							  (shen/if
							   (shen/shen.parse-failure?
							    W169)
							   (shen/shen.parse-failure)
							   (shen/let
							    W170
							    (shen/shen.<-out
							     W169)
							    (shen/let
							     W171
							     (shen/shen.in->
							      W169)
							     (shen/shen.comb
							      W171
							      (append
							       (list
								W167)
							       W170))))))))))
			  (shen/if (shen/shen.parse-failure? W165)
				   (shen/let W172 (shen/let W173
							    (shen/<!>
							     V164)
							    (shen/if
							     (shen/shen.parse-failure?
							      W173)
							     (shen/shen.parse-failure)
							     (shen/let
							      W174
							      (shen/shen.<-out
							       W173)
							      (shen/let
							       W175
							       (shen/shen.in->
								W173)
							       (shen/shen.comb
								W175
								(shen/if
								 (shen/empty?
								  W174)
								 nil
								 (shen/simple-error
								  (shen/cn
								   "YACC syntax error here:
 "
								   (shen/shen.app
								    W174
								    "
 ..."
								    'shen.r)))))))))
					     (shen/if
					      (shen/shen.parse-failure?
					       W172)
					      (shen/shen.parse-failure)
					      W172))
				   W165)))

(defun shen/shen.<c-rule> (V176)
  (ignore V176)
  (shen/let W177
	    (shen/let W178 (shen/shen.<syntax> V176)
		      (shen/if (shen/shen.parse-failure? W178)
			       (shen/shen.parse-failure)
			       (shen/let W179 (shen/shen.<-out W178)
					 (shen/let W180
						   (shen/shen.in->
						    W178)
						   (shen/let W181
							     (shen/shen.<semantics>
							      W180)
							     (shen/if
							      (shen/shen.parse-failure?
							       W181)
							      (shen/shen.parse-failure)
							      (shen/let
							       W182
							       (shen/shen.<-out
								W181)
							       (shen/let
								W183
								(shen/shen.in->
								 W181)
								(shen/let
								 W184
								 (shen/shen.<sc>
								  W183)
								 (shen/if
								  (shen/shen.parse-failure?
								   W184)
								  (shen/shen.parse-failure)
								  (shen/let
								   W185
								   (shen/shen.in->
								    W184)
								   (shen/shen.comb
								    W185
								    (list
								     W179
								     W182)))))))))))))
	    (shen/if (shen/shen.parse-failure? W177)
		     (shen/let W186
			       (shen/let W187
					 (shen/shen.<syntax> V176)
					 (shen/if
					  (shen/shen.parse-failure?
					   W187)
					  (shen/shen.parse-failure)
					  (shen/let W188
						    (shen/shen.<-out
						     W187)
						    (shen/let W189
							      (shen/shen.in->
							       W187)
							      (shen/let
							       W190
							       (shen/shen.<sc>
								W189)
							       (shen/if
								(shen/shen.parse-failure?
								 W190)
								(shen/shen.parse-failure)
								(shen/let
								 W191
								 (shen/shen.in->
								  W190)
								 (shen/shen.comb
								  W191
								  (list
								   W188
								   (shen/shen.autocomplete
								    W188))))))))))
			       (shen/if
				(shen/shen.parse-failure? W186)
				(shen/shen.parse-failure) W186))
		     W177)))

(defun shen/shen.autocomplete (V192)
  (ignore V192)
  (shen/cond
   ((shen/and (shen/cons? V192)
	      (shen/and
	       (shen/internal/predicate->shen (null (nthcdr 1 V192)))
	       (shen/shen.non-terminal? (shen/hd V192))))
    (shen/hd V192))
   ((shen/and (shen/cons? V192)
	      (shen/shen.non-terminal? (shen/hd V192)))
    (list 'append (shen/hd V192)
	  (shen/shen.autocomplete (nthcdr 1 V192))))
   ((shen/cons? V192)
    (list 'cons (shen/shen.autocomplete (shen/hd V192))
	  (shen/shen.autocomplete (nthcdr 1 V192))))
   (shen/true V192)))

(defun shen/shen.non-terminal? (V193)
  (ignore V193)
  (shen/and (shen/symbol? V193)
	    (shen/let W194 (shen/explode V193)
		      (shen/compile
		       (shen/lambda Z195
				    (shen/shen.<non-terminal?> Z195))
		       W194))))

(defun shen/shen.<non-terminal?> (V196)
  (ignore V196)
  (shen/let W197
	    (shen/let W198 (shen/shen.<packagenames> V196)
		      (shen/if (shen/shen.parse-failure? W198)
			       (shen/shen.parse-failure)
			       (shen/let W199 (shen/shen.in-> W198)
					 (shen/let W200
						   (shen/shen.<non-terminal-name>
						    W199)
						   (shen/if
						    (shen/shen.parse-failure?
						     W200)
						    (shen/shen.parse-failure)
						    (shen/let W201
							      (shen/shen.in->
							       W200)
							      (shen/shen.comb
							       W201
							       'true)))))))
	    (shen/if (shen/shen.parse-failure? W197)
		     (shen/let W202
			       (shen/let W203
					 (shen/shen.<non-terminal-name>
					  V196)
					 (shen/if
					  (shen/shen.parse-failure?
					   W203)
					  (shen/shen.parse-failure)
					  (shen/let W204
						    (shen/shen.in->
						     W203)
						    (shen/shen.comb
						     W204 'true))))
			       (shen/if
				(shen/shen.parse-failure? W202)
				(shen/let W205
					  (shen/let W206
						    (shen/<!> V196)
						    (shen/if
						     (shen/shen.parse-failure?
						      W206)
						     (shen/shen.parse-failure)
						     (shen/let W207
							       (shen/shen.in->
								W206)
							       (shen/shen.comb
								W207
								'false))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W205)
					   (shen/shen.parse-failure)
					   W205))
				W202))
		     W197)))

(defun shen/shen.<packagenames> (V208)
  (ignore V208)
  (shen/let W209
	    (shen/let W210 (shen/shen.<packagename> V208)
		      (shen/if (shen/shen.parse-failure? W210)
			       (shen/shen.parse-failure)
			       (shen/let W211 (shen/shen.in-> W210)
					 (shen/if
					  (shen/shen.hds=? W211 ".")
					  (shen/let W212
						    (shen/tail W211)
						    (shen/let W213
							      (shen/shen.<packagenames>
							       W212)
							      (shen/if
							       (shen/shen.parse-failure?
								W213)
							       (shen/shen.parse-failure)
							       (shen/let
								W214
								(shen/shen.in->
								 W213)
								(shen/shen.comb
								 W214
								 'shen.skip)))))
					  (shen/shen.parse-failure)))))
	    (shen/if (shen/shen.parse-failure? W209)
		     (shen/let W215
			       (shen/let W216
					 (shen/shen.<packagename> V208)
					 (shen/if
					  (shen/shen.parse-failure?
					   W216)
					  (shen/shen.parse-failure)
					  (shen/let W217
						    (shen/shen.in->
						     W216)
						    (shen/if
						     (shen/shen.hds=?
						      W217 ".")
						     (shen/let W218
							       (shen/tail
								W217)
							       (shen/shen.comb
								W218
								'shen.skip))
						     (shen/shen.parse-failure)))))
			       (shen/if
				(shen/shen.parse-failure? W215)
				(shen/shen.parse-failure) W215))
		     W209)))

(defun shen/shen.<packagename> (V219)
  (ignore V219)
  (shen/let W220
	    (shen/let W221 (shen/shen.<packagechar> V219)
		      (shen/if (shen/shen.parse-failure? W221)
			       (shen/shen.parse-failure)
			       (shen/let W222 (shen/shen.in-> W221)
					 (shen/let W223
						   (shen/shen.<packagename>
						    W222)
						   (shen/if
						    (shen/shen.parse-failure?
						     W223)
						    (shen/shen.parse-failure)
						    (shen/let W224
							      (shen/shen.in->
							       W223)
							      (shen/shen.comb
							       W224
							       'shen.skip)))))))
	    (shen/if (shen/shen.parse-failure? W220)
		     (shen/let W225
			       (shen/let W226 (shen/<e> V219)
					 (shen/if
					  (shen/shen.parse-failure?
					   W226)
					  (shen/shen.parse-failure)
					  (shen/let W227
						    (shen/shen.in->
						     W226)
						    (shen/shen.comb
						     W227 'shen.skip))))
			       (shen/if
				(shen/shen.parse-failure? W225)
				(shen/shen.parse-failure) W225))
		     W220)))

(defun shen/shen.<packagechar> (V228)
  (ignore V228)
  (shen/let W229
	    (shen/if (shen/cons? V228)
		     (shen/let W230 (shen/head V228)
			       (shen/let W231 (shen/tail V228)
					 (shen/if
					  (shen/not (shen/= W230 "."))
					  (shen/shen.comb W231
							  'shen.skip)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W229)
		     (shen/shen.parse-failure) W229)))

(defun shen/shen.<non-terminal-name> (V232)
  (ignore V232)
  (shen/let W233
	    (shen/if (shen/shen.hds=? V232 "<")
		     (shen/let W234 (shen/tail V232)
			       (shen/let W235 (shen/<!> W234)
					 (shen/if
					  (shen/shen.parse-failure?
					   W235)
					  (shen/shen.parse-failure)
					  (shen/let W236
						    (shen/shen.<-out
						     W235)
						    (shen/let W237
							      (shen/shen.in->
							       W235)
							      (shen/if
							       (shen/let
								W238
								(shen/reverse
								 W236)
								(shen/and
								 (shen/cons?
								  W238)
								 (shen/=
								  (shen/hd
								   W238)
								  ">")))
							       (shen/shen.comb
								W237
								'shen.skip)
							       (shen/shen.parse-failure)))))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W233)
		     (shen/shen.parse-failure) W233)))

(defun shen/shen.semicolon? (V239)
  (ignore V239) (shen/= V239 (shen/intern ";")))

(defun shen/shen.<colon-equal> (V240)
  (ignore V240)
  (shen/let W241
	    (shen/if (shen/cons? V240)
		     (shen/let W242 (shen/head V240)
			       (shen/let W243 (shen/tail V240)
					 (shen/if
					  (shen/shen.colon-equal? W242)
					  (shen/shen.comb W243
							  'shen.skip)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W241)
		     (shen/shen.parse-failure) W241)))

(defun shen/shen.colon-equal? (V244)
  (ignore V244) (shen/= (shen/intern ":=") V244))

(defun shen/shen.<syntax> (V245)
  (ignore V245)
  (shen/let W246
	    (shen/let W247 (shen/shen.<syntax-item> V245)
		      (shen/if (shen/shen.parse-failure? W247)
			       (shen/shen.parse-failure)
			       (shen/let W248 (shen/shen.<-out W247)
					 (shen/let W249
						   (shen/shen.in->
						    W247)
						   (shen/let W250
							     (shen/shen.<syntax>
							      W249)
							     (shen/if
							      (shen/shen.parse-failure?
							       W250)
							      (shen/shen.parse-failure)
							      (shen/let
							       W251
							       (shen/shen.<-out
								W250)
							       (shen/let
								W252
								(shen/shen.in->
								 W250)
								(shen/shen.comb
								 W252
								 (append
								  (list
								   W248)
								  W251))))))))))
	    (shen/if (shen/shen.parse-failure? W246)
		     (shen/let W253
			       (shen/let W254
					 (shen/shen.<syntax-item> V245)
					 (shen/if
					  (shen/shen.parse-failure?
					   W254)
					  (shen/shen.parse-failure)
					  (shen/let W255
						    (shen/shen.<-out
						     W254)
						    (shen/let W256
							      (shen/shen.in->
							       W254)
							      (shen/shen.comb
							       W256
							       (list
								W255))))))
			       (shen/if
				(shen/shen.parse-failure? W253)
				(shen/shen.parse-failure) W253))
		     W246)))

(defun shen/shen.<syntax-item> (V257)
  (ignore V257)
  (shen/let W258
	    (shen/if (shen/cons? V257)
		     (shen/let W259 (shen/head V257)
			       (shen/let W260 (shen/tail V257)
					 (shen/if
					  (shen/shen.syntax-item? W259)
					  (shen/shen.comb W260 W259)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W258)
		     (shen/shen.parse-failure) W258)))

(defun shen/shen.syntax-item? (V263)
  (ignore V263)
  (shen/cond ((shen/shen.colon-equal? V263) 'false)
	     ((shen/shen.semicolon? V263) 'false)
	     ((shen/atom? V263) 'true)
	     ((shen/and (shen/cons? V263)
			(shen/and (shen/= 'cons (shen/hd V263))
				  (shen/and
				   (shen/cons? (nthcdr 1 V263))
				   (shen/and
				    (shen/cons? (nthcdr 2 V263))
				    (shen/internal/predicate->shen
				     (null (nthcdr 3 V263)))))))
	      (shen/and
	       (shen/shen.syntax-item? (shen/hd (nthcdr 1 V263)))
	       (shen/shen.syntax-item? (shen/hd (nthcdr 2 V263)))))
	     (shen/true 'false)))

(defun shen/shen.<semantics> (V264)
  (ignore V264)
  (shen/let W265
	    (shen/let W266 (shen/shen.<colon-equal> V264)
		      (shen/if (shen/shen.parse-failure? W266)
			       (shen/shen.parse-failure)
			       (shen/let W267 (shen/shen.in-> W266)
					 (shen/if (shen/cons? W267)
						  (shen/let W268
							    (shen/head
							     W267)
							    (shen/let
							     W269
							     (shen/tail
							      W267)
							     (shen/if
							      (shen/shen.hds=?
							       W269
							       'where)
							      (shen/let
							       W270
							       (shen/tail
								W269)
							       (shen/if
								(shen/cons?
								 W270)
								(shen/let
								 W271
								 (shen/head
								  W270)
								 (shen/let
								  W272
								  (shen/tail
								   W270)
								  (shen/if
								   (shen/not
								    (shen/shen.semicolon?
								     W268))
								   (shen/shen.comb
								    W272
								    (list
								     'where
								     W271
								     W268))
								   (shen/shen.parse-failure))))
								(shen/shen.parse-failure)))
							      (shen/shen.parse-failure))))
						  (shen/shen.parse-failure)))))
	    (shen/if (shen/shen.parse-failure? W265)
		     (shen/let W273
			       (shen/let W274
					 (shen/shen.<colon-equal> V264)
					 (shen/if
					  (shen/shen.parse-failure?
					   W274)
					  (shen/shen.parse-failure)
					  (shen/let W275
						    (shen/shen.in->
						     W274)
						    (shen/if
						     (shen/cons? W275)
						     (shen/let W276
							       (shen/head
								W275)
							       (shen/let
								W277
								(shen/tail
								 W275)
								(shen/if
								 (shen/not
								  (shen/shen.semicolon?
								   W276))
								 (shen/shen.comb
								  W277
								  W276)
								 (shen/shen.parse-failure))))
						     (shen/shen.parse-failure)))))
			       (shen/if
				(shen/shen.parse-failure? W273)
				(shen/shen.parse-failure) W273))
		     W265)))

(defun shen/shen.c-rules->shen (V286 V287 V288)
  (ignore V286 V287 V288) (shen/cond
			   ((shen/internal/predicate->shen (null V288))
			    (list 'shen.parse-failure))
			   ((shen/cons? V288)
			    (shen/shen.combine-c-code
			     (shen/shen.c-rule->shen V286
						     (shen/hd V288)
						     V287)
			     (shen/shen.c-rules->shen V286 V287
						      (nthcdr 1 V288))))
			   (shen/true (shen/simple-error "implementation error in shen.c-rules->shen
"))))

(defun shen/shen.parse-failure nil (shen/fail))

(defun shen/shen.combine-c-code (V289 V290)
  (ignore V289 V290)
  (list 'let 'Result V289
	(list 'if (list 'shen.parse-failure? 'Result) V290 'Result)))

(defun shen/shen.c-rule->shen (V297 V298 V299)
  (ignore V297 V298 V299) (shen/cond
			   ((shen/and (shen/cons? V298)
				      (shen/and
				       (shen/cons? (nthcdr 1 V298))
				       (shen/internal/predicate->shen
					(null (nthcdr 2 V298)))))
			    (shen/shen.yacc-syntax V297 V299
						   (shen/hd V298)
						   (shen/hd
						    (nthcdr 1 V298))))
			   (shen/true (shen/simple-error "implementation error in shen.c-rule->shen
"))))

(defun shen/shen.yacc-syntax (V308 V309 V310 V311)
  (ignore V308 V309 V310 V311) (shen/cond
				((shen/and
				  (shen/internal/predicate->shen
				   (null V310))
				  (shen/and (shen/cons? V311)
					    (shen/and
					     (shen/= 'where
						     (shen/hd V311))
					     (shen/and
					      (shen/cons?
					       (nthcdr 1 V311))
					      (shen/and
					       (shen/cons?
						(nthcdr 2 V311))
					       (shen/internal/predicate->shen
						(null (nthcdr 3 V311))))))))
				 (list 'if
				       (shen/shen.process-yacc-semantics
					(shen/hd (nthcdr 1 V311)))
				       (shen/shen.yacc-syntax V308
							      V309 nil
							      (shen/hd
							       (nthcdr
								2 V311)))
				       (list 'shen.parse-failure)))
				((shen/internal/predicate->shen
				  (null V310))
				 (shen/shen.yacc-semantics V308 V309
							   V311))
				((shen/cons? V310) (shen/if
						    (shen/shen.non-terminal?
						     (shen/hd V310))
						    (shen/shen.non-terminalcode
						     V308 V309
						     (shen/hd V310)
						     (nthcdr 1 V310)
						     V311)
						    (shen/if
						     (shen/variable?
						      (shen/hd V310))
						     (shen/shen.variablecode
						      V308 V309
						      (shen/hd V310)
						      (nthcdr 1 V310)
						      V311)
						     (shen/if
						      (shen/= '_
							      (shen/hd
							       V310))
						      (shen/shen.wildcardcode
						       V308 V309
						       (shen/hd V310)
						       (nthcdr 1 V310)
						       V311)
						      (shen/if
						       (shen/atom?
							(shen/hd V310))
						       (shen/shen.terminalcode
							V308 V309
							(shen/hd V310)
							(nthcdr 1 V310)
							V311)
						       (shen/if
							(shen/cons?
							 (shen/hd V310))
							(shen/shen.conscode
							 V308 V309
							 (shen/hd V310)
							 (nthcdr 1
								 V310)
							 V311)
							(shen/simple-error
							 "implementation error in shen.yacc-syntax
")))))))
				(shen/true (shen/simple-error "implementation error in shen.yacc-syntax
"))))

(defun shen/shen.non-terminalcode (V312 V313 V314 V315 V316)
  (ignore V312 V313 V314 V315 V316)
  (shen/let W317 (shen/concat 'Parse V314)
	    (shen/let W318 (shen/concat 'Action V314)
		      (shen/let W319 (shen/concat 'Remainder V314)
				(list 'let W317 (list V314 V313)
				      (list 'if
					    (list 'shen.parse-failure?
						  W317)
					    (list 'shen.parse-failure)
					    (shen/let W320
						      (list 'let W319
							    (list
							     'shen.in->
							     W317)
							    (shen/shen.yacc-syntax
							     V312 W319
							     V315 V316))
						      (shen/if
						       (shen/or
							(shen/shen.occurs-check?
							 V314 V316)
							(shen/shen.occurs-check?
							 W318 V316))
						       (list 'let W318
							     (list
							      'shen.<-out
							      W317)
							     W320)
						       W320))))))))

(defun shen/shen.variablecode (V321 V322 V323 V324 V325)
  (ignore V321 V322 V323 V324 V325)
  (shen/let W326 (shen/gensym 'Remainder)
	    (list 'if (list 'cons? V322)
		  (shen/let W327
			    (list 'let W326 (list 'tail V322)
				  (shen/shen.yacc-syntax V321 W326
							 V324 V325))
			    (shen/if
			     (shen/shen.occurs-check? V323 V325)
			     (list 'let V323 (list 'head V322) W327)
			     W327))
		  (list 'shen.parse-failure))))

(defun shen/shen.wildcardcode (V328 V329 V330 V331 V332)
  (ignore V328 V329 V330 V331 V332)
  (shen/let W333 (shen/gensym 'Remainder)
	    (list 'if (list 'cons? V329)
		  (list 'let W333 (list 'tail V329)
			(shen/shen.yacc-syntax V328 W333 V331 V332))
		  (list 'shen.parse-failure))))

(defun shen/shen.terminalcode (V334 V335 V336 V337 V338)
  (ignore V334 V335 V336 V337 V338)
  (shen/let W339 (shen/gensym 'Remainder)
	    (list 'if (list 'shen.hds=? V335 V336)
		  (list 'let W339 (list 'tail V335)
			(shen/shen.yacc-syntax V334 W339 V337 V338))
		  (list 'shen.parse-failure))))

(defun shen/shen.hds=? (V347 V348)
  (ignore V347 V348)
  (shen/cond
   ((shen/and (shen/cons? V347) (shen/= (shen/hd V347) V348)) 'true)
   (shen/true 'false)))

(defun shen/shen.conscode (V349 V350 V351 V352 V353)
  (ignore V349 V350 V351 V352 V353)
  (shen/let W354 (shen/gensym 'Remainder)
	    (shen/let W355 (shen/gensym 'Hd)
		      (shen/let W356 (shen/gensym 'Tl)
				(list 'if (list 'shen.ccons? V350)
				      (list 'let W355
					    (list 'head V350) W356
					    (list 'tail V350)
					    (shen/shen.yacc-syntax
					     V349 W355
					     (shen/append
					      (shen/shen.decons V351)
					      (list '<end>))
					     (list 'shen.processed
						   (shen/shen.yacc-syntax
						    V349 W356 V352
						    V353))))
				      (list 'shen.parse-failure))))))

(defun shen/shen.ccons? (V367)
  (ignore V367)
  (shen/cond
   ((shen/and (shen/cons? V367) (shen/cons? (shen/hd V367))) 'true)
   ((shen/and (shen/cons? V367)
	      (shen/internal/predicate->shen (null (shen/hd V367))))
    'true)
   (shen/true 'false)))

(defun shen/shen.decons (V368)
  (ignore V368)
  (shen/cond
   ((shen/and (shen/cons? V368)
	      (shen/and (shen/= 'cons (shen/hd V368))
			(shen/and (shen/cons? (nthcdr 1 V368))
				  (shen/and
				   (shen/cons? (nthcdr 2 V368))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V368)))))))
    (append (list (shen/hd (nthcdr 1 V368)))
	    (shen/shen.decons (shen/hd (nthcdr 2 V368)))))
   (shen/true V368)))

(defun shen/shen.comb (V369 V370) (ignore V369 V370) (list V369 V370))

(defun shen/shen.yacc-semantics (V375 V376 V377)
  (ignore V375 V376 V377)
  (shen/cond
   ((shen/and (shen/cons? V377)
	      (shen/and (shen/= 'shen.processed (shen/hd V377))
			(shen/and (shen/cons? (nthcdr 1 V377))
				  (shen/internal/predicate->shen
				   (null (nthcdr 2 V377))))))
    (shen/hd (nthcdr 1 V377)))
   (shen/true
    (shen/let W378 (shen/shen.process-yacc-semantics V377)
	      (shen/let W379 (shen/shen.use-type-info V375 W378)
			(list 'shen.comb V376 W379))))))

(defun shen/shen.use-type-info (V383 V384)
  (ignore V383 V384)
  (shen/cond
   ((shen/and (shen/cons? V383)
	      (shen/and (shen/= '{ (shen/hd V383))
			(shen/and (shen/cons? (nthcdr 1 V383))
				  (shen/and
				   (shen/cons?
				    (shen/hd (nthcdr 1 V383)))
				   (shen/and
				    (shen/= 'list
					    (shen/hd
					     (shen/hd (nthcdr 1 V383))))
				    (shen/and
				     (shen/cons?
				      (nthcdr 1
					      (shen/hd (nthcdr 1 V383))))
				     (shen/and
				      (shen/internal/predicate->shen
				       (null
					(nthcdr 2
						(shen/hd
						 (nthcdr 1 V383)))))
				      (shen/and
				       (shen/cons? (nthcdr 2 V383))
				       (shen/and
					(shen/= '-->
						(shen/hd
						 (nthcdr 2 V383)))
					(shen/and
					 (shen/cons? (nthcdr 3 V383))
					 (shen/and
					  (shen/cons?
					   (shen/hd (nthcdr 3 V383)))
					  (shen/and
					   (shen/= 'str
						   (shen/hd
						    (shen/hd
						     (nthcdr 3 V383))))
					   (shen/and
					    (shen/cons?
					     (nthcdr 1
						     (shen/hd
						      (nthcdr 3 V383))))
					    (shen/and
					     (shen/cons?
					      (shen/hd
					       (nthcdr 1
						       (shen/hd
							(nthcdr 3 V383)))))
					     (shen/and
					      (shen/= 'list
						      (shen/hd
						       (shen/hd
							(nthcdr 1
								(shen/hd
								 (nthcdr
								  3
								  V383))))))
					      (shen/and
					       (shen/cons?
						(nthcdr 1
							(shen/hd
							 (nthcdr 1
								 (shen/hd
								  (nthcdr
								   3
								   V383))))))
					       (shen/and
						(shen/internal/predicate->shen
						 (null
						  (nthcdr 2
							  (shen/hd
							   (nthcdr 1
								   (shen/hd
								    (nthcdr
								     3
								     V383)))))))
						(shen/and
						 (shen/cons?
						  (nthcdr 2
							  (shen/hd
							   (nthcdr 3
								   V383))))
						 (shen/and
						  (shen/internal/predicate->shen
						   (null
						    (nthcdr 3
							    (shen/hd
							     (nthcdr 3
								     V383)))))
						  (shen/and
						   (shen/cons?
						    (nthcdr 4 V383))
						   (shen/and
						    (shen/= '}
							    (shen/hd
							     (nthcdr 4
								     V383)))
						    (shen/and
						     (shen/internal/predicate->shen
						      (null
						       (nthcdr 5 V383)))
						     (shen/and
						      (shen/=
						       (shen/hd
							(nthcdr 1
								(shen/hd
								 (nthcdr
								  1
								  V383))))
						       (shen/hd
							(nthcdr 1
								(shen/hd
								 (nthcdr
								  1
								  (shen/hd
								   (nthcdr
								    3
								    V383)))))))
						      (shen/shen.monomorphic?
						       (shen/hd
							(nthcdr 2
								(shen/hd
								 (nthcdr
								  3
								  V383))))))))))))))))))))))))))))
    (append (list 'type V384) (nthcdr 2 (shen/hd (nthcdr 3 V383)))))
   (shen/true V384)))

(defun shen/shen.monomorphic? (V387)
  (ignore V387)
  (shen/cond ((shen/variable? V387) 'false)
	     ((shen/cons? V387)
	      (shen/and (shen/shen.monomorphic? (shen/hd V387))
			(shen/shen.monomorphic? (nthcdr 1 V387))))
	     (shen/true 'true)))

(defun shen/shen.process-yacc-semantics (V388)
  (ignore V388)
  (shen/cond
   ((shen/and (shen/cons? V388)
	      (shen/and (shen/= 'protect (shen/hd V388))
			(shen/and (shen/cons? (nthcdr 1 V388))
				  (shen/and
				   (shen/internal/predicate->shen
				    (null (nthcdr 2 V388)))
				   (shen/shen.non-terminal?
				    (shen/hd (nthcdr 1 V388)))))))
    (shen/hd (nthcdr 1 V388)))
   ((shen/cons? V388)
    (shen/map
     (shen/lambda Z389 (shen/shen.process-yacc-semantics Z389)) V388))
   ((shen/shen.non-terminal? V388) (shen/concat 'Action V388))
   (shen/true V388)))

(defun shen/shen.<-out (V392)
  (ignore V392)
  (shen/cond
   ((shen/and (shen/cons? V392)
	      (shen/and (shen/cons? (nthcdr 1 V392))
			(shen/internal/predicate->shen
			 (null (nthcdr 2 V392)))))
    (shen/hd (nthcdr 1 V392)))
   (shen/true (shen/hd (nthcdr 1 V392)))))

(defun shen/shen.in-> (V393) (ignore V393) (shen/hd V393))

(defun shen/<!> (V394) (ignore V394) (list nil V394))

(defun shen/<e> (V395) (ignore V395) (list V395 nil))

(defun shen/<end> (V398)
  (ignore V398)
  (shen/cond
   ((shen/internal/predicate->shen (null V398)) (list nil nil))
   (shen/true (shen/shen.parse-failure))))

(defun shen/read-file (V2556)
  (ignore V2556)
  (shen/let W2557 (shen/read-file-as-bytelist V2556)
	    (shen/let W2558
		      (shen/trap-error
		       (shen/compile
			(shen/lambda Z2559 (shen/shen.<s-exprs> Z2559))
			W2557)
		       (shen/lambda Z2560
				    (shen/shen.reader-error
				     (shen/value 'shen.*residue*))))
		      (shen/let W2561 (shen/shen.process-sexprs W2558)
				W2561))))

(defun shen/shen.reader-error (V2562)
  (ignore V2562)
  (shen/simple-error
   (shen/shen.proc-nl
    (shen/cn "reader error near here: "
	     (shen/shen.reader-error-message
	      (shen/value '*maximum-print-sequence-size*) 0 V2562)))))

(defun shen/shen.reader-error-message (V2570 V2571 V2572)
  (ignore V2570 V2571 V2572)
  (shen/cond ((shen/internal/predicate->shen (null V2572)) "")
	     ((shen/= V2570 V2571) "")
	     ((shen/cons? V2572)
	      (shen/cn (shen/n->string (shen/hd V2572))
		       (shen/shen.reader-error-message V2570
						       (1+ V2571)
						       (nthcdr 1 V2572))))
	     (shen/true (shen/shen.f-error 'shen.reader-error-message))))

(defun shen/it nil (shen/value 'shen.*it*))

(defun shen/read-file-as-bytelist (V2573)
  (ignore V2573)
  (shen/let W2574 (shen/open V2573 'in)
	    (shen/let W2575 (shen/read-byte W2574)
		      (shen/let W2576
				(shen/shen.read-file-as-bytelist-help
				 W2574 W2575 nil)
				(shen/let W2577 (shen/close W2574)
					  (shen/reverse W2576))))))

(defun shen/shen.read-file-as-bytelist-help (V2578 V2579 V2580)
  (ignore V2578 V2579 V2580)
  (cl-flet
      ((tail-trampoline (V2578 V2579 V2580) (ignore V2578 V2579 V2580)
	 (shen/cond ((shen/= -1 V2579) V2580)
		    (shen/true
		     (vector
		      (list V2578 (shen/read-byte V2578)
			    (append (list V2579) V2580)))))))
    (let ((result (funcall #'tail-trampoline V2578 V2579 V2580)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/read-file-as-string (V2581)
  (ignore V2581)
  (shen/let W2582 (shen/open V2581 'in)
	    (shen/shen.rfas-h W2582 (shen/read-byte W2582) "")))

(defun shen/shen.rfas-h (V2583 V2584 V2585)
  (ignore V2583 V2584 V2585)
  (cl-flet
      ((tail-trampoline (V2583 V2584 V2585) (ignore V2583 V2584 V2585)
	 (shen/cond
	  ((shen/= -1 V2584) (shen/do (shen/close V2583) V2585))
	  (shen/true
	   (vector
	    (list V2583 (shen/read-byte V2583)
		  (shen/cn V2585 (shen/n->string V2584))))))))
    (let ((result (funcall #'tail-trampoline V2583 V2584 V2585)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/input (V2586)
  (ignore V2586) (shen/eval-kl (shen/read V2586)))

(defun shen/shen.input-h+ (V2587 V2588)
  (ignore V2587 V2588) (shen/let W2589 (shen/shen.monotype V2587)
				 (shen/let W2590 (shen/read V2588)
					   (shen/if
					    (shen/= 'false
						    (shen/shen.typecheck
						     W2590 V2587))
					    (shen/simple-error
					     (shen/cn "type error: "
						      (shen/shen.app
						       W2590 (shen/cn
							      " is not of type "
							      (shen/shen.app
							       V2587 "
"
							       'shen.r))
						       'shen.r)))
					    (shen/eval-kl W2590)))))

(defun shen/shen.monotype (V2591)
  (ignore V2591) (shen/cond
		  ((shen/cons? V2591)
		   (shen/map
		    (shen/lambda Z2592 (shen/shen.monotype Z2592))
		    V2591))
		  (shen/true (shen/if (shen/variable? V2591)
				      (shen/simple-error (shen/cn
							  "input+ expects a monotype: not "
							  (shen/shen.app
							   V2591 "
"
							   'shen.a)))
				      V2591))))

(defun shen/lineread (V2593)
  (ignore V2593)
  (shen/shen.read-loop V2593 (shen/shen.my-read-byte V2593) nil
		       (shen/lambda Z2594 (shen/shen.return? Z2594))))

(defun shen/read-from-string (V2595)
  (ignore V2595)
  (shen/let W2596 (shen/shen.str->bytes V2595)
	    (shen/let W2597
		      (shen/compile
		       (shen/lambda Z2598 (shen/shen.<s-exprs> Z2598))
		       W2596)
		      (shen/let W2599 (shen/shen.process-sexprs W2597)
				W2599))))

(defun shen/read-from-string-unprocessed (V2600)
  (ignore V2600)
  (shen/let W2601 (shen/shen.str->bytes V2600)
	    (shen/let W2602
		      (shen/compile
		       (shen/lambda Z2603 (shen/shen.<s-exprs> Z2603))
		       W2601)
		      W2602)))

(defun shen/shen.str->bytes (V2604)
  (ignore V2604)
  (shen/cond ((shen/= "" V2604) nil)
	     ((shen/shen.+string? V2604)
	      (append (list (shen/string->n (shen/hdstr V2604)))
		      (shen/shen.str->bytes (shen/tlstr V2604))))
	     (shen/true (shen/shen.f-error 'shen.str->bytes))))

(defun shen/read (V2605)
  (ignore V2605)
  (shen/hd
   (shen/shen.read-loop V2605 (shen/shen.my-read-byte V2605) nil
			(shen/lambda Z2606
				     (shen/shen.whitespace? Z2606)))))

(defun shen/shen.my-read-byte (Stream)
  "Return the next character code of STREAM, or -1 at EOF.
`shen/read-unit-string' returns \"\" at EOF, whose `string->n' is 0;
the kernel's reader expects -1 and would otherwise loop forever on a
stream ending at EOF without a trailing newline."
  (shen/if (shen/char-stream? Stream)
	   (let ((unit (shen/read-unit-string Stream)))
	     (if (string= unit "") -1 (shen/string->n unit)))
	   (shen/read-byte Stream)))

(defun shen/shen.read-loop (V2612 V2613 V2614 V2615)
  (ignore V2612 V2613 V2614 V2615)
  (cl-flet
      ((tail-trampoline (V2612 V2613 V2614 V2615)
	 (ignore V2612 V2613 V2614 V2615)
	 (shen/cond
	  ((shen/= 94 V2613) (shen/simple-error "read aborted"))
	  ((shen/= -1 V2613)
	   (shen/if (shen/empty? V2614)
		    (shen/simple-error "error: empty stream")
		    (shen/shen.process-sexprs
		     (shen/compile
		      (shen/lambda Z2616 (shen/shen.<s-exprs> Z2616))
		      (shen/reverse V2614)))))
	  ((shen/= 0 V2613)
	   (vector
	    (list V2612 (shen/shen.my-read-byte V2612) V2614 V2615)))
	  (shen/true
	   (shen/if
	    (shen/internal/apply-higher-order-function V2615
						       (list V2613))
	    (shen/let W2617 (shen/shen.try-parse (shen/reverse V2614))
		      (shen/if (shen/shen.nothing-doing? W2617)
			       (vector
				(list V2612
				      (shen/shen.my-read-byte V2612)
				      (append (list V2613) V2614)
				      V2615))
			       (shen/do
				(shen/shen.record-it
				 (shen/reverse V2614))
				(shen/shen.process-sexprs W2617))))
	    (vector
	     (list V2612 (shen/shen.my-read-byte V2612)
		   (append (list V2613) V2614) V2615)))))))
    (let
	((result (funcall #'tail-trampoline V2612 V2613 V2614 V2615)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.try-parse (V2618)
  (ignore V2618)
  (shen/trap-error
   (shen/compile (shen/lambda Z2619 (shen/shen.<s-exprs> Z2619)) V2618)
   (shen/lambda Z2620 'shen.i-failed!)))

(defun shen/shen.nothing-doing? (V2623)
  (ignore V2623)
  (shen/cond ((shen/= 'shen.i-failed! V2623) 'true)
	     ((shen/internal/predicate->shen (null V2623)) 'true)
	     (shen/true 'false)))

(defun shen/shen.record-it (V2624)
  (ignore V2624) (shen/set 'shen.*it* (shen/shen.bytes->string V2624)))

(defun shen/shen.bytes->string (V2625)
  (ignore V2625)
  (shen/cond ((shen/internal/predicate->shen (null V2625)) "")
	     ((shen/cons? V2625)
	      (shen/cn (shen/n->string (shen/hd V2625))
		       (shen/shen.bytes->string (nthcdr 1 V2625))))
	     (shen/true (shen/shen.f-error 'shen.bytes->string))))

(defun shen/shen.process-sexprs (V2626)
  (ignore V2626)
  (shen/let W2627 (shen/shen.unpackage&macroexpand V2626)
	    (shen/let W2628 (shen/shen.find-arities W2627)
		      (shen/let W2629 (shen/shen.find-types W2627)
				(shen/map
				 (shen/lambda Z2630
					      (shen/shen.process-applications
					       Z2630 W2629))
				 W2627)))))

(defun shen/shen.find-types (V2631)
  (ignore V2631)
  (shen/cond
   ((shen/and (shen/cons? V2631)
	      (shen/and (shen/cons? (nthcdr 1 V2631))
			(shen/= (shen/hd V2631) (shen/intern ":"))))
    (append (list (shen/hd (nthcdr 1 V2631)))
	    (shen/shen.find-types (nthcdr 2 V2631))))
   ((shen/cons? V2631)
    (shen/append (shen/shen.find-types (shen/hd V2631))
		 (shen/shen.find-types (nthcdr 1 V2631))))
   (shen/true nil)))

(defun shen/shen.find-arities (V2634)
  (ignore V2634)
  (shen/cond
   ((shen/and (shen/cons? V2634)
	      (shen/and (shen/= 'define (shen/hd V2634))
			(shen/and (shen/cons? (nthcdr 1 V2634))
				  (shen/and
				   (shen/cons? (nthcdr 2 V2634))
				   (shen/=
				    '{ (shen/hd (nthcdr 2 V2634)))))))
    (shen/shen.store-arity (shen/hd (nthcdr 1 V2634))
			   (shen/shen.find-arity
			    (shen/hd (nthcdr 1 V2634)) 1
			    (nthcdr 3 V2634))))
   ((shen/and (shen/cons? V2634)
	      (shen/and (shen/= 'define (shen/hd V2634))
			(shen/cons? (nthcdr 1 V2634))))
    (shen/shen.store-arity (shen/hd (nthcdr 1 V2634))
			   (shen/shen.find-arity
			    (shen/hd (nthcdr 1 V2634)) 0
			    (nthcdr 2 V2634))))
   ((shen/cons? V2634)
    (shen/map (shen/lambda Z2635 (shen/shen.find-arities Z2635)) V2634))
   (shen/true 'shen.skip)))

(defun shen/shen.store-arity (V2636 V2637)
  (ignore V2636 V2637) (shen/let W2638 (shen/arity V2636) (shen/if
							   (shen/=
							    W2638 -1)
							   (shen/shen.execute-store-arity
							    V2636
							    V2637)
							   (shen/if
							    (shen/=
							     W2638
							     V2637)
							    'shen.skip
							    (shen/if
							     (shen/shen.sysfunc?
							      V2636)
							     (shen/simple-error
							      (shen/shen.app
							       V2636 " is a system function
"
							       'shen.a))
							     (shen/do
							      (shen/pr
							       (shen/cn
								"changing the arity of "
								(shen/shen.app
								 V2636 " may cause errors
"
								 'shen.a))
							       (shen/stoutput))
							      (shen/shen.execute-store-arity
							       V2636
							       V2637)))))))

(defun shen/shen.execute-store-arity (V2639 V2640)
  (ignore V2639 V2640)
  (shen/cond
   ((shen/= 0 V2640)
    (shen/put V2639 'arity 0 (shen/value '*property-vector*)))
   (shen/true
    (shen/do
     (shen/put V2639 'arity V2640 (shen/value '*property-vector*))
     (shen/shen.update-lambdatable V2639 V2640)))))

(defun shen/shen.update-lambdatable (V2641 V2642)
  (ignore V2641 V2642)
  (shen/let W2643
	    (shen/eval-kl
	     (shen/shen.lambda-function (list V2641) V2642))
	    (shen/let W2644
		      (shen/shen.set-lambda-form-entry
		       (append (list V2641) W2643))
		      V2642)))

(defun shen/shen.lambda-function (V2647 V2648)
  (ignore V2647 V2648)
  (shen/cond ((shen/= 0 V2648) 'shen.skip)
	     ((shen/= 1 V2648)
	      (shen/let W2649 (shen/gensym 'Y)
			(list 'lambda W2649
			      (shen/append V2647 (list W2649)))))
	     (shen/true
	      (shen/let W2650 (shen/gensym 'Y)
			(list 'lambda W2650
			      (shen/shen.lambda-function
			       (shen/append V2647 (list W2650))
			       (shen/- V2648 1)))))))

(defun shen/shen.assoc-> (V2660 V2661 V2662)
  (ignore V2660 V2661 V2662)
  (shen/cond
   ((shen/internal/predicate->shen (null V2662))
    (list (append (list V2660) V2661)))
   ((shen/and (shen/cons? V2662)
	      (shen/and (shen/cons? (shen/hd V2662))
			(shen/= V2660 (shen/hd (shen/hd V2662)))))
    (append (list (append (list (shen/hd (shen/hd V2662))) V2661))
	    (nthcdr 1 V2662)))
   ((shen/cons? V2662)
    (append (list (shen/hd V2662))
	    (shen/shen.assoc-> V2660 V2661 (nthcdr 1 V2662))))
   (shen/true
    (shen/simple-error "implementation error in shen.assoc->"))))

(defun shen/shen.find-arity (V2677 V2678 V2679)
  (ignore V2677 V2678 V2679) (cl-flet ((tail-trampoline
					 (V2677 V2678 V2679)
					 (ignore V2677 V2678 V2679)
					 (shen/cond
					  ((shen/and (shen/= 0 V2678)
						     (shen/and
						      (shen/cons?
						       V2679)
						      (shen/=
						       (shen/hd V2679)
						       '->)))
					   0)
					  ((shen/and (shen/= 0 V2678)
						     (shen/and
						      (shen/cons?
						       V2679)
						      (shen/=
						       (shen/hd V2679)
						       '<-)))
					   0)
					  ((shen/and (shen/= 0 V2678)
						     (shen/cons? V2679))
					   (1+
					    (shen/shen.find-arity
					     V2677 0 (nthcdr 1 V2679))))
					  ((shen/and (shen/= 1 V2678)
						     (shen/and
						      (shen/cons?
						       V2679)
						      (shen/= '}
							      (shen/hd
							       V2679))))
					   (vector
					    (list V2677 0
						  (nthcdr 1 V2679))))
					  ((shen/and (shen/= 1 V2678)
						     (shen/cons? V2679))
					   (vector
					    (list V2677 1
						  (nthcdr 1 V2679))))
					  ((shen/= 1 V2678)
					   (shen/simple-error (shen/cn
							       "syntax error in "
							       (shen/shen.app
								V2677 " definition: missing }
"
								'shen.a))))
					  (shen/true
					   (shen/simple-error (shen/cn
							       "syntax error in "
							       (shen/shen.app
								V2677 " definition: missing -> or <-
"
								'shen.a)))))))
			       (let
				   ((result
				     (funcall #'tail-trampoline V2677
					      V2678 V2679)))
				 (while (vectorp result)
				   (setq result
					 (apply #'tail-trampoline
						(aref result 0))))
				 result)))

(defun shen/shen.<s-exprs> (V2680)
  (ignore V2680)
  (shen/let W2681
	    (shen/let W2682 (shen/shen.<lsb> V2680)
		      (shen/if (shen/shen.parse-failure? W2682)
			       (shen/shen.parse-failure)
			       (shen/let W2683 (shen/shen.in-> W2682)
					 (shen/let W2684
						   (shen/shen.<s-exprs1>
						    W2683)
						   (shen/if
						    (shen/shen.parse-failure?
						     W2684)
						    (shen/shen.parse-failure)
						    (shen/let W2685
							      (shen/shen.<-out
							       W2684)
							      (shen/let
							       W2686
							       (shen/shen.in->
								W2684)
							       (shen/let
								W2687
								(shen/shen.<rsb>
								 W2686)
								(shen/if
								 (shen/shen.parse-failure?
								  W2687)
								 (shen/shen.parse-failure)
								 (shen/let
								  W2688
								  (shen/shen.in->
								   W2687)
								  (shen/let
								   W2689
								   (shen/shen.<s-exprs2>
								    W2688)
								   (shen/if
								    (shen/shen.parse-failure?
								     W2689)
								    (shen/shen.parse-failure)
								    (shen/let
								     W2690
								     (shen/shen.<-out
								      W2689)
								     (shen/let
								      W2691
								      (shen/shen.in->
								       W2689)
								      (shen/shen.comb
								       W2691
								       (append
									(list
									 (shen/shen.cons-form
									  W2685))
									W2690))))))))))))))))
	    (shen/if (shen/shen.parse-failure? W2681)
		     (shen/let W2692
			       (shen/let W2693 (shen/shen.<lrb> V2680)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2693)
					  (shen/shen.parse-failure)
					  (shen/let W2694
						    (shen/shen.in->
						     W2693)
						    (shen/let W2695
							      (shen/shen.<s-exprs1>
							       W2694)
							      (shen/if
							       (shen/shen.parse-failure?
								W2695)
							       (shen/shen.parse-failure)
							       (shen/let
								W2696
								(shen/shen.<-out
								 W2695)
								(shen/let
								 W2697
								 (shen/shen.in->
								  W2695)
								 (shen/let
								  W2698
								  (shen/shen.<rrb>
								   W2697)
								  (shen/if
								   (shen/shen.parse-failure?
								    W2698)
								   (shen/shen.parse-failure)
								   (shen/let
								    W2699
								    (shen/shen.in->
								     W2698)
								    (shen/let
								     W2700
								     (shen/shen.<s-exprs2>
								      W2699)
								     (shen/if
								      (shen/shen.parse-failure?
								       W2700)
								      (shen/shen.parse-failure)
								      (shen/let
								       W2701
								       (shen/shen.<-out
									W2700)
								       (shen/let
									W2702
									(shen/shen.in->
									 W2700)
									(shen/shen.comb
									 W2702
									 (shen/shen.add-sexpr
									  W2696
									  W2701))))))))))))))))
			       (shen/if
				(shen/shen.parse-failure? W2692)
				(shen/let W2703
					  (shen/let W2704
						    (shen/shen.<lcurly>
						     V2680)
						    (shen/if
						     (shen/shen.parse-failure?
						      W2704)
						     (shen/shen.parse-failure)
						     (shen/let W2705
							       (shen/shen.in->
								W2704)
							       (shen/let
								W2706
								(shen/shen.<s-exprs>
								 W2705)
								(shen/if
								 (shen/shen.parse-failure?
								  W2706)
								 (shen/shen.parse-failure)
								 (shen/let
								  W2707
								  (shen/shen.<-out
								   W2706)
								  (shen/let
								   W2708
								   (shen/shen.in->
								    W2706)
								   (shen/shen.comb
								    W2708
								    (append
								     (list
								      '{)
								     W2707)))))))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W2703)
					   (shen/let W2709
						     (shen/let W2710
							       (shen/shen.<rcurly>
								V2680)
							       (shen/if
								(shen/shen.parse-failure?
								 W2710)
								(shen/shen.parse-failure)
								(shen/let
								 W2711
								 (shen/shen.in->
								  W2710)
								 (shen/let
								  W2712
								  (shen/shen.<s-exprs>
								   W2711)
								  (shen/if
								   (shen/shen.parse-failure?
								    W2712)
								   (shen/shen.parse-failure)
								   (shen/let
								    W2713
								    (shen/shen.<-out
								     W2712)
								    (shen/let
								     W2714
								     (shen/shen.in->
								      W2712)
								     (shen/shen.comb
								      W2714
								      (append
								       (list
									'})
								       W2713)))))))))
						     (shen/if
						      (shen/shen.parse-failure?
						       W2709)
						      (shen/let W2715
								(shen/let
								 W2716
								 (shen/shen.<bar>
								  V2680)
								 (shen/if
								  (shen/shen.parse-failure?
								   W2716)
								  (shen/shen.parse-failure)
								  (shen/let
								   W2717
								   (shen/shen.in->
								    W2716)
								   (shen/let
								    W2718
								    (shen/shen.<s-exprs>
								     W2717)
								    (shen/if
								     (shen/shen.parse-failure?
								      W2718)
								     (shen/shen.parse-failure)
								     (shen/let
								      W2719
								      (shen/shen.<-out
								       W2718)
								      (shen/let
								       W2720
								       (shen/shen.in->
									W2718)
								       (shen/shen.comb
									W2720
									(append
									 (list
									  'bar!)
									 W2719)))))))))
								(shen/if
								 (shen/shen.parse-failure?
								  W2715)
								 (shen/let
								  W2721
								  (shen/let
								   W2722
								   (shen/shen.<semicolon>
								    V2680)
								   (shen/if
								    (shen/shen.parse-failure?
								     W2722)
								    (shen/shen.parse-failure)
								    (shen/let
								     W2723
								     (shen/shen.in->
								      W2722)
								     (shen/let
								      W2724
								      (shen/shen.<s-exprs>
								       W2723)
								      (shen/if
								       (shen/shen.parse-failure?
									W2724)
								       (shen/shen.parse-failure)
								       (shen/let
									W2725
									(shen/shen.<-out
									 W2724)
									(shen/let
									 W2726
									 (shen/shen.in->
									  W2724)
									 (shen/shen.comb
									  W2726
									  (append
									   (list
									    (shen/intern
									     ";"))
									   W2725)))))))))
								  (shen/if
								   (shen/shen.parse-failure?
								    W2721)
								   (shen/let
								    W2727
								    (shen/let
								     W2728
								     (shen/shen.<colon>
								      V2680)
								     (shen/if
								      (shen/shen.parse-failure?
								       W2728)
								      (shen/shen.parse-failure)
								      (shen/let
								       W2729
								       (shen/shen.in->
									W2728)
								       (shen/let
									W2730
									(shen/shen.<equal>
									 W2729)
									(shen/if
									 (shen/shen.parse-failure?
									  W2730)
									 (shen/shen.parse-failure)
									 (shen/let
									  W2731
									  (shen/shen.in->
									   W2730)
									  (shen/let
									   W2732
									   (shen/shen.<s-exprs>
									    W2731)
									   (shen/if
									    (shen/shen.parse-failure?
									     W2732)
									    (shen/shen.parse-failure)
									    (shen/let
									     W2733
									     (shen/shen.<-out
									      W2732)
									     (shen/let
									      W2734
									      (shen/shen.in->
									       W2732)
									      (shen/shen.comb
									       W2734
									       (append
										(list
										 (shen/intern
										  ":="))
										W2733))))))))))))
								    (shen/if
								     (shen/shen.parse-failure?
								      W2727)
								     (shen/let
								      W2735
								      (shen/let
								       W2736
								       (shen/shen.<colon>
									V2680)
								       (shen/if
									(shen/shen.parse-failure?
									 W2736)
									(shen/shen.parse-failure)
									(shen/let
									 W2737
									 (shen/shen.in->
									  W2736)
									 (shen/let
									  W2738
									  (shen/shen.<s-exprs>
									   W2737)
									  (shen/if
									   (shen/shen.parse-failure?
									    W2738)
									   (shen/shen.parse-failure)
									   (shen/let
									    W2739
									    (shen/shen.<-out
									     W2738)
									    (shen/let
									     W2740
									     (shen/shen.in->
									      W2738)
									     (shen/shen.comb
									      W2740
									      (append
									       (list
										(shen/intern
										 ":"))
									       W2739)))))))))
								      (shen/if
								       (shen/shen.parse-failure?
									W2735)
								       (shen/let
									W2741
									(shen/let
									 W2742
									 (shen/shen.<comma>
									  V2680)
									 (shen/if
									  (shen/shen.parse-failure?
									   W2742)
									  (shen/shen.parse-failure)
									  (shen/let
									   W2743
									   (shen/shen.in->
									    W2742)
									   (shen/let
									    W2744
									    (shen/shen.<s-exprs>
									     W2743)
									    (shen/if
									     (shen/shen.parse-failure?
									      W2744)
									     (shen/shen.parse-failure)
									     (shen/let
									      W2745
									      (shen/shen.<-out
									       W2744)
									      (shen/let
									       W2746
									       (shen/shen.in->
										W2744)
									       (shen/shen.comb
										W2746
										(append
										 (list
										  (shen/intern
										   ","))
										 W2745)))))))))
									(shen/if
									 (shen/shen.parse-failure?
									  W2741)
									 (shen/let
									  W2747
									  (shen/let
									   W2748
									   (shen/shen.<comment>
									    V2680)
									   (shen/if
									    (shen/shen.parse-failure?
									     W2748)
									    (shen/shen.parse-failure)
									    (shen/let
									     W2749
									     (shen/shen.in->
									      W2748)
									     (shen/let
									      W2750
									      (shen/shen.<s-exprs>
									       W2749)
									      (shen/if
									       (shen/shen.parse-failure?
										W2750)
									       (shen/shen.parse-failure)
									       (shen/let
										W2751
										(shen/shen.<-out
										 W2750)
										(shen/let
										 W2752
										 (shen/shen.in->
										  W2750)
										 (shen/shen.comb
										  W2752
										  W2751))))))))
									  (shen/if
									   (shen/shen.parse-failure?
									    W2747)
									   (shen/let
									    W2753
									    (shen/let
									     W2754
									     (shen/shen.<atom>
									      V2680)
									     (shen/if
									      (shen/shen.parse-failure?
									       W2754)
									      (shen/shen.parse-failure)
									      (shen/let
									       W2755
									       (shen/shen.<-out
										W2754)
									       (shen/let
										W2756
										(shen/shen.in->
										 W2754)
										(shen/let
										 W2757
										 (shen/shen.<s-exprs>
										  W2756)
										 (shen/if
										  (shen/shen.parse-failure?
										   W2757)
										  (shen/shen.parse-failure)
										  (shen/let
										   W2758
										   (shen/shen.<-out
										    W2757)
										   (shen/let
										    W2759
										    (shen/shen.in->
										     W2757)
										    (shen/shen.comb
										     W2759
										     (append
										      (list
										       W2755)
										      W2758))))))))))
									    (shen/if
									     (shen/shen.parse-failure?
									      W2753)
									     (shen/let
									      W2760
									      (shen/let
									       W2761
									       (shen/shen.<whitespaces>
										V2680)
									       (shen/if
										(shen/shen.parse-failure?
										 W2761)
										(shen/shen.parse-failure)
										(shen/let
										 W2762
										 (shen/shen.in->
										  W2761)
										 (shen/let
										  W2763
										  (shen/shen.<s-exprs>
										   W2762)
										  (shen/if
										   (shen/shen.parse-failure?
										    W2763)
										   (shen/shen.parse-failure)
										   (shen/let
										    W2764
										    (shen/shen.<-out
										     W2763)
										    (shen/let
										     W2765
										     (shen/shen.in->
										      W2763)
										     (shen/shen.comb
										      W2765
										      W2764))))))))
									      (shen/if
									       (shen/shen.parse-failure?
										W2760)
									       (shen/let
										W2766
										(shen/let
										 W2767
										 (shen/<e>
										  V2680)
										 (shen/if
										  (shen/shen.parse-failure?
										   W2767)
										  (shen/shen.parse-failure)
										  (shen/let
										   W2768
										   (shen/shen.in->
										    W2767)
										   (shen/shen.comb
										    W2768
										    nil))))
										(shen/if
										 (shen/shen.parse-failure?
										  W2766)
										 (shen/shen.parse-failure)
										 W2766))
									       W2760))
									     W2753))
									   W2747))
									 W2741))
								       W2735))
								     W2727))
								   W2721))
								 W2715))
						      W2709))
					   W2703))
				W2692))
		     W2681)))

(defun shen/shen.add-sexpr (V2769 V2770)
  (ignore V2769 V2770)
  (shen/cond
   ((shen/and (shen/cons? V2769)
	      (shen/and (shen/= '$ (shen/hd V2769))
			(shen/and (shen/cons? (nthcdr 1 V2769))
				  (shen/internal/predicate->shen
				   (null (nthcdr 2 V2769))))))
    (shen/append (shen/explode (shen/hd (nthcdr 1 V2769))) V2770))
   (shen/true (append (list V2769) V2770))))

(defun shen/shen.<lsb> (V2771)
  (ignore V2771)
  (shen/let W2772
	    (shen/if (shen/shen.hds=? V2771 91)
		     (shen/let W2773 (shen/tail V2771)
			       (shen/shen.comb W2773 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2772)
		     (shen/shen.parse-failure) W2772)))

(defun shen/shen.<rsb> (V2774)
  (ignore V2774)
  (shen/let W2775
	    (shen/if (shen/shen.hds=? V2774 93)
		     (shen/let W2776 (shen/tail V2774)
			       (shen/shen.comb W2776 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2775)
		     (shen/shen.parse-failure) W2775)))

(defun shen/shen.<s-exprs1> (V2777)
  (ignore V2777)
  (shen/let W2778
	    (shen/let W2779 (shen/shen.<s-exprs> V2777)
		      (shen/if (shen/shen.parse-failure? W2779)
			       (shen/shen.parse-failure)
			       (shen/let W2780 (shen/shen.<-out W2779)
					 (shen/let W2781
						   (shen/shen.in->
						    W2779)
						   (shen/shen.comb
						    W2781 W2780)))))
	    (shen/if (shen/shen.parse-failure? W2778)
		     (shen/shen.parse-failure) W2778)))

(defun shen/shen.<s-exprs2> (V2782)
  (ignore V2782)
  (shen/let W2783
	    (shen/let W2784 (shen/shen.<s-exprs> V2782)
		      (shen/if (shen/shen.parse-failure? W2784)
			       (shen/shen.parse-failure)
			       (shen/let W2785 (shen/shen.<-out W2784)
					 (shen/let W2786
						   (shen/shen.in->
						    W2784)
						   (shen/shen.comb
						    W2786 W2785)))))
	    (shen/if (shen/shen.parse-failure? W2783)
		     (shen/shen.parse-failure) W2783)))

(defun shen/shen.cons-form (V2788)
  (ignore V2788) (shen/cond
		  ((shen/internal/predicate->shen (null V2788)) nil)
		  ((shen/and (shen/cons? V2788)
			     (shen/and (shen/cons? (nthcdr 1 V2788))
				       (shen/and
					(shen/cons? (nthcdr 2 V2788))
					(shen/and
					 (shen/internal/predicate->shen
					  (null (nthcdr 3 V2788)))
					 (shen/=
					  (shen/hd (nthcdr 1 V2788))
					  'bar!)))))
		   (append (list 'cons (shen/hd V2788))
			   (nthcdr 2 V2788)))
		  ((shen/and (shen/cons? V2788)
			     (shen/and (shen/cons? (nthcdr 1 V2788))
				       (shen/and
					(shen/cons? (nthcdr 2 V2788))
					(shen/and
					 (shen/cons? (nthcdr 3 V2788))
					 (shen/=
					  (shen/hd (nthcdr 1 V2788))
					  'bar!)))))
		   (shen/simple-error "misapplication of |
"))
		  ((shen/cons? V2788)
		   (list 'cons (shen/hd V2788)
			 (shen/shen.cons-form (nthcdr 1 V2788))))
		  (shen/true (shen/shen.f-error 'shen.cons-form))))

(defun shen/shen.<lrb> (V2789)
  (ignore V2789)
  (shen/let W2790
	    (shen/if (shen/shen.hds=? V2789 40)
		     (shen/let W2791 (shen/tail V2789)
			       (shen/shen.comb W2791 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2790)
		     (shen/shen.parse-failure) W2790)))

(defun shen/shen.<rrb> (V2792)
  (ignore V2792)
  (shen/let W2793
	    (shen/if (shen/shen.hds=? V2792 41)
		     (shen/let W2794 (shen/tail V2792)
			       (shen/shen.comb W2794 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2793)
		     (shen/shen.parse-failure) W2793)))

(defun shen/shen.<lcurly> (V2795)
  (ignore V2795)
  (shen/let W2796
	    (shen/if (shen/shen.hds=? V2795 123)
		     (shen/let W2797 (shen/tail V2795)
			       (shen/shen.comb W2797 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2796)
		     (shen/shen.parse-failure) W2796)))

(defun shen/shen.<rcurly> (V2798)
  (ignore V2798)
  (shen/let W2799
	    (shen/if (shen/shen.hds=? V2798 125)
		     (shen/let W2800 (shen/tail V2798)
			       (shen/shen.comb W2800 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2799)
		     (shen/shen.parse-failure) W2799)))

(defun shen/shen.<bar> (V2801)
  (ignore V2801)
  (shen/let W2802
	    (shen/if (shen/shen.hds=? V2801 124)
		     (shen/let W2803 (shen/tail V2801)
			       (shen/shen.comb W2803 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2802)
		     (shen/shen.parse-failure) W2802)))

(defun shen/shen.<semicolon> (V2804)
  (ignore V2804)
  (shen/let W2805
	    (shen/if (shen/shen.hds=? V2804 59)
		     (shen/let W2806 (shen/tail V2804)
			       (shen/shen.comb W2806 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2805)
		     (shen/shen.parse-failure) W2805)))

(defun shen/shen.<colon> (V2807)
  (ignore V2807)
  (shen/let W2808
	    (shen/if (shen/shen.hds=? V2807 58)
		     (shen/let W2809 (shen/tail V2807)
			       (shen/shen.comb W2809 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2808)
		     (shen/shen.parse-failure) W2808)))

(defun shen/shen.<comma> (V2810)
  (ignore V2810)
  (shen/let W2811
	    (shen/if (shen/shen.hds=? V2810 44)
		     (shen/let W2812 (shen/tail V2810)
			       (shen/shen.comb W2812 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2811)
		     (shen/shen.parse-failure) W2811)))

(defun shen/shen.<equal> (V2813)
  (ignore V2813)
  (shen/let W2814
	    (shen/if (shen/shen.hds=? V2813 61)
		     (shen/let W2815 (shen/tail V2813)
			       (shen/shen.comb W2815 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2814)
		     (shen/shen.parse-failure) W2814)))

(defun shen/shen.<comment> (V2816)
  (ignore V2816)
  (shen/let W2817
	    (shen/let W2818 (shen/shen.<singleline> V2816)
		      (shen/if (shen/shen.parse-failure? W2818)
			       (shen/shen.parse-failure)
			       (shen/let W2819 (shen/shen.in-> W2818)
					 (shen/shen.comb W2819
							 'shen.skip))))
	    (shen/if (shen/shen.parse-failure? W2817)
		     (shen/let W2820
			       (shen/let W2821
					 (shen/shen.<multiline> V2816)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2821)
					  (shen/shen.parse-failure)
					  (shen/let W2822
						    (shen/shen.in->
						     W2821)
						    (shen/shen.comb
						     W2822 'shen.skip))))
			       (shen/if
				(shen/shen.parse-failure? W2820)
				(shen/shen.parse-failure) W2820))
		     W2817)))

(defun shen/shen.<singleline> (V2823)
  (ignore V2823)
  (shen/let W2824
	    (shen/let W2825 (shen/shen.<backslash> V2823)
		      (shen/if (shen/shen.parse-failure? W2825)
			       (shen/shen.parse-failure)
			       (shen/let W2826 (shen/shen.in-> W2825)
					 (shen/let W2827
						   (shen/shen.<backslash>
						    W2826)
						   (shen/if
						    (shen/shen.parse-failure?
						     W2827)
						    (shen/shen.parse-failure)
						    (shen/let W2828
							      (shen/shen.in->
							       W2827)
							      (shen/let
							       W2829
							       (shen/shen.<shortnatters>
								W2828)
							       (shen/if
								(shen/shen.parse-failure?
								 W2829)
								(shen/shen.parse-failure)
								(shen/let
								 W2830
								 (shen/shen.in->
								  W2829)
								 (shen/let
								  W2831
								  (shen/shen.<returns>
								   W2830)
								  (shen/if
								   (shen/shen.parse-failure?
								    W2831)
								   (shen/shen.parse-failure)
								   (shen/let
								    W2832
								    (shen/shen.in->
								     W2831)
								    (shen/shen.comb
								     W2832
								     'shen.skip)))))))))))))
	    (shen/if (shen/shen.parse-failure? W2824)
		     (shen/shen.parse-failure) W2824)))

(defun shen/shen.<backslash> (V2833)
  (ignore V2833)
  (shen/let W2834
	    (shen/if (shen/shen.hds=? V2833 92)
		     (shen/let W2835 (shen/tail V2833)
			       (shen/shen.comb W2835 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2834)
		     (shen/shen.parse-failure) W2834)))

(defun shen/shen.<shortnatters> (V2836)
  (ignore V2836)
  (shen/let W2837
	    (shen/let W2838 (shen/shen.<shortnatter> V2836)
		      (shen/if (shen/shen.parse-failure? W2838)
			       (shen/shen.parse-failure)
			       (shen/let W2839 (shen/shen.in-> W2838)
					 (shen/let W2840
						   (shen/shen.<shortnatters>
						    W2839)
						   (shen/if
						    (shen/shen.parse-failure?
						     W2840)
						    (shen/shen.parse-failure)
						    (shen/let W2841
							      (shen/shen.in->
							       W2840)
							      (shen/shen.comb
							       W2841
							       'shen.skip)))))))
	    (shen/if (shen/shen.parse-failure? W2837)
		     (shen/let W2842
			       (shen/let W2843 (shen/<e> V2836)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2843)
					  (shen/shen.parse-failure)
					  (shen/let W2844
						    (shen/shen.in->
						     W2843)
						    (shen/shen.comb
						     W2844 'shen.skip))))
			       (shen/if
				(shen/shen.parse-failure? W2842)
				(shen/shen.parse-failure) W2842))
		     W2837)))

(defun shen/shen.<shortnatter> (V2845)
  (ignore V2845)
  (shen/let W2846
	    (shen/if (shen/cons? V2845)
		     (shen/let W2847 (shen/head V2845)
			       (shen/let W2848 (shen/tail V2845)
					 (shen/if
					  (shen/not
					   (shen/shen.return? W2847))
					  (shen/shen.comb W2848
							  'shen.skip)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2846)
		     (shen/shen.parse-failure) W2846)))

(defun shen/shen.<returns> (V2849)
  (ignore V2849)
  (shen/let W2850
	    (shen/let W2851 (shen/shen.<return> V2849)
		      (shen/if (shen/shen.parse-failure? W2851)
			       (shen/shen.parse-failure)
			       (shen/let W2852 (shen/shen.in-> W2851)
					 (shen/let W2853
						   (shen/shen.<returns>
						    W2852)
						   (shen/if
						    (shen/shen.parse-failure?
						     W2853)
						    (shen/shen.parse-failure)
						    (shen/let W2854
							      (shen/shen.in->
							       W2853)
							      (shen/shen.comb
							       W2854
							       'shen.skip)))))))
	    (shen/if (shen/shen.parse-failure? W2850)
		     (shen/let W2855
			       (shen/let W2856
					 (shen/shen.<return> V2849)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2856)
					  (shen/shen.parse-failure)
					  (shen/let W2857
						    (shen/shen.in->
						     W2856)
						    (shen/shen.comb
						     W2857 'shen.skip))))
			       (shen/if
				(shen/shen.parse-failure? W2855)
				(shen/shen.parse-failure) W2855))
		     W2850)))

(defun shen/shen.<return> (V2858)
  (ignore V2858)
  (shen/let W2859
	    (shen/if (shen/cons? V2858)
		     (shen/let W2860 (shen/head V2858)
			       (shen/let W2861 (shen/tail V2858)
					 (shen/if
					  (shen/shen.return? W2860)
					  (shen/shen.comb W2861
							  'shen.skip)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2859)
		     (shen/shen.parse-failure) W2859)))

(defun shen/shen.return? (V2862)
  (ignore V2862) (shen/element? V2862 (list 9 10 13)))

(defun shen/shen.<multiline> (V2863)
  (ignore V2863)
  (shen/let W2864
	    (shen/let W2865 (shen/shen.<backslash> V2863)
		      (shen/if (shen/shen.parse-failure? W2865)
			       (shen/shen.parse-failure)
			       (shen/let W2866 (shen/shen.in-> W2865)
					 (shen/let W2867
						   (shen/shen.<times>
						    W2866)
						   (shen/if
						    (shen/shen.parse-failure?
						     W2867)
						    (shen/shen.parse-failure)
						    (shen/let W2868
							      (shen/shen.in->
							       W2867)
							      (shen/let
							       W2869
							       (shen/shen.<longnatter>
								W2868)
							       (shen/if
								(shen/shen.parse-failure?
								 W2869)
								(shen/shen.parse-failure)
								(shen/let
								 W2870
								 (shen/shen.in->
								  W2869)
								 (shen/shen.comb
								  W2870
								  'shen.skip))))))))))
	    (shen/if (shen/shen.parse-failure? W2864)
		     (shen/shen.parse-failure) W2864)))

(defun shen/shen.<times> (V2871)
  (ignore V2871)
  (shen/let W2872
	    (shen/if (shen/shen.hds=? V2871 42)
		     (shen/let W2873 (shen/tail V2871)
			       (shen/shen.comb W2873 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2872)
		     (shen/shen.parse-failure) W2872)))

(defun shen/shen.<longnatter> (V2874)
  (ignore V2874)
  (shen/let W2875
	    (shen/let W2876 (shen/shen.<comment> V2874)
		      (shen/if (shen/shen.parse-failure? W2876)
			       (shen/shen.parse-failure)
			       (shen/let W2877 (shen/shen.in-> W2876)
					 (shen/let W2878
						   (shen/shen.<longnatter>
						    W2877)
						   (shen/if
						    (shen/shen.parse-failure?
						     W2878)
						    (shen/shen.parse-failure)
						    (shen/let W2879
							      (shen/shen.in->
							       W2878)
							      (shen/shen.comb
							       W2879
							       'shen.skip)))))))
	    (shen/if (shen/shen.parse-failure? W2875)
		     (shen/let W2880
			       (shen/let W2881
					 (shen/shen.<times> V2874)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2881)
					  (shen/shen.parse-failure)
					  (shen/let W2882
						    (shen/shen.in->
						     W2881)
						    (shen/let W2883
							      (shen/shen.<backslash>
							       W2882)
							      (shen/if
							       (shen/shen.parse-failure?
								W2883)
							       (shen/shen.parse-failure)
							       (shen/let
								W2884
								(shen/shen.in->
								 W2883)
								(shen/shen.comb
								 W2884
								 'shen.skip)))))))
			       (shen/if
				(shen/shen.parse-failure? W2880)
				(shen/let W2885
					  (shen/if (shen/cons? V2874)
						   (shen/let W2886
							     (shen/tail
							      V2874)
							     (shen/let
							      W2887
							      (shen/shen.<longnatter>
							       W2886)
							      (shen/if
							       (shen/shen.parse-failure?
								W2887)
							       (shen/shen.parse-failure)
							       (shen/let
								W2888
								(shen/shen.in->
								 W2887)
								(shen/shen.comb
								 W2888
								 'shen.skip)))))
						   (shen/shen.parse-failure))
					  (shen/if
					   (shen/shen.parse-failure?
					    W2885)
					   (shen/shen.parse-failure)
					   W2885))
				W2880))
		     W2875)))

(defun shen/shen.<atom> (V2889)
  (ignore V2889)
  (shen/let W2890
	    (shen/let W2891 (shen/shen.<str> V2889)
		      (shen/if (shen/shen.parse-failure? W2891)
			       (shen/shen.parse-failure)
			       (shen/let W2892 (shen/shen.<-out W2891)
					 (shen/let W2893
						   (shen/shen.in->
						    W2891)
						   (shen/shen.comb
						    W2893 W2892)))))
	    (shen/if (shen/shen.parse-failure? W2890)
		     (shen/let W2894
			       (shen/let W2895
					 (shen/shen.<number> V2889)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2895)
					  (shen/shen.parse-failure)
					  (shen/let W2896
						    (shen/shen.<-out
						     W2895)
						    (shen/let W2897
							      (shen/shen.in->
							       W2895)
							      (shen/shen.comb
							       W2897
							       W2896)))))
			       (shen/if
				(shen/shen.parse-failure? W2894)
				(shen/let W2898
					  (shen/let W2899
						    (shen/shen.<sym>
						     V2889)
						    (shen/if
						     (shen/shen.parse-failure?
						      W2899)
						     (shen/shen.parse-failure)
						     (shen/let W2900
							       (shen/shen.<-out
								W2899)
							       (shen/let
								W2901
								(shen/shen.in->
								 W2899)
								(shen/shen.comb
								 W2901
								 (shen/if
								  (shen/=
								   W2900
								   "<>")
								  (list
								   'vector
								   0)
								  (shen/intern
								   W2900)))))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W2898)
					   (shen/shen.parse-failure)
					   W2898))
				W2894))
		     W2890)))

(defun shen/shen.<sym> (V2902)
  (ignore V2902)
  (shen/let W2903
	    (shen/let W2904 (shen/shen.<alpha> V2902)
		      (shen/if (shen/shen.parse-failure? W2904)
			       (shen/shen.parse-failure)
			       (shen/let W2905 (shen/shen.<-out W2904)
					 (shen/let W2906
						   (shen/shen.in->
						    W2904)
						   (shen/let W2907
							     (shen/shen.<alphanums>
							      W2906)
							     (shen/if
							      (shen/shen.parse-failure?
							       W2907)
							      (shen/shen.parse-failure)
							      (shen/let
							       W2908
							       (shen/shen.<-out
								W2907)
							       (shen/let
								W2909
								(shen/shen.in->
								 W2907)
								(shen/shen.comb
								 W2909
								 (shen/cn
								  W2905
								  W2908))))))))))
	    (shen/if (shen/shen.parse-failure? W2903)
		     (shen/shen.parse-failure) W2903)))

(defun shen/shen.<alpha> (V2910)
  (ignore V2910)
  (shen/let W2911
	    (shen/if (shen/cons? V2910)
		     (shen/let W2912 (shen/head V2910)
			       (shen/let W2913 (shen/tail V2910)
					 (shen/if
					  (shen/shen.alpha? W2912)
					  (shen/shen.comb W2913
							  (shen/n->string
							   W2912))
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2911)
		     (shen/shen.parse-failure) W2911)))

(defun shen/shen.alpha? (V2914)
  (ignore V2914)
  (shen/or (shen/shen.lowercase? V2914)
	   (shen/or (shen/shen.uppercase? V2914)
		    (shen/shen.misc? V2914))))

(defun shen/shen.lowercase? (V2915)
  (ignore V2915) (shen/and (shen/>= V2915 97) (shen/<= V2915 122)))

(defun shen/shen.uppercase? (V2916)
  (ignore V2916) (shen/and (shen/>= V2916 65) (shen/<= V2916 90)))

(defun shen/shen.misc? (V2917)
  (ignore V2917)
  (shen/element? V2917
		 (list 61 45 42 47 43 95 63 36 33 64 126 46 62 60 38
		       37 39 35 96)))

(defun shen/shen.<alphanums> (V2918)
  (ignore V2918)
  (shen/let W2919
	    (shen/let W2920 (shen/shen.<alphanum> V2918)
		      (shen/if (shen/shen.parse-failure? W2920)
			       (shen/shen.parse-failure)
			       (shen/let W2921 (shen/shen.<-out W2920)
					 (shen/let W2922
						   (shen/shen.in->
						    W2920)
						   (shen/let W2923
							     (shen/shen.<alphanums>
							      W2922)
							     (shen/if
							      (shen/shen.parse-failure?
							       W2923)
							      (shen/shen.parse-failure)
							      (shen/let
							       W2924
							       (shen/shen.<-out
								W2923)
							       (shen/let
								W2925
								(shen/shen.in->
								 W2923)
								(shen/shen.comb
								 W2925
								 (shen/cn
								  W2921
								  W2924))))))))))
	    (shen/if (shen/shen.parse-failure? W2919)
		     (shen/let W2926
			       (shen/let W2927 (shen/<e> V2918)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2927)
					  (shen/shen.parse-failure)
					  (shen/let W2928
						    (shen/shen.in->
						     W2927)
						    (shen/shen.comb
						     W2928 ""))))
			       (shen/if
				(shen/shen.parse-failure? W2926)
				(shen/shen.parse-failure) W2926))
		     W2919)))

(defun shen/shen.<alphanum> (V2929)
  (ignore V2929)
  (shen/let W2930
	    (shen/let W2931 (shen/shen.<alpha> V2929)
		      (shen/if (shen/shen.parse-failure? W2931)
			       (shen/shen.parse-failure)
			       (shen/let W2932 (shen/shen.<-out W2931)
					 (shen/let W2933
						   (shen/shen.in->
						    W2931)
						   (shen/shen.comb
						    W2933 W2932)))))
	    (shen/if (shen/shen.parse-failure? W2930)
		     (shen/let W2934
			       (shen/let W2935
					 (shen/shen.<numeral> V2929)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2935)
					  (shen/shen.parse-failure)
					  (shen/let W2936
						    (shen/shen.<-out
						     W2935)
						    (shen/let W2937
							      (shen/shen.in->
							       W2935)
							      (shen/shen.comb
							       W2937
							       W2936)))))
			       (shen/if
				(shen/shen.parse-failure? W2934)
				(shen/shen.parse-failure) W2934))
		     W2930)))

(defun shen/shen.<numeral> (V2938)
  (ignore V2938)
  (shen/let W2939
	    (shen/if (shen/cons? V2938)
		     (shen/let W2940 (shen/head V2938)
			       (shen/let W2941 (shen/tail V2938)
					 (shen/if
					  (shen/shen.digit? W2940)
					  (shen/shen.comb W2941
							  (shen/n->string
							   W2940))
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2939)
		     (shen/shen.parse-failure) W2939)))

(defun shen/shen.digit? (V2942)
  (ignore V2942) (shen/and (shen/>= V2942 48) (shen/<= V2942 57)))

(defun shen/shen.<str> (V2943)
  (ignore V2943)
  (shen/let W2944
	    (shen/let W2945 (shen/shen.<dbq> V2943)
		      (shen/if (shen/shen.parse-failure? W2945)
			       (shen/shen.parse-failure)
			       (shen/let W2946 (shen/shen.in-> W2945)
					 (shen/let W2947
						   (shen/shen.<strcontents>
						    W2946)
						   (shen/if
						    (shen/shen.parse-failure?
						     W2947)
						    (shen/shen.parse-failure)
						    (shen/let W2948
							      (shen/shen.<-out
							       W2947)
							      (shen/let
							       W2949
							       (shen/shen.in->
								W2947)
							       (shen/let
								W2950
								(shen/shen.<dbq>
								 W2949)
								(shen/if
								 (shen/shen.parse-failure?
								  W2950)
								 (shen/shen.parse-failure)
								 (shen/let
								  W2951
								  (shen/shen.in->
								   W2950)
								  (shen/shen.comb
								   W2951
								   W2948)))))))))))
	    (shen/if (shen/shen.parse-failure? W2944)
		     (shen/shen.parse-failure) W2944)))

(defun shen/shen.<dbq> (V2952)
  (ignore V2952)
  (shen/let W2953
	    (shen/if (shen/shen.hds=? V2952 34)
		     (shen/let W2954 (shen/tail V2952)
			       (shen/shen.comb W2954 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2953)
		     (shen/shen.parse-failure) W2953)))

(defun shen/shen.<strcontents> (V2955)
  (ignore V2955)
  (shen/let W2956
	    (shen/let W2957 (shen/shen.<strc> V2955)
		      (shen/if (shen/shen.parse-failure? W2957)
			       (shen/shen.parse-failure)
			       (shen/let W2958 (shen/shen.<-out W2957)
					 (shen/let W2959
						   (shen/shen.in->
						    W2957)
						   (shen/let W2960
							     (shen/shen.<strcontents>
							      W2959)
							     (shen/if
							      (shen/shen.parse-failure?
							       W2960)
							      (shen/shen.parse-failure)
							      (shen/let
							       W2961
							       (shen/shen.<-out
								W2960)
							       (shen/let
								W2962
								(shen/shen.in->
								 W2960)
								(shen/shen.comb
								 W2962
								 (shen/cn
								  W2958
								  W2961))))))))))
	    (shen/if (shen/shen.parse-failure? W2956)
		     (shen/let W2963
			       (shen/let W2964 (shen/<e> V2955)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2964)
					  (shen/shen.parse-failure)
					  (shen/let W2965
						    (shen/shen.in->
						     W2964)
						    (shen/shen.comb
						     W2965 ""))))
			       (shen/if
				(shen/shen.parse-failure? W2963)
				(shen/shen.parse-failure) W2963))
		     W2956)))

(defun shen/shen.<strc> (V2966)
  (ignore V2966)
  (shen/let W2967
	    (shen/let W2968 (shen/shen.<control> V2966)
		      (shen/if (shen/shen.parse-failure? W2968)
			       (shen/shen.parse-failure)
			       (shen/let W2969 (shen/shen.<-out W2968)
					 (shen/let W2970
						   (shen/shen.in->
						    W2968)
						   (shen/shen.comb
						    W2970 W2969)))))
	    (shen/if (shen/shen.parse-failure? W2967)
		     (shen/let W2971
			       (shen/let W2972
					 (shen/shen.<notdbq> V2966)
					 (shen/if
					  (shen/shen.parse-failure?
					   W2972)
					  (shen/shen.parse-failure)
					  (shen/let W2973
						    (shen/shen.<-out
						     W2972)
						    (shen/let W2974
							      (shen/shen.in->
							       W2972)
							      (shen/shen.comb
							       W2974
							       W2973)))))
			       (shen/if
				(shen/shen.parse-failure? W2971)
				(shen/shen.parse-failure) W2971))
		     W2967)))

(defun shen/shen.<control> (V2975)
  (ignore V2975)
  (shen/let W2976
	    (shen/let W2977 (shen/shen.<lowC> V2975)
		      (shen/if (shen/shen.parse-failure? W2977)
			       (shen/shen.parse-failure)
			       (shen/let W2978 (shen/shen.in-> W2977)
					 (shen/let W2979
						   (shen/shen.<hash>
						    W2978)
						   (shen/if
						    (shen/shen.parse-failure?
						     W2979)
						    (shen/shen.parse-failure)
						    (shen/let W2980
							      (shen/shen.in->
							       W2979)
							      (shen/let
							       W2981
							       (shen/shen.<integer>
								W2980)
							       (shen/if
								(shen/shen.parse-failure?
								 W2981)
								(shen/shen.parse-failure)
								(shen/let
								 W2982
								 (shen/shen.<-out
								  W2981)
								 (shen/let
								  W2983
								  (shen/shen.in->
								   W2981)
								  (shen/let
								   W2984
								   (shen/shen.<semicolon>
								    W2983)
								   (shen/if
								    (shen/shen.parse-failure?
								     W2984)
								    (shen/shen.parse-failure)
								    (shen/let
								     W2985
								     (shen/shen.in->
								      W2984)
								     (shen/shen.comb
								      W2985
								      (shen/n->string
								       W2982)))))))))))))))
	    (shen/if (shen/shen.parse-failure? W2976)
		     (shen/shen.parse-failure) W2976)))

(defun shen/shen.<notdbq> (V2986)
  (ignore V2986)
  (shen/let W2987
	    (shen/if (shen/cons? V2986)
		     (shen/let W2988 (shen/head V2986)
			       (shen/let W2989 (shen/tail V2986)
					 (shen/if
					  (shen/not (shen/= W2988 34))
					  (shen/shen.comb W2989
							  (shen/n->string
							   W2988))
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2987)
		     (shen/shen.parse-failure) W2987)))

(defun shen/shen.<lowC> (V2990)
  (ignore V2990)
  (shen/let W2991
	    (shen/if (shen/shen.hds=? V2990 99)
		     (shen/let W2992 (shen/tail V2990)
			       (shen/shen.comb W2992 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2991)
		     (shen/shen.parse-failure) W2991)))

(defun shen/shen.<hash> (V2993)
  (ignore V2993)
  (shen/let W2994
	    (shen/if (shen/shen.hds=? V2993 35)
		     (shen/let W2995 (shen/tail V2993)
			       (shen/shen.comb W2995 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W2994)
		     (shen/shen.parse-failure) W2994)))

(defun shen/shen.<number> (V2996)
  (ignore V2996)
  (shen/let W2997
	    (shen/let W2998 (shen/shen.<minus> V2996)
		      (shen/if (shen/shen.parse-failure? W2998)
			       (shen/shen.parse-failure)
			       (shen/let W2999 (shen/shen.in-> W2998)
					 (shen/let W3000
						   (shen/shen.<number>
						    W2999)
						   (shen/if
						    (shen/shen.parse-failure?
						     W3000)
						    (shen/shen.parse-failure)
						    (shen/let W3001
							      (shen/shen.<-out
							       W3000)
							      (shen/let
							       W3002
							       (shen/shen.in->
								W3000)
							       (shen/shen.comb
								W3002
								(shen/-
								 0
								 W3001)))))))))
	    (shen/if (shen/shen.parse-failure? W2997)
		     (shen/let W3003
			       (shen/let W3004
					 (shen/shen.<plus> V2996)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3004)
					  (shen/shen.parse-failure)
					  (shen/let W3005
						    (shen/shen.in->
						     W3004)
						    (shen/let W3006
							      (shen/shen.<number>
							       W3005)
							      (shen/if
							       (shen/shen.parse-failure?
								W3006)
							       (shen/shen.parse-failure)
							       (shen/let
								W3007
								(shen/shen.<-out
								 W3006)
								(shen/let
								 W3008
								 (shen/shen.in->
								  W3006)
								 (shen/shen.comb
								  W3008
								  W3007))))))))
			       (shen/if
				(shen/shen.parse-failure? W3003)
				(shen/let W3009
					  (shen/let W3010
						    (shen/shen.<e-number>
						     V2996)
						    (shen/if
						     (shen/shen.parse-failure?
						      W3010)
						     (shen/shen.parse-failure)
						     (shen/let W3011
							       (shen/shen.<-out
								W3010)
							       (shen/let
								W3012
								(shen/shen.in->
								 W3010)
								(shen/shen.comb
								 W3012
								 W3011)))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W3009)
					   (shen/let W3013
						     (shen/let W3014
							       (shen/shen.<float>
								V2996)
							       (shen/if
								(shen/shen.parse-failure?
								 W3014)
								(shen/shen.parse-failure)
								(shen/let
								 W3015
								 (shen/shen.<-out
								  W3014)
								 (shen/let
								  W3016
								  (shen/shen.in->
								   W3014)
								  (shen/shen.comb
								   W3016
								   W3015)))))
						     (shen/if
						      (shen/shen.parse-failure?
						       W3013)
						      (shen/let W3017
								(shen/let
								 W3018
								 (shen/shen.<integer>
								  V2996)
								 (shen/if
								  (shen/shen.parse-failure?
								   W3018)
								  (shen/shen.parse-failure)
								  (shen/let
								   W3019
								   (shen/shen.<-out
								    W3018)
								   (shen/let
								    W3020
								    (shen/shen.in->
								     W3018)
								    (shen/shen.comb
								     W3020
								     W3019)))))
								(shen/if
								 (shen/shen.parse-failure?
								  W3017)
								 (shen/shen.parse-failure)
								 W3017))
						      W3013))
					   W3009))
				W3003))
		     W2997)))

(defun shen/shen.<minus> (V3021)
  (ignore V3021)
  (shen/let W3022
	    (shen/if (shen/shen.hds=? V3021 45)
		     (shen/let W3023 (shen/tail V3021)
			       (shen/shen.comb W3023 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3022)
		     (shen/shen.parse-failure) W3022)))

(defun shen/shen.<plus> (V3024)
  (ignore V3024)
  (shen/let W3025
	    (shen/if (shen/shen.hds=? V3024 43)
		     (shen/let W3026 (shen/tail V3024)
			       (shen/shen.comb W3026 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3025)
		     (shen/shen.parse-failure) W3025)))

(defun shen/shen.<integer> (V3027)
  (ignore V3027)
  (shen/let W3028
	    (shen/let W3029 (shen/shen.<digits> V3027)
		      (shen/if (shen/shen.parse-failure? W3029)
			       (shen/shen.parse-failure)
			       (shen/let W3030 (shen/shen.<-out W3029)
					 (shen/let W3031
						   (shen/shen.in->
						    W3029)
						   (shen/shen.comb
						    W3031
						    (shen/shen.compute-integer
						     W3030))))))
	    (shen/if (shen/shen.parse-failure? W3028)
		     (shen/shen.parse-failure) W3028)))

(defun shen/shen.<digits> (V3032)
  (ignore V3032)
  (shen/let W3033
	    (shen/let W3034 (shen/shen.<digit> V3032)
		      (shen/if (shen/shen.parse-failure? W3034)
			       (shen/shen.parse-failure)
			       (shen/let W3035 (shen/shen.<-out W3034)
					 (shen/let W3036
						   (shen/shen.in->
						    W3034)
						   (shen/let W3037
							     (shen/shen.<digits>
							      W3036)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3037)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3038
							       (shen/shen.<-out
								W3037)
							       (shen/let
								W3039
								(shen/shen.in->
								 W3037)
								(shen/shen.comb
								 W3039
								 (append
								  (list
								   W3035)
								  W3038))))))))))
	    (shen/if (shen/shen.parse-failure? W3033)
		     (shen/let W3040
			       (shen/let W3041
					 (shen/shen.<digit> V3032)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3041)
					  (shen/shen.parse-failure)
					  (shen/let W3042
						    (shen/shen.<-out
						     W3041)
						    (shen/let W3043
							      (shen/shen.in->
							       W3041)
							      (shen/shen.comb
							       W3043
							       (list
								W3042))))))
			       (shen/if
				(shen/shen.parse-failure? W3040)
				(shen/shen.parse-failure) W3040))
		     W3033)))

(defun shen/shen.<digit> (V3044)
  (ignore V3044)
  (shen/let W3045
	    (shen/if (shen/cons? V3044)
		     (shen/let W3046 (shen/head V3044)
			       (shen/let W3047 (shen/tail V3044)
					 (shen/if
					  (shen/shen.digit? W3046)
					  (shen/shen.comb W3047
							  (shen/shen.byte->digit
							   W3046))
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3045)
		     (shen/shen.parse-failure) W3045)))

(defun shen/shen.byte->digit (V3048) (ignore V3048) (shen/- V3048 48))

(defun shen/shen.compute-integer (V3049)
  (ignore V3049) (shen/shen.compute-integer-h (shen/reverse V3049) 0))

(defun shen/shen.compute-integer-h (V3052 V3053)
  (ignore V3052 V3053)
  (shen/cond ((shen/internal/predicate->shen (null V3052)) 0)
	     ((shen/cons? V3052)
	      (shen/+
	       (shen/* (shen/shen.expt 10 V3053) (shen/hd V3052))
	       (shen/shen.compute-integer-h (nthcdr 1 V3052)
					    (1+ V3053))))
	     (shen/true (shen/shen.f-error 'shen.compute-integer-h))))

(defun shen/shen.expt (V3056 V3057)
  (ignore V3056 V3057)
  (shen/cond ((shen/= 0 V3057) 1)
	     ((shen/> V3057 0)
	      (shen/* V3056 (shen/shen.expt V3056 (shen/- V3057 1))))
	     (shen/true
	      (shen// (shen/shen.expt V3056 (1+ V3057)) V3056))))

(defun shen/shen.<float> (V3058)
  (ignore V3058)
  (shen/let W3059
	    (shen/let W3060 (shen/shen.<integer> V3058)
		      (shen/if (shen/shen.parse-failure? W3060)
			       (shen/shen.parse-failure)
			       (shen/let W3061 (shen/shen.<-out W3060)
					 (shen/let W3062
						   (shen/shen.in->
						    W3060)
						   (shen/let W3063
							     (shen/shen.<stop>
							      W3062)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3063)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3064
							       (shen/shen.in->
								W3063)
							       (shen/let
								W3065
								(shen/shen.<fraction>
								 W3064)
								(shen/if
								 (shen/shen.parse-failure?
								  W3065)
								 (shen/shen.parse-failure)
								 (shen/let
								  W3066
								  (shen/shen.<-out
								   W3065)
								  (shen/let
								   W3067
								   (shen/shen.in->
								    W3065)
								   (shen/shen.comb
								    W3067
								    (shen/+
								     W3061
								     W3066)))))))))))))
	    (shen/if (shen/shen.parse-failure? W3059)
		     (shen/let W3068
			       (shen/let W3069
					 (shen/shen.<stop> V3058)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3069)
					  (shen/shen.parse-failure)
					  (shen/let W3070
						    (shen/shen.in->
						     W3069)
						    (shen/let W3071
							      (shen/shen.<fraction>
							       W3070)
							      (shen/if
							       (shen/shen.parse-failure?
								W3071)
							       (shen/shen.parse-failure)
							       (shen/let
								W3072
								(shen/shen.<-out
								 W3071)
								(shen/let
								 W3073
								 (shen/shen.in->
								  W3071)
								 (shen/shen.comb
								  W3073
								  W3072))))))))
			       (shen/if
				(shen/shen.parse-failure? W3068)
				(shen/shen.parse-failure) W3068))
		     W3059)))

(defun shen/shen.<stop> (V3074)
  (ignore V3074)
  (shen/let W3075
	    (shen/if (shen/shen.hds=? V3074 46)
		     (shen/let W3076 (shen/tail V3074)
			       (shen/shen.comb W3076 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3075)
		     (shen/shen.parse-failure) W3075)))

(defun shen/shen.<fraction> (V3077)
  (ignore V3077)
  (shen/let W3078
	    (shen/let W3079 (shen/shen.<digits> V3077)
		      (shen/if (shen/shen.parse-failure? W3079)
			       (shen/shen.parse-failure)
			       (shen/let W3080 (shen/shen.<-out W3079)
					 (shen/let W3081
						   (shen/shen.in->
						    W3079)
						   (shen/shen.comb
						    W3081
						    (shen/shen.compute-fraction
						     W3080))))))
	    (shen/if (shen/shen.parse-failure? W3078)
		     (shen/shen.parse-failure) W3078)))

(defun shen/shen.compute-fraction (V3082)
  (ignore V3082) (shen/shen.compute-fraction-h V3082 -1))

(defun shen/shen.compute-fraction-h (V3085 V3086)
  (ignore V3085 V3086)
  (shen/cond ((shen/internal/predicate->shen (null V3085)) 0)
	     ((shen/cons? V3085)
	      (shen/+
	       (shen/* (shen/shen.expt 10 V3086) (shen/hd V3085))
	       (shen/shen.compute-fraction-h (nthcdr 1 V3085)
					     (shen/- V3086 1))))
	     (shen/true (shen/shen.f-error 'shen.compute-fraction-h))))

(defun shen/shen.<e-number> (V3087)
  (ignore V3087)
  (shen/let W3088
	    (shen/let W3089 (shen/shen.<float> V3087)
		      (shen/if (shen/shen.parse-failure? W3089)
			       (shen/shen.parse-failure)
			       (shen/let W3090 (shen/shen.<-out W3089)
					 (shen/let W3091
						   (shen/shen.in->
						    W3089)
						   (shen/let W3092
							     (shen/shen.<lowE>
							      W3091)
							     (shen/if
							      (shen/shen.parse-failure?
							       W3092)
							      (shen/shen.parse-failure)
							      (shen/let
							       W3093
							       (shen/shen.in->
								W3092)
							       (shen/let
								W3094
								(shen/shen.<log10>
								 W3093)
								(shen/if
								 (shen/shen.parse-failure?
								  W3094)
								 (shen/shen.parse-failure)
								 (shen/let
								  W3095
								  (shen/shen.<-out
								   W3094)
								  (shen/let
								   W3096
								   (shen/shen.in->
								    W3094)
								   (shen/shen.comb
								    W3096
								    (shen/shen.compute-E
								     W3090
								     W3095)))))))))))))
	    (shen/if (shen/shen.parse-failure? W3088)
		     (shen/let W3097
			       (shen/let W3098
					 (shen/shen.<integer> V3087)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3098)
					  (shen/shen.parse-failure)
					  (shen/let W3099
						    (shen/shen.<-out
						     W3098)
						    (shen/let W3100
							      (shen/shen.in->
							       W3098)
							      (shen/let
							       W3101
							       (shen/shen.<lowE>
								W3100)
							       (shen/if
								(shen/shen.parse-failure?
								 W3101)
								(shen/shen.parse-failure)
								(shen/let
								 W3102
								 (shen/shen.in->
								  W3101)
								 (shen/let
								  W3103
								  (shen/shen.<log10>
								   W3102)
								  (shen/if
								   (shen/shen.parse-failure?
								    W3103)
								   (shen/shen.parse-failure)
								   (shen/let
								    W3104
								    (shen/shen.<-out
								     W3103)
								    (shen/let
								     W3105
								     (shen/shen.in->
								      W3103)
								     (shen/shen.comb
								      W3105
								      (shen/shen.compute-E
								       W3099
								       W3104)))))))))))))
			       (shen/if
				(shen/shen.parse-failure? W3097)
				(shen/shen.parse-failure) W3097))
		     W3088)))

(defun shen/shen.<log10> (V3106)
  (ignore V3106)
  (shen/let W3107
	    (shen/let W3108 (shen/shen.<plus> V3106)
		      (shen/if (shen/shen.parse-failure? W3108)
			       (shen/shen.parse-failure)
			       (shen/let W3109 (shen/shen.in-> W3108)
					 (shen/let W3110
						   (shen/shen.<log10>
						    W3109)
						   (shen/if
						    (shen/shen.parse-failure?
						     W3110)
						    (shen/shen.parse-failure)
						    (shen/let W3111
							      (shen/shen.<-out
							       W3110)
							      (shen/let
							       W3112
							       (shen/shen.in->
								W3110)
							       (shen/shen.comb
								W3112
								W3111))))))))
	    (shen/if (shen/shen.parse-failure? W3107)
		     (shen/let W3113
			       (shen/let W3114
					 (shen/shen.<minus> V3106)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3114)
					  (shen/shen.parse-failure)
					  (shen/let W3115
						    (shen/shen.in->
						     W3114)
						    (shen/let W3116
							      (shen/shen.<log10>
							       W3115)
							      (shen/if
							       (shen/shen.parse-failure?
								W3116)
							       (shen/shen.parse-failure)
							       (shen/let
								W3117
								(shen/shen.<-out
								 W3116)
								(shen/let
								 W3118
								 (shen/shen.in->
								  W3116)
								 (shen/shen.comb
								  W3118
								  (shen/-
								   0
								   W3117)))))))))
			       (shen/if
				(shen/shen.parse-failure? W3113)
				(shen/let W3119
					  (shen/let W3120
						    (shen/shen.<integer>
						     V3106)
						    (shen/if
						     (shen/shen.parse-failure?
						      W3120)
						     (shen/shen.parse-failure)
						     (shen/let W3121
							       (shen/shen.<-out
								W3120)
							       (shen/let
								W3122
								(shen/shen.in->
								 W3120)
								(shen/shen.comb
								 W3122
								 W3121)))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W3119)
					   (shen/shen.parse-failure)
					   W3119))
				W3113))
		     W3107)))

(defun shen/shen.<lowE> (V3123)
  (ignore V3123)
  (shen/let W3124
	    (shen/if (shen/shen.hds=? V3123 101)
		     (shen/let W3125 (shen/tail V3123)
			       (shen/shen.comb W3125 'shen.skip))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3124)
		     (shen/shen.parse-failure) W3124)))

(defun shen/shen.compute-E (V3126 V3127)
  (ignore V3126 V3127) (shen/* V3126 (shen/shen.expt 10 V3127)))

(defun shen/shen.<whitespaces> (V3128)
  (ignore V3128)
  (shen/let W3129
	    (shen/let W3130 (shen/shen.<whitespace> V3128)
		      (shen/if (shen/shen.parse-failure? W3130)
			       (shen/shen.parse-failure)
			       (shen/let W3131 (shen/shen.in-> W3130)
					 (shen/let W3132
						   (shen/shen.<whitespaces>
						    W3131)
						   (shen/if
						    (shen/shen.parse-failure?
						     W3132)
						    (shen/shen.parse-failure)
						    (shen/let W3133
							      (shen/shen.in->
							       W3132)
							      (shen/shen.comb
							       W3133
							       'shen.skip)))))))
	    (shen/if (shen/shen.parse-failure? W3129)
		     (shen/let W3134
			       (shen/let W3135
					 (shen/shen.<whitespace> V3128)
					 (shen/if
					  (shen/shen.parse-failure?
					   W3135)
					  (shen/shen.parse-failure)
					  (shen/let W3136
						    (shen/shen.in->
						     W3135)
						    (shen/shen.comb
						     W3136 'shen.skip))))
			       (shen/if
				(shen/shen.parse-failure? W3134)
				(shen/shen.parse-failure) W3134))
		     W3129)))

(defun shen/shen.<whitespace> (V3137)
  (ignore V3137)
  (shen/let W3138
	    (shen/if (shen/cons? V3137)
		     (shen/let W3139 (shen/head V3137)
			       (shen/let W3140 (shen/tail V3137)
					 (shen/if
					  (shen/shen.whitespace? W3139)
					  (shen/shen.comb W3140
							  'shen.skip)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W3138)
		     (shen/shen.parse-failure) W3138)))

(defun shen/shen.whitespace? (V3143)
  (ignore V3143)
  (shen/cond ((shen/= 32 V3143) 'true) ((shen/= 13 V3143) 'true)
	     ((shen/= 10 V3143) 'true) ((shen/= 9 V3143) 'true)
	     (shen/true 'false)))

(defun shen/shen.register-source-form (V3146 V3147)
  (ignore V3146 V3147) (shen/cond
			((shen/and (shen/symbol? V3146)
				   (shen/and
				    (shen/not (shen/variable? V3146))
				    (shen/not (shen/= V3146 'package))))
			 (shen/do
			  (shen/set 'shen.*source-form-handlers*
				    (shen/shen.update-assoc V3146
							    V3147
							    (shen/value
							     'shen.*source-form-handlers*)))
			  V3146))
			(shen/true (shen/simple-error (shen/cn
						       "invalid source-form head: "
						       (shen/shen.app
							V3146 "
"
							'shen.s))))))

(defun shen/shen.unregister-source-form (V3148)
  (ignore V3148)
  (shen/do
   (shen/set 'shen.*source-form-handlers*
	     (shen/remove
	      (shen/assoc V3148
			  (shen/value 'shen.*source-form-handlers*))
	      (shen/value 'shen.*source-form-handlers*)))
   V3148))

(defun shen/shen.source-form-handler (V3155 V3156)
  (ignore V3155 V3156)
  (shen/cond ((shen/cons? V3155) (shen/assoc (shen/hd V3155) V3156))
	     (shen/true nil)))

(defun shen/shen.source-form-expansion (V3159 V3160)
  (ignore V3159 V3160) (shen/cond ((shen/cons? V3160) (shen/let W3161
								(shen/internal/apply-function-expression
								 (nthcdr
								  1
								  V3160)
								 (list
								  V3159))
								(shen/if
								 (shen/shen.source-form-list?
								  W3161)
								 W3161
								 (shen/simple-error
								  (shen/cn
								   "source-form handler must return a list of forms: "
								   (shen/shen.app
								    V3159
								    "
"
								    'shen.s))))))
				  (shen/true
				   (shen/shen.f-error
				    'shen.source-form-expansion))))

(defun shen/shen.source-form-list? (V3166)
  (ignore V3166)
  (cl-flet
      ((tail-trampoline (V3166) (ignore V3166)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V3166)) 'true)
	  ((shen/cons? V3166) (vector (list (nthcdr 1 V3166))))
	  (shen/true 'false))))
    (let ((result (funcall #'tail-trampoline V3166)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.unpackage&macroexpand (V3167)
  (ignore V3167)
  (cl-flet
      ((tail-trampoline (V3167) (ignore V3167)
	 (shen/cond ((shen/internal/predicate->shen (null V3167)) nil)
		    ((shen/and (shen/cons? V3167)
			       (shen/shen.packaged? (shen/hd V3167)))
		     (vector
		      (list
		       (shen/append
			(shen/shen.unpackage (shen/hd V3167))
			(nthcdr 1 V3167)))))
		    ((shen/cons? V3167)
		     (shen/let W3168
			       (shen/shen.source-form-handler
				(shen/hd V3167)
				(shen/value
				 'shen.*source-form-handlers*))
			       (shen/if (shen/cons? W3168)
					(vector
					 (list
					  (shen/append
					   (shen/shen.source-form-expansion
					    (shen/hd V3167) W3168)
					   (nthcdr 1 V3167))))
					(shen/let W3169
						  (shen/macroexpand
						   (shen/hd V3167))
						  (shen/if
						   (shen/or
						    (shen/shen.packaged?
						     W3169)
						    (shen/cons?
						     (shen/shen.source-form-handler
						      W3169
						      (shen/value
						       'shen.*source-form-handlers*))))
						   (vector
						    (list
						     (append
						      (list W3169)
						      (nthcdr 1 V3167))))
						   (append
						    (list W3169)
						    (shen/shen.unpackage&macroexpand
						     (nthcdr 1 V3167))))))))
		    (shen/true
		     (shen/shen.f-error 'shen.unpackage&macroexpand)))))
    (let ((result (funcall #'tail-trampoline V3167)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.packaged? (V3172)
  (ignore V3172)
  (shen/cond
   ((shen/and (shen/cons? V3172)
	      (shen/and (shen/= 'package (shen/hd V3172))
			(shen/and (shen/cons? (nthcdr 1 V3172))
				  (shen/cons? (nthcdr 2 V3172)))))
    'true)
   (shen/true 'false)))

(defun shen/shen.unpackage (V3175)
  (ignore V3175)
  (shen/cond
   ((shen/and (shen/cons? V3175)
	      (shen/and (shen/= 'package (shen/hd V3175))
			(shen/and (shen/cons? (nthcdr 1 V3175))
				  (shen/and
				   (shen/= 'null
					   (shen/hd (nthcdr 1 V3175)))
				   (shen/cons? (nthcdr 2 V3175))))))
    (nthcdr 3 V3175))
   ((shen/and (shen/cons? V3175)
	      (shen/and (shen/= 'package (shen/hd V3175))
			(shen/and (shen/cons? (nthcdr 1 V3175))
				  (shen/cons? (nthcdr 2 V3175)))))
    (shen/let W3176 (shen/eval (shen/hd (nthcdr 2 V3175)))
	      (shen/let W3177
			(shen/shen.package-symbols
			 (shen/str (shen/hd (nthcdr 1 V3175))) W3176
			 (nthcdr 3 V3175))
			(shen/let W3178
				  (shen/shen.record-external
				   (shen/hd (nthcdr 1 V3175)) W3176)
				  (shen/let W3179
					    (shen/shen.record-internal
					     (shen/hd (nthcdr 1 V3175))
					     W3176 (nthcdr 3 V3175))
					    W3177)))))
   (shen/true (shen/shen.f-error 'shen.unpackage))))

(defun shen/shen.record-internal (V3180 V3181 V3182)
  (ignore V3180 V3181 V3182)
  (shen/let W3183
	    (shen/trap-error
	     (shen/get V3180 'shen.internal-symbols
		       (shen/value '*property-vector*))
	     (shen/lambda Z3184 nil))
	    (shen/let W3185
		      (shen/shen.internal-symbols (shen/str V3180)
						  V3181 V3182)
		      (shen/put V3180 'shen.internal-symbols
				(shen/union W3185 W3183)
				(shen/value '*property-vector*)))))

(defun shen/shen.internal-symbols (V3192 V3193 V3194)
  (ignore V3192 V3193 V3194)
  (shen/cond
   ((shen/cons? V3194)
    (shen/union
     (shen/shen.internal-symbols V3192 V3193 (shen/hd V3194))
     (shen/shen.internal-symbols V3192 V3193 (nthcdr 1 V3194))))
   ((shen/shen.internal? V3194 V3192 V3193)
    (list (shen/shen.intern-in-package V3192 V3194)))
   (shen/true nil)))

(defun shen/shen.record-external (V3195 V3196)
  (ignore V3195 V3196)
  (shen/let W3197
	    (shen/trap-error
	     (shen/get V3195 'shen.external-symbols
		       (shen/value '*property-vector*))
	     (shen/lambda Z3198 nil))
	    (shen/put V3195 'shen.external-symbols
		      (shen/union V3196 W3197)
		      (shen/value '*property-vector*))))

(defun shen/shen.package-symbols (V3203 V3204 V3205)
  (ignore V3203 V3204 V3205)
  (shen/cond
   ((shen/cons? V3205)
    (shen/map
     (shen/lambda Z3206 (shen/shen.package-symbols V3203 V3204 Z3206))
     V3205))
   ((shen/shen.internal? V3205 V3203 V3204)
    (shen/shen.intern-in-package V3203 V3205))
   (shen/true V3205)))

(defun shen/shen.intern-in-package (V3207 V3208)
  (ignore V3207 V3208)
  (shen/intern (concat (concat V3207 ".") (shen/str V3208))))

(defun shen/shen.internal? (V3209 V3210 V3211)
  (ignore V3209 V3210 V3211)
  (shen/and (shen/not (shen/element? V3209 V3211))
	    (shen/and (shen/not (shen/shen.sng? V3209))
		      (shen/and (shen/not (shen/shen.dbl? V3209))
				(shen/and (shen/symbol? V3209)
					  (shen/and
					   (shen/not
					    (shen/shen.sysfunc? V3209))
					   (shen/and
					    (shen/not
					     (shen/variable? V3209))
					    (shen/and
					     (shen/not
					      (shen/shen.internal-to-shen?
					       (shen/str V3209)))
					     (shen/not
					      (shen/shen.internal-to-P?
					       V3210 (shen/str V3209)))))))))))

(defun shen/shen.internal-to-shen? (V3216)
  (ignore V3216)
  (shen/cond
   ((shen/and (shen/shen.+string? V3216)
	      (shen/and (shen/= "s" (shen/hdstr V3216))
			(shen/and
			 (shen/shen.+string? (shen/tlstr V3216))
			 (shen/and
			  (shen/= "h" (shen/hdstr (shen/tlstr V3216)))
			  (shen/and
			   (shen/shen.+string?
			    (shen/tlstr (shen/tlstr V3216)))
			   (shen/and
			    (shen/= "e"
				    (shen/hdstr
				     (shen/tlstr (shen/tlstr V3216))))
			    (shen/and
			     (shen/shen.+string?
			      (shen/tlstr
			       (shen/tlstr (shen/tlstr V3216))))
			     (shen/and
			      (shen/= "n"
				      (shen/hdstr
				       (shen/tlstr
					(shen/tlstr (shen/tlstr V3216)))))
			      (shen/and
			       (shen/shen.+string?
				(shen/tlstr
				 (shen/tlstr
				  (shen/tlstr (shen/tlstr V3216)))))
			       (shen/= "."
				       (shen/hdstr
					(shen/tlstr
					 (shen/tlstr
					  (shen/tlstr
					   (shen/tlstr V3216)))))))))))))))
    'true)
   (shen/true 'false)))

(defun shen/shen.sysfunc? (V3217)
  (ignore V3217)
  (shen/element? V3217
		 (shen/get 'shen 'shen.external-symbols
			   (shen/value '*property-vector*))))

(defun shen/shen.internal-to-P? (V3225 V3226)
  (ignore V3225 V3226)
  (cl-flet
      ((tail-trampoline (V3225 V3226) (ignore V3225 V3226)
	 (shen/cond
	  ((shen/and (shen/= "" V3225)
		     (shen/and (shen/shen.+string? V3226)
			       (shen/= "." (shen/hdstr V3226))))
	   'true)
	  ((shen/and (shen/shen.+string? V3225)
		     (shen/and (shen/shen.+string? V3226)
			       (shen/= (shen/hdstr V3225)
				       (shen/hdstr V3226))))
	   (vector (list (shen/tlstr V3225) (shen/tlstr V3226))))
	  (shen/true 'false))))
    (let ((result (funcall #'tail-trampoline V3225 V3226)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.process-applications (V3229 V3230)
  (ignore V3229 V3230)
  (shen/cond ((shen/element? V3229 V3230) V3229)
	     ((shen/and (shen/cons? V3229)
			(shen/= 'cond (shen/hd V3229)))
	      (append (list 'cond)
		      (shen/shen.process-cond-clauses (nthcdr 1 V3229)
						      V3230)))
	     ((shen/and (shen/cons? V3229)
			(shen/shen.non-application? (shen/hd V3229)))
	      (shen/shen.special-case (shen/hd V3229) V3229 V3230))
	     ((shen/cons? V3229)
	      (shen/shen.process-application
	       (shen/map
		(shen/lambda Z3231
			     (shen/shen.process-applications Z3231
							     V3230))
		V3229)
	       V3230))
	     (shen/true V3229)))

(defun shen/shen.non-application? (V3234)
  (ignore V3234)
  (shen/cond ((shen/= 'define V3234) 'true)
	     ((shen/= 'defun V3234) 'true)
	     ((shen/= 'synonyms V3234) 'true)
	     ((shen/shen.special? V3234) 'true)
	     ((shen/shen.extraspecial? V3234) 'true)
	     (shen/true 'false)))

(defun shen/shen.special-case (V3239 V3240 V3241)
  (ignore V3239 V3240 V3241)
  (shen/cond
   ((shen/and (shen/= 'lambda V3239)
	      (shen/and (shen/cons? V3240)
			(shen/and (shen/= 'lambda (shen/hd V3240))
				  (shen/and
				   (shen/cons? (nthcdr 1 V3240))
				   (shen/and
				    (shen/cons? (nthcdr 2 V3240))
				    (shen/internal/predicate->shen
				     (null (nthcdr 3 V3240))))))))
    (list 'lambda (shen/hd (nthcdr 1 V3240))
	  (shen/shen.process-applications (shen/hd (nthcdr 2 V3240))
					  V3241)))
   ((shen/and (shen/= 'let V3239)
	      (shen/and (shen/cons? V3240)
			(shen/and (shen/= 'let (shen/hd V3240))
				  (shen/and
				   (shen/cons? (nthcdr 1 V3240))
				   (shen/and
				    (shen/cons? (nthcdr 2 V3240))
				    (shen/and
				     (shen/cons? (nthcdr 3 V3240))
				     (shen/internal/predicate->shen
				      (null (nthcdr 4 V3240)))))))))
    (list 'let (shen/hd (nthcdr 1 V3240))
	  (shen/shen.process-applications (shen/hd (nthcdr 2 V3240))
					  V3241)
	  (shen/shen.process-applications (shen/hd (nthcdr 3 V3240))
					  V3241)))
   ((shen/and (shen/= 'defun V3239)
	      (shen/and (shen/cons? V3240)
			(shen/and (shen/= 'defun (shen/hd V3240))
				  (shen/and
				   (shen/cons? (nthcdr 1 V3240))
				   (shen/and
				    (shen/cons? (nthcdr 2 V3240))
				    (shen/and
				     (shen/cons? (nthcdr 3 V3240))
				     (shen/internal/predicate->shen
				      (null (nthcdr 4 V3240)))))))))
    V3240)
   ((shen/and (shen/= 'define V3239)
	      (shen/and (shen/cons? V3240)
			(shen/and (shen/= 'define (shen/hd V3240))
				  (shen/and
				   (shen/cons? (nthcdr 1 V3240))
				   (shen/and
				    (shen/cons? (nthcdr 2 V3240))
				    (shen/=
				     '{ (shen/hd (nthcdr 2 V3240))))))))
    (append (list 'define (shen/hd (nthcdr 1 V3240)) '{)
	    (shen/shen.process-after-type (shen/hd (nthcdr 1 V3240))
					  (nthcdr 3 V3240) V3241)))
   ((shen/and (shen/= 'define V3239)
	      (shen/and (shen/cons? V3240)
			(shen/and (shen/= 'define (shen/hd V3240))
				  (shen/cons? (nthcdr 1 V3240)))))
    (append (list 'define (shen/hd (nthcdr 1 V3240)))
	    (shen/map
	     (shen/lambda Z3242
			  (shen/shen.process-applications Z3242 V3241))
	     (nthcdr 2 V3240))))
   ((shen/= 'synonyms V3239) (append (list 'synonyms) V3240))
   ((shen/and (shen/= 'type V3239)
	      (shen/and (shen/cons? V3240)
			(shen/and (shen/= 'type (shen/hd V3240))
				  (shen/and
				   (shen/cons? (nthcdr 1 V3240))
				   (shen/and
				    (shen/cons? (nthcdr 2 V3240))
				    (shen/internal/predicate->shen
				     (null (nthcdr 3 V3240))))))))
    (append
     (list 'type
	   (shen/shen.process-applications (shen/hd (nthcdr 1 V3240))
					   V3241))
     (nthcdr 2 V3240)))
   ((shen/and (shen/= 'input+ V3239)
	      (shen/and (shen/cons? V3240)
			(shen/and (shen/= 'input+ (shen/hd V3240))
				  (shen/and
				   (shen/cons? (nthcdr 1 V3240))
				   (shen/and
				    (shen/cons? (nthcdr 2 V3240))
				    (shen/internal/predicate->shen
				     (null (nthcdr 3 V3240))))))))
    (list 'input+ (shen/hd (nthcdr 1 V3240))
	  (shen/shen.process-applications (shen/hd (nthcdr 2 V3240))
					  V3241)))
   ((shen/and (shen/cons? V3240) (shen/shen.special? (shen/hd V3240)))
    (append (list (shen/hd V3240))
	    (shen/map
	     (shen/lambda Z3243
			  (shen/shen.process-applications Z3243 V3241))
	     (nthcdr 1 V3240))))
   ((shen/and (shen/cons? V3240)
	      (shen/shen.extraspecial? (shen/hd V3240)))
    V3240)
   (shen/true (shen/shen.f-error 'shen.special-case))))

(defun shen/shen.process-cond-clauses (V3246 V3247)
  (ignore V3246 V3247)
  (shen/cond ((shen/internal/predicate->shen (null V3246)) nil)
	     ((shen/and (shen/cons? V3246)
			(shen/and (shen/cons? (shen/hd V3246))
				  (shen/and
				   (shen/cons?
				    (nthcdr 1 (shen/hd V3246)))
				   (shen/internal/predicate->shen
				    (null (nthcdr 2 (shen/hd V3246)))))))
	      (append
	       (list
		(list
		 (shen/shen.process-applications
		  (shen/hd (shen/hd V3246)) V3247)
		 (shen/shen.process-applications
		  (shen/hd (nthcdr 1 (shen/hd V3246))) V3247)))
	       (shen/shen.process-cond-clauses (nthcdr 1 V3246) V3247)))
	     (shen/true (shen/shen.f-error 'shen.process-cond-clauses))))

(defun shen/shen.process-after-type (V3250 V3251 V3252)
  (ignore V3250 V3251 V3252) (shen/cond
			      ((shen/and (shen/cons? V3251)
					 (shen/= '} (shen/hd V3251)))
			       (append (list '})
				       (shen/map
					(shen/lambda Z3253
						     (shen/shen.process-applications
						      Z3253 V3252))
					(nthcdr 1 V3251))))
			      ((shen/cons? V3251)
			       (append (list (shen/hd V3251))
				       (shen/shen.process-after-type
					V3250 (nthcdr 1 V3251) V3252)))
			      (shen/true (shen/simple-error (shen/cn
							     "missing } in "
							     (shen/shen.app
							      V3250 "
"
							      'shen.a))))))

(defun shen/shen.process-application (V3254 V3255)
  (ignore V3254 V3255)
  (shen/cond
   ((shen/cons? V3254)
    (shen/let W3256 (shen/arity (shen/hd V3254))
	      (shen/let W3257 (shen/length (nthcdr 1 V3254))
			(shen/if (shen/element? V3254 V3255) V3254
				 (shen/if
				  (shen/shen.shen-call?
				   (shen/hd V3254))
				  V3254
				  (shen/if (shen/shen.foreign? V3254)
					   (shen/shen.unpack-foreign
					    V3254)
					   (shen/if
					    (shen/shen.fn-call? V3254)
					    (shen/shen.fn-call V3254)
					    (shen/if
					     (shen/shen.zero-place?
					      V3254)
					     V3254
					     (shen/if
					      (shen/shen.undefined-f?
					       (shen/hd V3254) W3256)
					      (shen/shen.simple-curry
					       (append
						(list
						 (list 'fn
						       (shen/hd V3254)))
						(nthcdr 1 V3254)))
					      (shen/if
					       (shen/variable?
						(shen/hd V3254))
					       (shen/shen.simple-curry
						V3254)
					       (shen/if
						(shen/shen.application?
						 (shen/hd V3254))
						(shen/shen.simple-curry
						 V3254)
						(shen/if
						 (shen/shen.partial-application*?
						  (shen/hd V3254)
						  W3256 W3257)
						 (shen/shen.lambda-function
						  V3254
						  (shen/- W3256 W3257))
						 (shen/if
						  (shen/shen.overapplication?
						   (shen/hd V3254)
						   W3256 W3257)
						  (shen/shen.simple-curry
						   (append
						    (list
						     (list 'fn
							   (shen/hd
							    V3254)))
						    (nthcdr 1 V3254)))
						  V3254)))))))))))))
   (shen/true (shen/shen.f-error 'shen.process-application))))

(defun shen/shen.unpack-foreign (V3258)
  (ignore V3258)
  (shen/cond
   ((shen/and (shen/cons? V3258)
	      (shen/and (shen/cons? (shen/hd V3258))
			(shen/and
			 (shen/= 'foreign (shen/hd (shen/hd V3258)))
			 (shen/and
			  (shen/cons? (nthcdr 1 (shen/hd V3258)))
			  (shen/internal/predicate->shen
			   (null (nthcdr 2 (shen/hd V3258))))))))
    (append (list (shen/hd (nthcdr 1 (shen/hd V3258))))
	    (nthcdr 1 V3258)))
   (shen/true (shen/shen.f-error 'shen.unpack-foreign))))

(defun shen/shen.foreign? (V3261)
  (ignore V3261)
  (shen/cond
   ((shen/and (shen/cons? V3261)
	      (shen/and (shen/cons? (shen/hd V3261))
			(shen/and
			 (shen/= 'foreign (shen/hd (shen/hd V3261)))
			 (shen/and
			  (shen/cons? (nthcdr 1 (shen/hd V3261)))
			  (shen/internal/predicate->shen
			   (null (nthcdr 2 (shen/hd V3261))))))))
    'true)
   (shen/true 'false)))

(defun shen/shen.zero-place? (V3264)
  (ignore V3264)
  (shen/cond
   ((shen/and (shen/cons? V3264)
	      (shen/internal/predicate->shen (null (nthcdr 1 V3264))))
    'true)
   (shen/true 'false)))

(defun shen/shen.shen-call? (V3265)
  (ignore V3265)
  (shen/and (shen/symbol? V3265)
	    (shen/shen.internal-to-shen? (shen/str V3265))))

(defun shen/shen.application? (V3270)
  (ignore V3270)
  (shen/cond
   ((shen/and (shen/cons? V3270)
	      (shen/and (shen/= 'protect (shen/hd V3270))
			(shen/and (shen/cons? (nthcdr 1 V3270))
				  (shen/internal/predicate->shen
				   (null (nthcdr 2 V3270))))))
    'false)
   ((shen/and (shen/cons? V3270)
	      (shen/and (shen/= 'foreign (shen/hd V3270))
			(shen/and (shen/cons? (nthcdr 1 V3270))
				  (shen/internal/predicate->shen
				   (null (nthcdr 2 V3270))))))
    'false)
   (shen/true (shen/cons? V3270))))

(defun shen/shen.undefined-f? (V3275 V3276)
  (ignore V3275 V3276)
  (shen/cond
   ((shen/= -1 V3276)
    (shen/and (shen/shen.lowercase-symbol? V3275)
	      (shen/not (shen/element? V3275 (shen/external 'shen)))))
   (shen/true 'false)))

(defun shen/shen.lowercase-symbol? (V3277)
  (ignore V3277)
  (shen/and (shen/symbol? V3277) (shen/not (shen/variable? V3277))))

(defun shen/shen.simple-curry (V3278)
  (ignore V3278)
  (cl-flet
      ((tail-trampoline (V3278) (ignore V3278)
	 (shen/cond
	  ((shen/and (shen/cons? V3278)
		     (shen/and (shen/cons? (nthcdr 1 V3278))
			       (shen/internal/predicate->shen
				(null (nthcdr 2 V3278)))))
	   V3278)
	  ((shen/and (shen/cons? V3278)
		     (shen/and (shen/cons? (nthcdr 1 V3278))
			       (shen/cons? (nthcdr 2 V3278))))
	   (vector
	    (list
	     (append
	      (list (list (shen/hd V3278) (shen/hd (nthcdr 1 V3278))))
	      (nthcdr 2 V3278)))))
	  (shen/true V3278))))
    (let ((result (funcall #'tail-trampoline V3278)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/function (S) (shen/fn (shen/internal/unprefix-symbol S)))

(defun shen/fn (V3280)
  (ignore V3280) (shen/cond
		  ((shen/= (shen/arity V3280) 0)
		   (shen/internal/apply-higher-order-function V3280
							      (list)))
		  (shen/true (shen/trap-error
			      (shen/get V3280 'shen.lambda-form
					(shen/value '*property-vector*))
			      (shen/lambda Z3281 (shen/simple-error
						  (shen/cn "fn: "
							   (shen/shen.app
							    V3280 " is undefined
"
							    'shen.a))))))))

(defun shen/shen.fn-call? (V3284)
  (ignore V3284)
  (shen/cond
   ((shen/and (shen/cons? V3284)
	      (shen/and (shen/= 'fn (shen/hd V3284))
			(shen/and (shen/cons? (nthcdr 1 V3284))
				  (shen/internal/predicate->shen
				   (null (nthcdr 2 V3284))))))
    'true)
   ((shen/and (shen/cons? V3284)
	      (shen/and (shen/= 'function (shen/hd V3284))
			(shen/and (shen/cons? (nthcdr 1 V3284))
				  (shen/internal/predicate->shen
				   (null (nthcdr 2 V3284))))))
    'true)
   (shen/true 'false)))

(defun shen/shen.fn-call (V3285)
  (ignore V3285)
  (cl-flet
      ((tail-trampoline (V3285) (ignore V3285)
	 (shen/cond
	  ((shen/and (shen/cons? V3285)
		     (shen/and (shen/= 'function (shen/hd V3285))
			       (shen/and (shen/cons? (nthcdr 1 V3285))
					 (shen/internal/predicate->shen
					  (null (nthcdr 2 V3285))))))
	   (vector (list (append (list 'fn) (nthcdr 1 V3285)))))
	  ((shen/and (shen/cons? V3285)
		     (shen/and (shen/= 'fn (shen/hd V3285))
			       (shen/and (shen/cons? (nthcdr 1 V3285))
					 (shen/internal/predicate->shen
					  (null (nthcdr 2 V3285))))))
	   (shen/let W3286 (shen/arity (shen/hd (nthcdr 1 V3285)))
		     (shen/if (shen/= W3286 -1) V3285
			      (shen/if (shen/= W3286 0)
				       (nthcdr 1 V3285)
				       (shen/shen.lambda-function
					(nthcdr 1 V3285) W3286)))))
	  (shen/true (shen/shen.f-error 'shen.fn-call)))))
    (let ((result (funcall #'tail-trampoline V3285)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.partial-application*? (V3287 V3288 V3289)
  (ignore V3287 V3288 V3289) (shen/let W3290 (shen/> V3288 V3289)
				       (shen/let W3291 (shen/if
							(shen/and
							 W3290
							 (shen/and
							  (shen/shen.loading?)
							  (shen/not
							   (shen/element?
							    V3287
							    (list '+
								  '-)))))
							(shen/pr
							 (shen/cn
							  "partial application of "
							  (shen/shen.app
							   V3287 "
"
							   'shen.a))
							 (shen/stoutput))
							'shen.skip)
						 W3290)))

(defun shen/shen.loading? nil (shen/value 'shen.*loading?*))

(defun shen/shen.overapplication? (V3296 V3297 V3298)
  (ignore V3296 V3297 V3298) (shen/cond ((shen/= -1 V3297) 'false)
					(shen/true (shen/let W3299
							     (shen/<
							      V3297
							      V3298)
							     (shen/let
							      W3300
							      (shen/if
							       (shen/and
								W3299
								(shen/shen.loading?))
							       (shen/pr
								(shen/shen.app
								 V3296
								 (shen/cn
								  " might not like "
								  (shen/shen.app
								   V3298
								   (shen/cn
								    " argument"
								    (shen/shen.app
								     (shen/if
								      (shen/=
								       V3298
								       1)
								      ""
								      "s")
								     "
"
								     'shen.a))
								   'shen.a))
								 'shen.a)
								(shen/stoutput))
							       'shen.skip)
							      W3299)))))

(defun shen/asserta (V1599)
  (ignore V1599) (shen/shen.assert* V1599 'shen.top))

(defun shen/assertz (V1600)
  (ignore V1600) (shen/shen.assert* V1600 'shen.bottom))

(defun shen/shen.assert* (V1601 V1602)
  (ignore V1601 V1602)
  (shen/cond
   ((shen/and (shen/cons? V1601)
	      (shen/and (shen/cons? (nthcdr 1 V1601))
			(shen/= '<-- (shen/hd (nthcdr 1 V1601)))))
    (shen/let W1603 (shen/shen.predicate (shen/hd V1601))
	      (shen/let W1604 (shen/shen.terms (shen/hd V1601))
			(shen/let W1605 (shen/length W1604)
				  (shen/let W1606
					    (shen/shen.parameters
					     W1605)
					    (shen/let W1607
						      (shen/arity
						       W1603)
						      (shen/let W1608
								(shen/if
								 (shen/=
								  W1607
								  -1)
								 (shen/do
								  (shen/eval
								   (shen/shen.create-skeleton
								    W1603
								    W1606))
								  (shen/put
								   W1603
								   'shen.dynamic
								   nil
								   (shen/value
								    '*property-vector*)))
								 'shen.skip)
								(shen/let
								 W1609
								 (shen/shen.insert-info
								  W1603
								  W1604
								  (nthcdr
								   2
								   V1601)
								  V1601
								  V1602)
								 W1603))))))))
   (shen/true (shen/shen.f-error 'shen.assert*))))

(defun shen/shen.predicate (V1612)
  (ignore V1612)
  (shen/cond ((shen/cons? V1612) (shen/hd V1612)) (shen/true V1612)))

(defun shen/shen.terms (V1617)
  (ignore V1617)
  (shen/cond ((shen/cons? V1617) (nthcdr 1 V1617)) (shen/true nil)))

(defun shen/shen.create-skeleton (V1618 V1619)
  (ignore V1618 V1619)
  (append (list 'defprolog V1618)
	  (shen/shen.dynamic-default V1618 V1619)))

(defun shen/shen.dynamic-default (V1620 V1621)
  (ignore V1620 V1621)
  (shen/append V1621
	       (list '<--
		     (list 'shen.call-dynamic
			   (shen/shen.cons-form V1621)
			   (list 'get V1620 'shen.dynamic))
		     (shen/intern ";"))))

(defun shen/shen.insert-info (V1622 V1623 V1624 V1625 V1626)
  (ignore V1622 V1623 V1624 V1625 V1626)
  (shen/let W1627 (shen/gensym 'g)
	    (shen/let W1628
		      (shen/eval
		       (shen/append (list 'defprolog W1627)
				    (shen/append V1623
						 (append (list '<--)
							 V1624))))
		      (shen/let W1629
				(append (list (shen/fn W1627) W1627)
					V1625)
				(shen/let W1630
					  (shen/get V1622
						    'shen.dynamic
						    (shen/value
						     '*property-vector*))
					  (shen/let W1631
						    (shen/if
						     (shen/= V1626
							     'shen.top)
						     (append
						      (list W1629)
						      W1630)
						     (shen/append
						      W1630
						      (list W1629)))
						    (shen/put V1622
							      'shen.dynamic
							      W1631
							      (shen/value
							       '*property-vector*))))))))

(defun shen/shen.newname nil
  (shen/let W1632 (shen/value 'shen.*names*)
	    (shen/let W1633
		      (shen/if (shen/empty? W1632) (shen/gensym 'g)
			       (shen/do
				(shen/set 'shen.*names*
					  (nthcdr 1 W1632))
				(shen/hd W1632)))
		      W1633)))

(defun shen/shen.call-dynamic (V1634 V1635 V1636 V1637 V1638 V1639)
  (ignore V1634 V1635 V1636 V1637 V1638 V1639)
  (cl-flet
      ((tail-trampoline (V1634 V1635 V1636 V1637 V1638 V1639)
	 (ignore V1634 V1635 V1636 V1637 V1638 V1639)
	 (shen/let W1640
		   (shen/if (shen/shen.unlocked? V1637)
			    (shen/let W1641
				      (shen/shen.lazyderef V1635 V1636)
				      (shen/if (shen/cons? W1641)
					       (shen/let W1642
							 (shen/shen.lazyderef
							  (shen/hd
							   W1641)
							  V1636)
							 (shen/if
							  (shen/cons?
							   W1642)
							  (shen/let
							   W1643
							   (shen/hd
							    W1642)
							   (shen/do
							    (shen/shen.incinfs)
							    (shen/shen.callrec
							     W1643
							     V1634
							     V1636
							     V1637
							     V1638
							     V1639)))
							  'false))
					       'false))
			    'false)
		   (shen/if (shen/= W1640 'false)
			    (shen/if (shen/shen.unlocked? V1637)
				     (shen/let W1644
					       (shen/shen.lazyderef
						V1635 V1636)
					       (shen/if
						(shen/cons? W1644)
						(shen/let W1645
							  (nthcdr 1
								  W1644)
							  (shen/do
							   (shen/shen.incinfs)
							   (vector
							    (list
							     V1634
							     W1645
							     V1636
							     V1637
							     V1638
							     V1639))))
						'false))
				     'false)
			    W1640))))
    (let
	((result
	  (funcall #'tail-trampoline V1634 V1635 V1636 V1637 V1638
		   V1639)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.callrec (V1646 V1647 V1648 V1649 V1650 V1651)
  (ignore V1646 V1647 V1648 V1649 V1650 V1651)
  (cl-flet
      ((tail-trampoline (V1646 V1647 V1648 V1649 V1650 V1651)
	 (ignore V1646 V1647 V1648 V1649 V1650 V1651)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V1647))
	   (shen/internal/apply-function-expression
	    (shen/internal/apply-function-expression
	     (shen/internal/apply-function-expression
	      (shen/internal/apply-higher-order-function V1646
							 (list V1648))
	      (list V1649))
	     (list V1650))
	    (list V1651)))
	  ((shen/cons? V1647)
	   (vector
	    (list
	     (shen/internal/apply-higher-order-function V1646
							(list
							 (shen/hd
							  V1647)))
	     (nthcdr 1 V1647) V1648 V1649 V1650 V1651)))
	  (shen/true (shen/shen.f-error 'shen.callrec)))))
    (let
	((result
	  (funcall #'tail-trampoline V1646 V1647 V1648 V1649 V1650
		   V1651)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/retract (V1652)
  (ignore V1652)
  (shen/cond
   ((shen/and (shen/cons? V1652)
	      (shen/and (shen/cons? (nthcdr 1 V1652))
			(shen/= '<-- (shen/hd (nthcdr 1 V1652)))))
    (shen/let W1653 (shen/shen.predicate (shen/hd V1652))
	      (shen/let W1654
			(shen/get W1653 'shen.dynamic
				  (shen/value '*property-vector*))
			(shen/put W1653 'shen.dynamic
				  (shen/shen.retract-clause V1652
							    W1654)
				  (shen/value '*property-vector*)))))
   (shen/true (shen/shen.f-error 'retract))))

(defun shen/shen.retract-clause (V1660 V1661)
  (ignore V1660 V1661)
  (shen/cond ((shen/internal/predicate->shen (null V1661)) nil)
	     ((shen/and (shen/cons? V1661)
			(shen/and (shen/cons? (shen/hd V1661))
				  (shen/and
				   (shen/cons?
				    (nthcdr 1 (shen/hd V1661)))
				   (shen/= V1660
					   (nthcdr 2 (shen/hd V1661))))))
	      (shen/do
	       (shen/set 'shen.*names*
			 (append
			  (list (shen/hd (nthcdr 1 (shen/hd V1661))))
			  (shen/value 'shen.*names*)))
	       (nthcdr 1 V1661)))
	     ((shen/cons? V1661)
	      (append (list (shen/hd V1661))
		      (shen/shen.retract-clause V1660 (nthcdr 1 V1661))))
	     (shen/true (shen/shen.f-error 'shen.retract-clause))))

(defun shen/shen.compile-prolog (V1662 V1663)
  (ignore V1662 V1663)
  (shen/compile (shen/lambda Z1664 (shen/shen.<defprolog> Z1664))
		(append (list V1662) V1663)))

(defun shen/shen.<defprolog> (V1665)
  (ignore V1665)
  (shen/let W1666
	    (shen/if (shen/cons? V1665)
		     (shen/let W1667 (shen/head V1665)
			       (shen/let W1668 (shen/tail V1665)
					 (shen/let W1669
						   (shen/shen.<clauses>
						    W1668)
						   (shen/if
						    (shen/shen.parse-failure?
						     W1669)
						    (shen/shen.parse-failure)
						    (shen/let W1670
							      (shen/shen.<-out
							       W1669)
							      (shen/let
							       W1671
							       (shen/shen.in->
								W1669)
							       (shen/shen.comb
								W1671
								(shen/let
								 W1672
								 (shen/shen.prolog-arity-check
								  W1667
								  W1670)
								 (shen/let
								  W1673
								  (shen/map
								   (shen/lambda
								    Z1674
								    (shen/shen.linearise-clause
								     Z1674))
								   W1670)
								  (shen/shen.horn-clause-procedure
								   W1667
								   W1673))))))))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W1666)
		     (shen/shen.parse-failure) W1666)))

(defun shen/shen.prolog-arity-check (V1677 V1678)
  (ignore V1677 V1678)
  (shen/cond
   ((shen/and (shen/cons? V1678)
	      (shen/and (shen/cons? (shen/hd V1678))
			(shen/and
			 (shen/cons? (nthcdr 1 (shen/hd V1678)))
			 (shen/and
			  (shen/internal/predicate->shen
			   (null (nthcdr 2 (shen/hd V1678))))
			  (shen/internal/predicate->shen
			   (null (nthcdr 1 V1678)))))))
    (shen/length (shen/hd (shen/hd V1678))))
   ((shen/and (shen/cons? V1678)
	      (shen/and (shen/cons? (shen/hd V1678))
			(shen/and
			 (shen/cons? (nthcdr 1 (shen/hd V1678)))
			 (shen/internal/predicate->shen
			  (null (nthcdr 2 (shen/hd V1678)))))))
    (shen/shen.pac-h V1677 (shen/length (shen/hd (shen/hd V1678)))
		     (nthcdr 1 V1678)))
   (shen/true (shen/shen.f-error 'shen.prolog-arity-check))))

(defun shen/shen.pac-h (V1683 V1684 V1685)
  (ignore V1683 V1684 V1685) (cl-flet ((tail-trampoline
					 (V1683 V1684 V1685)
					 (ignore V1683 V1684 V1685)
					 (shen/cond
					  ((shen/internal/predicate->shen
					    (null V1685))
					   V1684)
					  ((shen/and
					    (shen/cons? V1685)
					    (shen/cons?
					     (shen/hd V1685)))
					   (shen/if
					    (shen/= V1684
						    (shen/length
						     (shen/hd
						      (shen/hd V1685))))
					    (vector
					     (list V1683 V1684
						   (nthcdr 1 V1685)))
					    (shen/simple-error
					     (shen/cn
					      "arity error in prolog procedure "
					      (shen/shen.app V1683 "
"
							     'shen.a)))))
					  (shen/true
					   (shen/shen.f-error
					    'shen.pac-h)))))
			       (let
				   ((result
				     (funcall #'tail-trampoline V1683
					      V1684 V1685)))
				 (while (vectorp result)
				   (setq result
					 (apply #'tail-trampoline
						(aref result 0))))
				 result)))

(defun shen/shen.<clauses> (V1686)
  (ignore V1686) (shen/let W1687
			   (shen/let W1688 (shen/shen.<clause> V1686)
				     (shen/if
				      (shen/shen.parse-failure? W1688)
				      (shen/shen.parse-failure)
				      (shen/let W1689
						(shen/shen.<-out W1688)
						(shen/let W1690
							  (shen/shen.in->
							   W1688)
							  (shen/let
							   W1691
							   (shen/shen.<clauses>
							    W1690)
							   (shen/if
							    (shen/shen.parse-failure?
							     W1691)
							    (shen/shen.parse-failure)
							    (shen/let
							     W1692
							     (shen/shen.<-out
							      W1691)
							     (shen/let
							      W1693
							      (shen/shen.in->
							       W1691)
							      (shen/shen.comb
							       W1693
							       (append
								(list
								 W1689)
								W1692))))))))))
			   (shen/if (shen/shen.parse-failure? W1687)
				    (shen/let W1694 (shen/let W1695
							      (shen/<!>
							       V1686)
							      (shen/if
							       (shen/shen.parse-failure?
								W1695)
							       (shen/shen.parse-failure)
							       (shen/let
								W1696
								(shen/shen.<-out
								 W1695)
								(shen/let
								 W1697
								 (shen/shen.in->
								  W1695)
								 (shen/shen.comb
								  W1697
								  (shen/if
								   (shen/empty?
								    W1696)
								   nil
								   (shen/simple-error
								    (shen/cn
								     "Prolog syntax error here:
 "
								     (shen/shen.app
								      W1696
								      "
 ..."
								      'shen.r)))))))))
					      (shen/if
					       (shen/shen.parse-failure?
						W1694)
					       (shen/shen.parse-failure)
					       W1694))
				    W1687)))

(defun shen/shen.linearise-clause (V1698)
  (ignore V1698)
  (shen/cond
   ((shen/and (shen/cons? V1698)
	      (shen/and (shen/cons? (nthcdr 1 V1698))
			(shen/internal/predicate->shen
			 (null (nthcdr 2 V1698)))))
    (shen/shen.lch
     (shen/shen.linearise
      (shen/@p (shen/hd V1698) (shen/hd (nthcdr 1 V1698))))))
   (shen/true (shen/shen.f-error 'shen.linearise-clause))))

(defun shen/shen.lch (V1699)
  (ignore V1699)
  (shen/cond
   ((shen/tuple? V1699)
    (list (shen/fst V1699) (shen/shen.lchh (shen/snd V1699))))
   (shen/true (shen/shen.f-error 'shen.lch))))

(defun shen/shen.lchh (V1700)
  (ignore V1700)
  (shen/cond
   ((shen/and (shen/cons? V1700)
	      (shen/and (shen/= 'where (shen/hd V1700))
			(shen/and (shen/cons? (nthcdr 1 V1700))
				  (shen/and
				   (shen/cons?
				    (shen/hd (nthcdr 1 V1700)))
				   (shen/and
				    (shen/= '=
					    (shen/hd
					     (shen/hd (nthcdr 1 V1700))))
				    (shen/and
				     (shen/cons?
				      (nthcdr 1
					      (shen/hd
					       (nthcdr 1 V1700))))
				     (shen/and
				      (shen/cons?
				       (nthcdr 2
					       (shen/hd
						(nthcdr 1 V1700))))
				      (shen/and
				       (shen/internal/predicate->shen
					(null
					 (nthcdr 3
						 (shen/hd
						  (nthcdr 1 V1700)))))
				       (shen/and
					(shen/cons? (nthcdr 2 V1700))
					(shen/internal/predicate->shen
					 (null (nthcdr 3 V1700))))))))))))
    (append
     (list
      (append (list (shen/if (shen/value 'shen.*occurs*) 'is! 'is))
	      (nthcdr 1 (shen/hd (nthcdr 1 V1700)))))
     (shen/shen.lchh (shen/hd (nthcdr 2 V1700)))))
   (shen/true V1700)))

(defun shen/shen.<clause> (V1701)
  (ignore V1701)
  (shen/let W1702
	    (shen/let W1703 (shen/shen.<head> V1701)
		      (shen/if (shen/shen.parse-failure? W1703)
			       (shen/shen.parse-failure)
			       (shen/let W1704 (shen/shen.<-out W1703)
					 (shen/let W1705
						   (shen/shen.in->
						    W1703)
						   (shen/if
						    (shen/shen.hds=?
						     W1705 '<--)
						    (shen/let W1706
							      (shen/tail
							       W1705)
							      (shen/let
							       W1707
							       (shen/shen.<body>
								W1706)
							       (shen/if
								(shen/shen.parse-failure?
								 W1707)
								(shen/shen.parse-failure)
								(shen/let
								 W1708
								 (shen/shen.<-out
								  W1707)
								 (shen/let
								  W1709
								  (shen/shen.in->
								   W1707)
								  (shen/let
								   W1710
								   (shen/shen.<sc>
								    W1709)
								   (shen/if
								    (shen/shen.parse-failure?
								     W1710)
								    (shen/shen.parse-failure)
								    (shen/let
								     W1711
								     (shen/shen.in->
								      W1710)
								     (shen/shen.comb
								      W1711
								      (list
								       W1704
								       W1708))))))))))
						    (shen/shen.parse-failure))))))
	    (shen/if (shen/shen.parse-failure? W1702)
		     (shen/shen.parse-failure) W1702)))

(defun shen/shen.<head> (V1712)
  (ignore V1712)
  (shen/let W1713
	    (shen/let W1714 (shen/shen.<hterm> V1712)
		      (shen/if (shen/shen.parse-failure? W1714)
			       (shen/shen.parse-failure)
			       (shen/let W1715 (shen/shen.<-out W1714)
					 (shen/let W1716
						   (shen/shen.in->
						    W1714)
						   (shen/let W1717
							     (shen/shen.<head>
							      W1716)
							     (shen/if
							      (shen/shen.parse-failure?
							       W1717)
							      (shen/shen.parse-failure)
							      (shen/let
							       W1718
							       (shen/shen.<-out
								W1717)
							       (shen/let
								W1719
								(shen/shen.in->
								 W1717)
								(shen/shen.comb
								 W1719
								 (append
								  (list
								   W1715)
								  W1718))))))))))
	    (shen/if (shen/shen.parse-failure? W1713)
		     (shen/let W1720
			       (shen/let W1721 (shen/<e> V1712)
					 (shen/if
					  (shen/shen.parse-failure?
					   W1721)
					  (shen/shen.parse-failure)
					  (shen/let W1722
						    (shen/shen.in->
						     W1721)
						    (shen/shen.comb
						     W1722 nil))))
			       (shen/if
				(shen/shen.parse-failure? W1720)
				(shen/shen.parse-failure) W1720))
		     W1713)))

(defun shen/shen.<hterm> (V1723)
  (ignore V1723)
  (shen/let W1724
	    (shen/if (shen/cons? V1723)
		     (shen/let W1725 (shen/head V1723)
			       (shen/let W1726 (shen/tail V1723)
					 (shen/if
					  (shen/and (shen/atom? W1725)
						    (shen/not
						     (shen/shen.prolog-keyword?
						      W1725)))
					  (shen/shen.comb W1726 W1725)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W1724)
		     (shen/let W1727
			       (shen/if (shen/cons? V1723)
					(shen/let W1728
						  (shen/head V1723)
						  (shen/let W1729
							    (shen/tail
							     V1723)
							    (shen/if
							     (shen/=
							      W1728
							      (shen/intern
							       ":"))
							     (shen/shen.comb
							      W1729
							      W1728)
							     (shen/shen.parse-failure))))
					(shen/shen.parse-failure))
			       (shen/if
				(shen/shen.parse-failure? W1727)
				(shen/let W1730
					  (shen/if
					   (shen/shen.ccons? V1723)
					   (shen/let W1731
						     (shen/head V1723)
						     (shen/let W1732
							       (shen/tail
								V1723)
							       (shen/if
								(shen/shen.hds=?
								 W1731
								 'cons)
								(shen/let
								 W1733
								 (shen/tail
								  W1731)
								 (shen/let
								  W1734
								  (shen/shen.<hterm1>
								   W1733)
								  (shen/if
								   (shen/shen.parse-failure?
								    W1734)
								   (shen/shen.parse-failure)
								   (shen/let
								    W1735
								    (shen/shen.<-out
								     W1734)
								    (shen/let
								     W1736
								     (shen/shen.in->
								      W1734)
								     (shen/let
								      W1737
								      (shen/shen.<hterm2>
								       W1736)
								      (shen/if
								       (shen/shen.parse-failure?
									W1737)
								       (shen/shen.parse-failure)
								       (shen/let
									W1738
									(shen/shen.<-out
									 W1737)
									(shen/let
									 W1739
									 (shen/shen.in->
									  W1737)
									 (shen/let
									  W1740
									  (shen/<end>
									   W1739)
									  (shen/if
									   (shen/shen.parse-failure?
									    W1740)
									   (shen/shen.parse-failure)
									   (shen/let
									    W1741
									    (shen/shen.in->
									     W1740)
									    (shen/shen.comb
									     W1732
									     (list
									      'cons
									      W1735
									      W1738))))))))))))))
								(shen/shen.parse-failure))))
					   (shen/shen.parse-failure))
					  (shen/if
					   (shen/shen.parse-failure?
					    W1730)
					   (shen/let W1742
						     (shen/if
						      (shen/shen.ccons?
						       V1723)
						      (shen/let W1743
								(shen/head
								 V1723)
								(shen/let
								 W1744
								 (shen/tail
								  V1723)
								 (shen/if
								  (shen/shen.hds=?
								   W1743
								   '+)
								  (shen/let
								   W1745
								   (shen/tail
								    W1743)
								   (shen/let
								    W1746
								    (shen/shen.<hterm>
								     W1745)
								    (shen/if
								     (shen/shen.parse-failure?
								      W1746)
								     (shen/shen.parse-failure)
								     (shen/let
								      W1747
								      (shen/shen.<-out
								       W1746)
								      (shen/let
								       W1748
								       (shen/shen.in->
									W1746)
								       (shen/let
									W1749
									(shen/<end>
									 W1748)
									(shen/if
									 (shen/shen.parse-failure?
									  W1749)
									 (shen/shen.parse-failure)
									 (shen/let
									  W1750
									  (shen/shen.in->
									   W1749)
									  (shen/shen.comb
									   W1744
									   (list
									    'shen.+m
									    W1747))))))))))
								  (shen/shen.parse-failure))))
						      (shen/shen.parse-failure))
						     (shen/if
						      (shen/shen.parse-failure?
						       W1742)
						      (shen/let W1751
								(shen/if
								 (shen/shen.ccons?
								  V1723)
								 (shen/let
								  W1752
								  (shen/head
								   V1723)
								  (shen/let
								   W1753
								   (shen/tail
								    V1723)
								   (shen/if
								    (shen/shen.hds=?
								     W1752
								     '-)
								    (shen/let
								     W1754
								     (shen/tail
								      W1752)
								     (shen/let
								      W1755
								      (shen/shen.<hterm>
								       W1754)
								      (shen/if
								       (shen/shen.parse-failure?
									W1755)
								       (shen/shen.parse-failure)
								       (shen/let
									W1756
									(shen/shen.<-out
									 W1755)
									(shen/let
									 W1757
									 (shen/shen.in->
									  W1755)
									 (shen/let
									  W1758
									  (shen/<end>
									   W1757)
									  (shen/if
									   (shen/shen.parse-failure?
									    W1758)
									   (shen/shen.parse-failure)
									   (shen/let
									    W1759
									    (shen/shen.in->
									     W1758)
									    (shen/shen.comb
									     W1753
									     (list
									      'shen.-m
									      W1756))))))))))
								    (shen/shen.parse-failure))))
								 (shen/shen.parse-failure))
								(shen/if
								 (shen/shen.parse-failure?
								  W1751)
								 (shen/let
								  W1760
								  (shen/if
								   (shen/shen.ccons?
								    V1723)
								   (shen/let
								    W1761
								    (shen/head
								     V1723)
								    (shen/let
								     W1762
								     (shen/tail
								      V1723)
								     (shen/if
								      (shen/shen.hds=?
								       W1761
								       'mode)
								      (shen/let
								       W1763
								       (shen/tail
									W1761)
								       (shen/let
									W1764
									(shen/shen.<hterm>
									 W1763)
									(shen/if
									 (shen/shen.parse-failure?
									  W1764)
									 (shen/shen.parse-failure)
									 (shen/let
									  W1765
									  (shen/shen.<-out
									   W1764)
									  (shen/let
									   W1766
									   (shen/shen.in->
									    W1764)
									   (shen/if
									    (shen/shen.hds=?
									     W1766
									     '+)
									    (shen/let
									     W1767
									     (shen/tail
									      W1766)
									     (shen/let
									      W1768
									      (shen/<end>
									       W1767)
									      (shen/if
									       (shen/shen.parse-failure?
										W1768)
									       (shen/shen.parse-failure)
									       (shen/let
										W1769
										(shen/shen.in->
										 W1768)
										(shen/shen.comb
										 W1762
										 (list
										  'shen.+m
										  W1765))))))
									    (shen/shen.parse-failure)))))))
								      (shen/shen.parse-failure))))
								   (shen/shen.parse-failure))
								  (shen/if
								   (shen/shen.parse-failure?
								    W1760)
								   (shen/let
								    W1770
								    (shen/if
								     (shen/shen.ccons?
								      V1723)
								     (shen/let
								      W1771
								      (shen/head
								       V1723)
								      (shen/let
								       W1772
								       (shen/tail
									V1723)
								       (shen/if
									(shen/shen.hds=?
									 W1771
									 'mode)
									(shen/let
									 W1773
									 (shen/tail
									  W1771)
									 (shen/let
									  W1774
									  (shen/shen.<hterm>
									   W1773)
									  (shen/if
									   (shen/shen.parse-failure?
									    W1774)
									   (shen/shen.parse-failure)
									   (shen/let
									    W1775
									    (shen/shen.<-out
									     W1774)
									    (shen/let
									     W1776
									     (shen/shen.in->
									      W1774)
									     (shen/if
									      (shen/shen.hds=?
									       W1776
									       '-)
									      (shen/let
									       W1777
									       (shen/tail
										W1776)
									       (shen/let
										W1778
										(shen/<end>
										 W1777)
										(shen/if
										 (shen/shen.parse-failure?
										  W1778)
										 (shen/shen.parse-failure)
										 (shen/let
										  W1779
										  (shen/shen.in->
										   W1778)
										  (shen/shen.comb
										   W1772
										   (list
										    'shen.-m
										    W1775))))))
									      (shen/shen.parse-failure)))))))
									(shen/shen.parse-failure))))
								     (shen/shen.parse-failure))
								    (shen/if
								     (shen/shen.parse-failure?
								      W1770)
								     (shen/shen.parse-failure)
								     W1770))
								   W1760))
								 W1751))
						      W1742))
					   W1730))
				W1727))
		     W1724)))

(defun shen/shen.prolog-keyword? (V1780)
  (ignore V1780) (shen/element? V1780 (list (shen/intern ";") '<--)))

(defun shen/atom? (V1781)
  (ignore V1781)
  (shen/or (shen/symbol? V1781)
	   (shen/or (shen/string? V1781)
		    (shen/or (shen/boolean? V1781)
			     (shen/or (shen/number? V1781)
				      (shen/empty? V1781))))))

(defun shen/shen.<hterm1> (V1782)
  (ignore V1782)
  (shen/let W1783
	    (shen/let W1784 (shen/shen.<hterm> V1782)
		      (shen/if (shen/shen.parse-failure? W1784)
			       (shen/shen.parse-failure)
			       (shen/let W1785 (shen/shen.<-out W1784)
					 (shen/let W1786
						   (shen/shen.in->
						    W1784)
						   (shen/shen.comb
						    W1786 W1785)))))
	    (shen/if (shen/shen.parse-failure? W1783)
		     (shen/shen.parse-failure) W1783)))

(defun shen/shen.<hterm2> (V1787)
  (ignore V1787)
  (shen/let W1788
	    (shen/let W1789 (shen/shen.<hterm> V1787)
		      (shen/if (shen/shen.parse-failure? W1789)
			       (shen/shen.parse-failure)
			       (shen/let W1790 (shen/shen.<-out W1789)
					 (shen/let W1791
						   (shen/shen.in->
						    W1789)
						   (shen/shen.comb
						    W1791 W1790)))))
	    (shen/if (shen/shen.parse-failure? W1788)
		     (shen/shen.parse-failure) W1788)))

(defun shen/shen.<body> (V1792)
  (ignore V1792)
  (shen/let W1793
	    (shen/let W1794 (shen/shen.<literal> V1792)
		      (shen/if (shen/shen.parse-failure? W1794)
			       (shen/shen.parse-failure)
			       (shen/let W1795 (shen/shen.<-out W1794)
					 (shen/let W1796
						   (shen/shen.in->
						    W1794)
						   (shen/let W1797
							     (shen/shen.<body>
							      W1796)
							     (shen/if
							      (shen/shen.parse-failure?
							       W1797)
							      (shen/shen.parse-failure)
							      (shen/let
							       W1798
							       (shen/shen.<-out
								W1797)
							       (shen/let
								W1799
								(shen/shen.in->
								 W1797)
								(shen/shen.comb
								 W1799
								 (append
								  (list
								   W1795)
								  W1798))))))))))
	    (shen/if (shen/shen.parse-failure? W1793)
		     (shen/let W1800
			       (shen/let W1801 (shen/<e> V1792)
					 (shen/if
					  (shen/shen.parse-failure?
					   W1801)
					  (shen/shen.parse-failure)
					  (shen/let W1802
						    (shen/shen.in->
						     W1801)
						    (shen/shen.comb
						     W1802 nil))))
			       (shen/if
				(shen/shen.parse-failure? W1800)
				(shen/shen.parse-failure) W1800))
		     W1793)))

(defun shen/shen.<literal> (V1803)
  (ignore V1803)
  (shen/let W1804
	    (shen/if (shen/shen.hds=? V1803 '!)
		     (shen/let W1805 (shen/tail V1803)
			       (shen/shen.comb W1805 '!))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W1804)
		     (shen/let W1806
			       (shen/if (shen/shen.ccons? V1803)
					(shen/let W1807
						  (shen/head V1803)
						  (shen/let W1808
							    (shen/tail
							     V1803)
							    (shen/let
							     W1809
							     (shen/shen.<bterms>
							      W1807)
							     (shen/if
							      (shen/shen.parse-failure?
							       W1809)
							      (shen/shen.parse-failure)
							      (shen/let
							       W1810
							       (shen/shen.<-out
								W1809)
							       (shen/let
								W1811
								(shen/shen.in->
								 W1809)
								(shen/let
								 W1812
								 (shen/<end>
								  W1811)
								 (shen/if
								  (shen/shen.parse-failure?
								   W1812)
								  (shen/shen.parse-failure)
								  (shen/let
								   W1813
								   (shen/shen.in->
								    W1812)
								   (shen/shen.comb
								    W1808
								    W1810))))))))))
					(shen/shen.parse-failure))
			       (shen/if
				(shen/shen.parse-failure? W1806)
				(shen/shen.parse-failure) W1806))
		     W1804)))

(defun shen/shen.<bterms> (V1814)
  (ignore V1814)
  (shen/let W1815
	    (shen/let W1816 (shen/shen.<bterm> V1814)
		      (shen/if (shen/shen.parse-failure? W1816)
			       (shen/shen.parse-failure)
			       (shen/let W1817 (shen/shen.<-out W1816)
					 (shen/let W1818
						   (shen/shen.in->
						    W1816)
						   (shen/let W1819
							     (shen/shen.<bterms>
							      W1818)
							     (shen/if
							      (shen/shen.parse-failure?
							       W1819)
							      (shen/shen.parse-failure)
							      (shen/let
							       W1820
							       (shen/shen.<-out
								W1819)
							       (shen/let
								W1821
								(shen/shen.in->
								 W1819)
								(shen/shen.comb
								 W1821
								 (append
								  (list
								   W1817)
								  W1820))))))))))
	    (shen/if (shen/shen.parse-failure? W1815)
		     (shen/let W1822
			       (shen/let W1823 (shen/<e> V1814)
					 (shen/if
					  (shen/shen.parse-failure?
					   W1823)
					  (shen/shen.parse-failure)
					  (shen/let W1824
						    (shen/shen.in->
						     W1823)
						    (shen/shen.comb
						     W1824 nil))))
			       (shen/if
				(shen/shen.parse-failure? W1822)
				(shen/shen.parse-failure) W1822))
		     W1815)))

(defun shen/shen.<bterm> (V1825)
  (ignore V1825)
  (shen/let W1826
	    (shen/let W1827 (shen/shen.<wildcard> V1825)
		      (shen/if (shen/shen.parse-failure? W1827)
			       (shen/shen.parse-failure)
			       (shen/let W1828 (shen/shen.<-out W1827)
					 (shen/let W1829
						   (shen/shen.in->
						    W1827)
						   (shen/shen.comb
						    W1829 W1828)))))
	    (shen/if (shen/shen.parse-failure? W1826)
		     (shen/let W1830
			       (shen/if (shen/cons? V1825)
					(shen/let W1831
						  (shen/head V1825)
						  (shen/let W1832
							    (shen/tail
							     V1825)
							    (shen/if
							     (shen/atom?
							      W1831)
							     (shen/shen.comb
							      W1832
							      W1831)
							     (shen/shen.parse-failure))))
					(shen/shen.parse-failure))
			       (shen/if
				(shen/shen.parse-failure? W1830)
				(shen/let W1833
					  (shen/if
					   (shen/shen.ccons? V1825)
					   (shen/let W1834
						     (shen/head V1825)
						     (shen/let W1835
							       (shen/tail
								V1825)
							       (shen/let
								W1836
								(shen/shen.<bterms>
								 W1834)
								(shen/if
								 (shen/shen.parse-failure?
								  W1836)
								 (shen/shen.parse-failure)
								 (shen/let
								  W1837
								  (shen/shen.<-out
								   W1836)
								  (shen/let
								   W1838
								   (shen/shen.in->
								    W1836)
								   (shen/let
								    W1839
								    (shen/<end>
								     W1838)
								    (shen/if
								     (shen/shen.parse-failure?
								      W1839)
								     (shen/shen.parse-failure)
								     (shen/let
								      W1840
								      (shen/shen.in->
								       W1839)
								      (shen/shen.comb
								       W1835
								       W1837))))))))))
					   (shen/shen.parse-failure))
					  (shen/if
					   (shen/shen.parse-failure?
					    W1833)
					   (shen/shen.parse-failure)
					   W1833))
				W1830))
		     W1826)))

(defun shen/shen.<wildcard> (V1841)
  (ignore V1841)
  (shen/let W1842
	    (shen/if (shen/cons? V1841)
		     (shen/let W1843 (shen/head V1841)
			       (shen/let W1844 (shen/tail V1841)
					 (shen/if (shen/= W1843 '_)
						  (shen/shen.comb
						   W1844
						   (shen/gensym 'Y))
						  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W1842)
		     (shen/shen.parse-failure) W1842)))

(defun shen/shen.<sc> (V1845)
  (ignore V1845)
  (shen/let W1846
	    (shen/if (shen/cons? V1845)
		     (shen/let W1847 (shen/head V1845)
			       (shen/let W1848 (shen/tail V1845)
					 (shen/if
					  (shen/shen.semicolon? W1847)
					  (shen/shen.comb W1848 W1847)
					  (shen/shen.parse-failure))))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W1846)
		     (shen/shen.parse-failure) W1846)))

(defun shen/shen.horn-clause-procedure (V1849 V1850)
  (ignore V1849 V1850)
  (shen/let W1851 (shen/gensym 'B)
	    (shen/let W1852 (shen/gensym 'L)
		      (shen/let W1853 (shen/gensym 'K)
				(shen/let W1854 (shen/gensym 'C)
					  (shen/let W1855
						    (shen/shen.prolog-parameters
						     V1850)
						    (shen/let W1856
							      (shen/shen.hascut?
							       V1850)
							      (shen/let
							       W1857
							       (shen/shen.prolog-fbody
								V1850
								W1855
								W1851
								W1852
								W1853
								W1854
								W1856)
							       (shen/let
								W1858
								(shen/if
								 W1856
								 (list
								  'let
								  W1853
								  (list
								   '+
								   W1853
								   1)
								  W1857)
								 W1857)
								(shen/let
								 W1859
								 (append
								  (list
								   'define
								   V1849)
								  (shen/append
								   W1855
								   (shen/append
								    (list
								     W1851
								     W1852
								     W1853
								     W1854
								     '->)
								    (list
								     W1858))))
								 W1859))))))))))

(defun shen/shen.hascut? (V1862)
  (ignore V1862)
  (shen/cond ((shen/= '! V1862) 'true)
	     ((shen/cons? V1862)
	      (shen/or (shen/shen.hascut? (shen/hd V1862))
		       (shen/shen.hascut? (nthcdr 1 V1862))))
	     (shen/true 'false)))

(defun shen/shen.prolog-parameters (V1867)
  (ignore V1867)
  (shen/cond
   ((shen/and (shen/cons? V1867) (shen/cons? (shen/hd V1867)))
    (shen/shen.parameters (shen/length (shen/hd (shen/hd V1867)))))
   (shen/true (shen/shen.f-error 'shen.prolog-parameters))))

(defun shen/shen.prolog-fbody
    (V1888 V1889 V1890 V1891 V1892 V1893 V1894)
  (ignore V1888 V1889 V1890 V1891 V1892 V1893 V1894)
  (shen/cond
   ((shen/and (shen/internal/predicate->shen (null V1888))
	      (shen/= 'true V1894))
    (list 'shen.unlock V1891 V1892))
   ((shen/and (shen/cons? V1888)
	      (shen/and (shen/cons? (shen/hd V1888))
			(shen/and
			 (shen/cons? (nthcdr 1 (shen/hd V1888)))
			 (shen/and
			  (shen/internal/predicate->shen
			   (null (nthcdr 2 (shen/hd V1888))))
			  (shen/and
			   (shen/internal/predicate->shen
			    (null (nthcdr 1 V1888)))
			   (shen/= 'false V1894))))))
    (shen/let W1895
	      (shen/shen.continue (shen/hd (shen/hd V1888))
				  (shen/hd (nthcdr 1 (shen/hd V1888)))
				  V1890 V1891 V1892 V1893)
	      (list 'if (list 'shen.unlocked? V1891)
		    (shen/shen.compile-head 'shen.+m
					    (shen/hd (shen/hd V1888))
					    V1889 V1890 W1895)
		    'false)))
   ((shen/and (shen/cons? V1888)
	      (shen/and (shen/cons? (shen/hd V1888))
			(shen/and
			 (shen/cons? (nthcdr 1 (shen/hd V1888)))
			 (shen/internal/predicate->shen
			  (null (nthcdr 2 (shen/hd V1888)))))))
    (shen/let W1896 (shen/gensym 'C)
	      (shen/let W1897
			(shen/shen.continue (shen/hd (shen/hd V1888))
					    (shen/hd
					     (nthcdr 1 (shen/hd V1888)))
					    V1890 V1891 V1892 V1893)
			(list 'let W1896
			      (list 'if (list 'shen.unlocked? V1891)
				    (shen/shen.compile-head 'shen.+m
							    (shen/hd
							     (shen/hd
							      V1888))
							    V1889
							    V1890
							    W1897)
				    'false)
			      (list 'if (list '= W1896 'false)
				    (shen/shen.prolog-fbody
				     (nthcdr 1 V1888) V1889 V1890
				     V1891 V1892 V1893 V1894)
				    W1896)))))
   (shen/true
    (shen/simple-error "implementation error in shen.prolog-fbody"))))

(defun shen/shen.unlock (V1898 V1899)
  (ignore V1898 V1899)
  (shen/if
   (shen/and (shen/shen.locked? V1898) (shen/shen.fits? V1899 V1898))
   (shen/shen.openlock V1898) 'false))

(defun shen/shen.locked? (V1900)
  (ignore V1900) (shen/not (shen/shen.unlocked? V1900)))

(defun shen/shen.unlocked? (V1901)
  (ignore V1901) (shen/<-address V1901 1))

(defun shen/shen.openlock (V1902)
  (ignore V1902) (shen/do (shen/address-> V1902 1 'true) 'false))

(defun shen/shen.fits? (V1903 V1904)
  (ignore V1903 V1904) (shen/= V1903 (shen/<-address V1904 2)))

(defun shen/shen.cut (V1907 V1908 V1909 V1910)
  (ignore V1907 V1908 V1909 V1910)
  (shen/let W1911 (shen/thaw V1910)
	    (shen/if
	     (shen/and (shen/= W1911 'false)
		       (shen/shen.unlocked? V1908))
	     (shen/shen.lock V1909 V1908) W1911)))

(defun shen/shen.lock (V1912 V1913)
  (ignore V1912 V1913)
  (shen/let W1914 (shen/address-> V1913 1 'false)
	    (shen/let W1915 (shen/address-> V1913 2 V1912) 'false)))

(defun shen/shen.continue (V1916 V1917 V1918 V1919 V1920 V1921)
  (ignore V1916 V1917 V1918 V1919 V1920 V1921)
  (shen/let W1922 (shen/shen.extract-vars V1916)
	    (shen/let W1923 (shen/shen.extract-free-vars V1917)
		      (shen/let W1924 (shen/difference W1923 W1922)
				(shen/let W1925
					  (list 'do
						(list 'shen.incinfs)
						(shen/shen.compile-body
						 V1917 V1918 V1919
						 V1920 V1921))
					  (shen/shen.stpart W1924
							    W1925
							    V1918))))))

(defun shen/shen.extract-free-vars (V1928)
  (ignore V1928)
  (shen/cond
   ((shen/and (shen/cons? V1928)
	      (shen/and (shen/= 'lambda (shen/hd V1928))
			(shen/and (shen/cons? (nthcdr 1 V1928))
				  (shen/and
				   (shen/cons? (nthcdr 2 V1928))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V1928)))))))
    (shen/remove (shen/hd (nthcdr 1 V1928))
		 (shen/shen.extract-free-vars
		  (shen/hd (nthcdr 2 V1928)))))
   ((shen/cons? V1928)
    (shen/union (shen/shen.extract-free-vars (shen/hd V1928))
		(shen/shen.extract-free-vars (nthcdr 1 V1928))))
   ((shen/variable? V1928) (list V1928)) (shen/true nil)))

(defun shen/shen.compile-body (V1945 V1946 V1947 V1948 V1949)
  (ignore V1945 V1946 V1947 V1948 V1949)
  (cl-flet
      ((tail-trampoline (V1945 V1946 V1947 V1948 V1949)
	 (ignore V1945 V1946 V1947 V1948 V1949)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V1945))
	   (list 'thaw V1949))
	  ((shen/and (shen/cons? V1945) (shen/= '! (shen/hd V1945)))
	   (vector
	    (list (append (list (list 'shen.cut)) (nthcdr 1 V1945))
		  V1946 V1947 V1948 V1949)))
	  ((shen/and (shen/cons? V1945)
		     (shen/internal/predicate->shen
		      (null (nthcdr 1 V1945))))
	   (shen/append (shen/shen.deref-calls (shen/hd V1945) V1946)
			(list V1946 V1947 V1948 V1949)))
	  ((shen/cons? V1945)
	   (shen/let W1950
		     (shen/shen.deref-calls (shen/hd V1945) V1946)
		     (shen/append W1950
				  (list V1946 V1947 V1948
					(shen/shen.freeze-literals
					 (nthcdr 1 V1945) V1946 V1947
					 V1948 V1949)))))
	  (shen/true
	   (shen/simple-error
	    "implementation error in shen.compile-fbody")))))
    (let
	((result
	  (funcall #'tail-trampoline V1945 V1946 V1947 V1948 V1949)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.freeze-literals (V1967 V1968 V1969 V1970 V1971)
  (ignore V1967 V1968 V1969 V1970 V1971)
  (cl-flet
      ((tail-trampoline (V1967 V1968 V1969 V1970 V1971)
	 (ignore V1967 V1968 V1969 V1970 V1971)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V1967)) V1971)
	  ((shen/and (shen/cons? V1967) (shen/= '! (shen/hd V1967)))
	   (vector
	    (list (append (list (list 'shen.cut)) (nthcdr 1 V1967))
		  V1968 V1969 V1970 V1971)))
	  ((shen/cons? V1967)
	   (shen/let W1972
		     (shen/shen.deref-calls (shen/hd V1967) V1968)
		     (list 'freeze
			   (shen/append W1972
					(list V1968 V1969 V1970
					      (shen/shen.freeze-literals
					       (nthcdr 1 V1967) V1968
					       V1969 V1970 V1971))))))
	  (shen/true
	   (shen/simple-error
	    "implementation error in shen.freeze-literals")))))
    (let
	((result
	  (funcall #'tail-trampoline V1967 V1968 V1969 V1970 V1971)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.deref-calls (V1977 V1978)
  (ignore V1977 V1978)
  (shen/cond
   ((shen/and (shen/cons? V1977) (shen/= 'fork (shen/hd V1977)))
    (list 'fork
	  (shen/shen.deref-forked-literals (nthcdr 1 V1977) V1978)))
   ((shen/cons? V1977)
    (append (list (shen/hd V1977))
	    (shen/map
	     (shen/lambda Z1979 (shen/shen.function-calls Z1979 V1978))
	     (nthcdr 1 V1977))))
   (shen/true
    (shen/simple-error "implementation error in shen.deref-calls"))))

(defun shen/shen.deref-forked-literals (V1986 V1987)
  (ignore V1986 V1987) (shen/cond
			((shen/internal/predicate->shen (null V1986))
			 nil)
			((shen/cons? V1986)
			 (list 'cons
			       (shen/shen.deref-calls (shen/hd V1986)
						      V1987)
			       (shen/shen.deref-forked-literals
				(nthcdr 1 V1986) V1987)))
			(shen/true (shen/simple-error "fork requires a list of literals
"))))

(defun shen/shen.function-calls (V1990 V1991)
  (ignore V1990 V1991)
  (shen/cond
   ((shen/and (shen/cons? V1990)
	      (shen/and (shen/= 'cons (shen/hd V1990))
			(shen/and (shen/cons? (nthcdr 1 V1990))
				  (shen/and
				   (shen/cons? (nthcdr 2 V1990))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V1990)))))))
    (list 'cons
	  (shen/shen.function-calls (shen/hd (nthcdr 1 V1990)) V1991)
	  (shen/shen.function-calls (shen/hd (nthcdr 2 V1990)) V1991)))
   ((shen/cons? V1990) (shen/shen.deref-terms V1990 V1991 nil))
   (shen/true V1990)))

(defun shen/shen.deref-terms (V2000 V2001 V2002)
  (ignore V2000 V2001 V2002) (shen/cond
			      ((shen/and (shen/cons? V2000)
					 (shen/and
					  (shen/= 0 (shen/hd V2000))
					  (shen/and
					   (shen/cons?
					    (nthcdr 1 V2000))
					   (shen/internal/predicate->shen
					    (null (nthcdr 2 V2000))))))
			       (shen/if
				(shen/variable?
				 (shen/hd (nthcdr 1 V2000)))
				(shen/hd (nthcdr 1 V2000))
				(shen/simple-error (shen/cn
						    "attempt to optimise a non-variable "
						    (shen/shen.app
						     (shen/hd
						      (nthcdr 1 V2000))
						     "
"
						     'shen.s)))))
			      ((shen/and (shen/cons? V2000)
					 (shen/and
					  (shen/= 1 (shen/hd V2000))
					  (shen/and
					   (shen/cons?
					    (nthcdr 1 V2000))
					   (shen/internal/predicate->shen
					    (null (nthcdr 2 V2000))))))
			       (shen/if
				(shen/variable?
				 (shen/hd (nthcdr 1 V2000)))
				(list 'shen.lazyderef
				      (shen/hd (nthcdr 1 V2000)) V2001)
				(shen/simple-error (shen/cn
						    "attempt to optimise a non-variable "
						    (shen/shen.app
						     (shen/hd
						      (nthcdr 1 V2000))
						     "
"
						     'shen.s)))))
			      ((shen/and
				(shen/not (shen/element? V2000 V2002))
				(shen/variable? V2000))
			       (list 'shen.deref V2000 V2001))
			      ((shen/and (shen/cons? V2000)
					 (shen/and
					  (shen/= 'lambda
						  (shen/hd V2000))
					  (shen/and
					   (shen/cons?
					    (nthcdr 1 V2000))
					   (shen/and
					    (shen/cons?
					     (nthcdr 2 V2000))
					    (shen/internal/predicate->shen
					     (null (nthcdr 3 V2000)))))))
			       (list 'lambda
				     (shen/hd (nthcdr 1 V2000))
				     (shen/shen.deref-terms
				      (shen/hd (nthcdr 2 V2000)) V2001
				      (append
				       (list
					(shen/hd (nthcdr 1 V2000)))
				       V2002))))
			      ((shen/cons? V2000)
			       (shen/map
				(shen/lambda Z2003
					     (shen/shen.deref-terms
					      Z2003 V2001 V2002))
				V2000))
			      (shen/true V2000)))

(defun shen/shen.compile-head (V2021 V2022 V2023 V2024 V2025)
  (ignore V2021 V2022 V2023 V2024 V2025)
  (cl-flet
      ((tail-trampoline (V2021 V2022 V2023 V2024 V2025)
	 (ignore V2021 V2022 V2023 V2024 V2025)
	 (shen/cond
	  ((shen/and (shen/internal/predicate->shen (null V2022))
		     (shen/internal/predicate->shen (null V2023)))
	   V2025)
	  ((shen/and (shen/cons? V2022)
		     (shen/and (shen/cons? (shen/hd V2022))
			       (shen/and
				(shen/= 'shen.+m
					(shen/hd (shen/hd V2022)))
				(shen/and
				 (shen/cons?
				  (nthcdr 1 (shen/hd V2022)))
				 (shen/internal/predicate->shen
				  (null (nthcdr 2 (shen/hd V2022))))))))
	   (vector
	    (list V2021
		  (append
		   (list 'shen.+m (shen/hd (nthcdr 1 (shen/hd V2022)))
			 V2021)
		   (nthcdr 1 V2022))
		  V2023 V2024 V2025)))
	  ((shen/and (shen/cons? V2022)
		     (shen/and (shen/cons? (shen/hd V2022))
			       (shen/and
				(shen/= 'shen.-m
					(shen/hd (shen/hd V2022)))
				(shen/and
				 (shen/cons?
				  (nthcdr 1 (shen/hd V2022)))
				 (shen/internal/predicate->shen
				  (null (nthcdr 2 (shen/hd V2022))))))))
	   (vector
	    (list V2021
		  (append
		   (list 'shen.-m (shen/hd (nthcdr 1 (shen/hd V2022)))
			 V2021)
		   (nthcdr 1 V2022))
		  V2023 V2024 V2025)))
	  ((shen/and (shen/cons? V2022)
		     (shen/= 'shen.-m (shen/hd V2022)))
	   (vector (list 'shen.-m (nthcdr 1 V2022) V2023 V2024 V2025)))
	  ((shen/and (shen/cons? V2022)
		     (shen/= 'shen.+m (shen/hd V2022)))
	   (vector (list 'shen.+m (nthcdr 1 V2022) V2023 V2024 V2025)))
	  ((shen/and (shen/cons? V2022)
		     (shen/and (shen/cons? V2023)
			       (shen/shen.wildcard? (shen/hd V2022))))
	   (vector
	    (list V2021 (nthcdr 1 V2022) (nthcdr 1 V2023) V2024 V2025)))
	  ((shen/and (shen/cons? V2022)
		     (shen/variable? (shen/hd V2022)))
	   (shen/shen.variable-case V2021 V2022 V2023 V2024 V2025))
	  ((shen/and (shen/= 'shen.-m V2021)
		     (shen/and (shen/cons? V2022)
			       (shen/atom? (shen/hd V2022))))
	   (shen/shen.atom-case-minus V2022 V2023 V2024 V2025))
	  ((shen/and (shen/= 'shen.-m V2021)
		     (shen/and (shen/cons? V2022)
			       (shen/and (shen/cons? (shen/hd V2022))
					 (shen/and
					  (shen/= 'cons
						  (shen/hd
						   (shen/hd V2022)))
					  (shen/and
					   (shen/cons?
					    (nthcdr 1 (shen/hd V2022)))
					   (shen/and
					    (shen/cons?
					     (nthcdr 2 (shen/hd V2022)))
					    (shen/internal/predicate->shen
					     (null
					      (nthcdr 3
						      (shen/hd V2022))))))))))
	   (shen/shen.cons-case-minus V2022 V2023 V2024 V2025))
	  ((shen/and (shen/= 'shen.+m V2021)
		     (shen/and (shen/cons? V2022)
			       (shen/atom? (shen/hd V2022))))
	   (shen/shen.atom-case-plus V2022 V2023 V2024 V2025))
	  ((shen/and (shen/= 'shen.+m V2021)
		     (shen/and (shen/cons? V2022)
			       (shen/and (shen/cons? (shen/hd V2022))
					 (shen/and
					  (shen/= 'cons
						  (shen/hd
						   (shen/hd V2022)))
					  (shen/and
					   (shen/cons?
					    (nthcdr 1 (shen/hd V2022)))
					   (shen/and
					    (shen/cons?
					     (nthcdr 2 (shen/hd V2022)))
					    (shen/internal/predicate->shen
					     (null
					      (nthcdr 3
						      (shen/hd V2022))))))))))
	   (shen/shen.cons-case-plus V2022 V2023 V2024 V2025))
	  (shen/true
	   (shen/simple-error
	    "implementation error in shen.compile-head")))))
    (let
	((result
	  (funcall #'tail-trampoline V2021 V2022 V2023 V2024 V2025)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.variable-case (V2036 V2037 V2038 V2039 V2040)
  (ignore V2036 V2037 V2038 V2039 V2040)
  (shen/cond
   ((shen/and (shen/cons? V2037) (shen/cons? V2038))
    (shen/if (shen/variable? (shen/hd V2038))
	     (shen/shen.compile-head V2036 (nthcdr 1 V2037)
				     (nthcdr 1 V2038) V2039
				     (shen/subst (shen/hd V2038)
						 (shen/hd V2037) V2040))
	     (list 'let (shen/hd V2037) (shen/hd V2038)
		   (shen/shen.compile-head V2036 (nthcdr 1 V2037)
					   (nthcdr 1 V2038) V2039
					   V2040))))
   (shen/true
    (shen/simple-error "implementation error in shen.variable-case"))))

(defun shen/shen.atom-case-minus (V2049 V2050 V2051 V2052)
  (ignore V2049 V2050 V2051 V2052)
  (shen/cond
   ((shen/and (shen/cons? V2049) (shen/cons? V2050))
    (shen/let W2053 (shen/gensym 'Tm)
	      (list 'let W2053
		    (list 'shen.lazyderef (shen/hd V2050) V2051)
		    (list 'if (list '= W2053 (shen/hd V2049))
			  (shen/shen.compile-head 'shen.-m
						  (nthcdr 1 V2049)
						  (nthcdr 1 V2050)
						  V2051 V2052)
			  'false))))
   (shen/true
    (shen/simple-error "implementation error in shen.atom-case-minus"))))

(defun shen/shen.cons-case-minus (V2062 V2063 V2064 V2065)
  (ignore V2062 V2063 V2064 V2065)
  (shen/cond
   ((shen/and (shen/cons? V2062)
	      (shen/and (shen/cons? (shen/hd V2062))
			(shen/and
			 (shen/= 'cons (shen/hd (shen/hd V2062)))
			 (shen/and
			  (shen/cons? (nthcdr 1 (shen/hd V2062)))
			  (shen/and
			   (shen/cons? (nthcdr 2 (shen/hd V2062)))
			   (shen/and
			    (shen/internal/predicate->shen
			     (null (nthcdr 3 (shen/hd V2062))))
			    (shen/cons? V2063)))))))
    (shen/let W2066 (shen/gensym 'Tm)
	      (list 'let W2066
		    (list 'shen.lazyderef (shen/hd V2063) V2064)
		    (list 'if (list 'cons? W2066)
			  (shen/shen.compile-head 'shen.-m
						  (append
						   (list
						    (shen/hd
						     (nthcdr 1
							     (shen/hd
							      V2062)))
						    (shen/hd
						     (nthcdr 2
							     (shen/hd
							      V2062))))
						   (nthcdr 1 V2062))
						  (append
						   (list
						    (list 'hd W2066)
						    (list 'tl W2066))
						   (nthcdr 1 V2063))
						  V2064 V2065)
			  'false))))
   (shen/true
    (shen/simple-error "implementation error in shen.cons-case-minus"))))

(defun shen/shen.atom-case-plus (V2075 V2076 V2077 V2078)
  (ignore V2075 V2076 V2077 V2078)
  (shen/cond
   ((shen/and (shen/cons? V2075) (shen/cons? V2076))
    (shen/let W2079 (shen/gensym 'Tm)
	      (shen/let W2080 (shen/gensym 'GoTo)
			(list 'let W2079
			      (list 'shen.lazyderef (shen/hd V2076)
				    V2077)
			      W2080
			      (list 'freeze
				    (shen/shen.compile-head 'shen.+m
							    (nthcdr 1
								    V2075)
							    (nthcdr 1
								    V2076)
							    V2077
							    V2078))
			      (list 'if
				    (list '= W2079 (shen/hd V2075))
				    (list 'thaw W2080)
				    (list 'if (list 'shen.pvar? W2079)
					  (list 'shen.bind! W2079
						(shen/shen.demode
						 (shen/hd V2075))
						V2077 W2080)
					  'false))))))
   (shen/true
    (shen/simple-error "implementation error in shen.atom-case-plus"))))

(defun shen/shen.cons-case-plus (V2089 V2090 V2091 V2092)
  (ignore V2089 V2090 V2091 V2092)
  (shen/cond
   ((shen/and (shen/cons? V2089)
	      (shen/and (shen/cons? (shen/hd V2089))
			(shen/and
			 (shen/= 'cons (shen/hd (shen/hd V2089)))
			 (shen/and
			  (shen/cons? (nthcdr 1 (shen/hd V2089)))
			  (shen/and
			   (shen/cons? (nthcdr 2 (shen/hd V2089)))
			   (shen/and
			    (shen/internal/predicate->shen
			     (null (nthcdr 3 (shen/hd V2089))))
			    (shen/cons? V2090)))))))
    (shen/let W2093 (shen/gensym 'Tm)
	      (shen/let W2094 (shen/gensym 'GoTo)
			(shen/let W2095
				  (shen/shen.extract-vars
				   (append
				    (list
				     (shen/hd
				      (nthcdr 1 (shen/hd V2089))))
				    (shen/hd
				     (nthcdr 2 (shen/hd V2089)))))
				  (shen/let W2096
					    (shen/shen.tame
					     (shen/hd V2089))
					    (shen/let W2097
						      (shen/shen.extract-vars
						       W2096)
						      (list 'let W2093
							    (list
							     'shen.lazyderef
							     (shen/hd
							      V2090)
							     V2091)
							    W2094
							    (shen/shen.goto
							     W2095
							     (shen/shen.compile-head
							      'shen.+m
							      (nthcdr
							       1 V2089)
							      (nthcdr
							       1 V2090)
							      V2091
							      V2092))
							    (list 'if
								  (list
								   'cons?
								   W2093)
								  (shen/shen.compile-head
								   'shen.+m
								   (nthcdr
								    1
								    (shen/hd
								     V2089))
								   (list
								    (list
								     'hd
								     W2093)
								    (list
								     'tl
								     W2093))
								   V2091
								   (shen/shen.invoke
								    W2094
								    W2095))
								  (list
								   'if
								   (list
								    'shen.pvar?
								    W2093)
								   (shen/shen.stpart
								    W2097
								    (list
								     'shen.bind!
								     W2093
								     (shen/shen.demode
								      W2096)
								     V2091
								     (list
								      'freeze
								      (shen/shen.invoke
								       W2094
								       W2095)))
								    V2091)
								   'false)))))))))
   (shen/true
    (shen/simple-error "implementation error in shen.cons-case-plus"))))

(defun shen/shen.demode (V2098)
  (ignore V2098)
  (cl-flet
      ((tail-trampoline (V2098) (ignore V2098)
	 (shen/cond
	  ((shen/and (shen/cons? V2098)
		     (shen/and (shen/= 'shen.+m (shen/hd V2098))
			       (shen/and (shen/cons? (nthcdr 1 V2098))
					 (shen/internal/predicate->shen
					  (null (nthcdr 2 V2098))))))
	   (vector (list (shen/hd (nthcdr 1 V2098)))))
	  ((shen/and (shen/cons? V2098)
		     (shen/and (shen/= 'shen.-m (shen/hd V2098))
			       (shen/and (shen/cons? (nthcdr 1 V2098))
					 (shen/internal/predicate->shen
					  (null (nthcdr 2 V2098))))))
	   (vector (list (shen/hd (nthcdr 1 V2098)))))
	  ((shen/cons? V2098)
	   (shen/map (shen/lambda Z2099 (shen/shen.demode Z2099))
		     V2098))
	  (shen/true V2098))))
    (let ((result (funcall #'tail-trampoline V2098)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.tame (V2100)
  (ignore V2100)
  (shen/cond ((shen/shen.wildcard? V2100) (shen/gensym 'Y))
	     ((shen/cons? V2100)
	      (shen/map (shen/lambda Z2101 (shen/shen.tame Z2101))
			V2100))
	     (shen/true V2100)))

(defun shen/shen.goto (V2102 V2103)
  (ignore V2102 V2103)
  (shen/cond
   ((shen/internal/predicate->shen (null V2102)) (list 'freeze V2103))
   (shen/true (shen/shen.goto-h V2102 V2103))))

(defun shen/shen.goto-h (V2104 V2105)
  (ignore V2104 V2105)
  (shen/cond ((shen/internal/predicate->shen (null V2104)) V2105)
	     ((shen/cons? V2104)
	      (list 'lambda (shen/hd V2104)
		    (shen/shen.goto-h (nthcdr 1 V2104) V2105)))
	     (shen/true (shen/shen.f-error 'shen.goto-h))))

(defun shen/shen.invoke (V2106 V2107)
  (ignore V2106 V2107)
  (shen/cond
   ((shen/internal/predicate->shen (null V2107)) (list 'thaw V2106))
   (shen/true (append (list V2106) V2107))))

(defun shen/shen.wildcard? (V2108) (ignore V2108) (shen/= V2108 '_))

(defun shen/shen.pvar? (V2109)
  (ignore V2109)
  (shen/and (shen/absvector? V2109)
	    (shen/=
	     (shen/trap-error (shen/<-address V2109 0)
			      (shen/lambda Z2110 'shen.not-pvar))
	     'shen.pvar)))

(defun shen/shen.lazyderef (V2111 V2112)
  (ignore V2111 V2112)
  (cl-flet
      ((tail-trampoline (V2111 V2112) (ignore V2111 V2112)
	 (shen/if (shen/shen.pvar? V2111)
		  (shen/let W2113
			    (shen/<-address V2112
					    (shen/<-address V2111 1))
			    (shen/if (shen/= W2113 'shen.-null-) V2111
				     (vector (list W2113 V2112))))
		  V2111)))
    (let ((result (funcall #'tail-trampoline V2111 V2112)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.deref (V2114 V2115)
  (ignore V2114 V2115)
  (cl-flet
      ((tail-trampoline (V2114 V2115) (ignore V2114 V2115)
	 (shen/cond
	  ((shen/cons? V2114)
	   (append (list (shen/shen.deref (shen/hd V2114) V2115))
		   (shen/shen.deref (nthcdr 1 V2114) V2115)))
	  (shen/true
	   (shen/if (shen/shen.pvar? V2114)
		    (shen/let W2116
			      (shen/<-address V2115
					      (shen/<-address V2114 1))
			      (shen/if (shen/= W2116 'shen.-null-)
				       V2114
				       (vector (list W2116 V2115))))
		    V2114)))))
    (let ((result (funcall #'tail-trampoline V2114 V2115)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.bind! (V2117 V2118 V2119 V2120)
  (ignore V2117 V2118 V2119 V2120)
  (shen/let W2121 (shen/shen.bindv V2117 V2118 V2119)
	    (shen/let W2122 (shen/thaw V2120)
		      (shen/if (shen/= W2122 'false)
			       (shen/shen.unwind V2117 V2119 W2122)
			       W2122))))

(defun shen/shen.bindv (V2123 V2124 V2125)
  (ignore V2123 V2124 V2125)
  (shen/address-> V2125 (shen/<-address V2123 1) V2124))

(defun shen/shen.unwind (V2126 V2127 V2128)
  (ignore V2126 V2127 V2128)
  (shen/do
   (shen/address-> V2127 (shen/<-address V2126 1) 'shen.-null-) V2128))

(defun shen/shen.stpart (V2137 V2138 V2139)
  (ignore V2137 V2138 V2139)
  (shen/cond ((shen/internal/predicate->shen (null V2137)) V2138)
	     ((shen/cons? V2137)
	      (list 'let (shen/hd V2137) (list 'shen.newpv V2139)
		    (list 'shen.gc V2139
			  (shen/shen.stpart (nthcdr 1 V2137) V2138
					    V2139))))
	     (shen/true
	      (shen/simple-error "implementation error in shen.stpart"))))

(defun shen/shen.gc (V2140 V2141)
  (ignore V2140 V2141)
  (shen/if (shen/= V2141 'false)
	   (shen/let W2142 (shen/shen.ticket-number V2140)
		     (shen/do (shen/shen.decrement-ticket W2142 V2140)
			      V2141))
	   V2141))

(defun shen/shen.decrement-ticket (V2143 V2144)
  (ignore V2143 V2144) (shen/address-> V2144 1 (shen/- V2143 1)))

(defun shen/shen.newpv (V2145)
  (ignore V2145)
  (shen/let W2146 (shen/shen.ticket-number V2145)
	    (shen/let W2147 (shen/shen.make-prolog-variable W2146)
		      (shen/let W2148
				(shen/shen.nextticket V2145 W2146)
				W2147))))

(defun shen/shen.ticket-number (V2149)
  (ignore V2149) (shen/<-address V2149 1))

(defun shen/shen.nextticket (V2150 V2151)
  (ignore V2150 V2151)
  (shen/let W2152 (shen/address-> V2150 V2151 'shen.-null-)
	    (shen/address-> W2152 1 (1+ V2151))))

(defun shen/shen.make-prolog-variable (V2153)
  (ignore V2153)
  (shen/address-> (shen/address-> (shen/absvector 2) 0 'shen.pvar) 1
		  V2153))

(defun shen/shen.pvar (V2154)
  (ignore V2154)
  (shen/cn "Var" (shen/shen.app (shen/<-address V2154 1) "" 'shen.a)))

(defun shen/shen.incinfs nil
  (shen/set 'shen.*infs* (1+ (shen/value 'shen.*infs*))))

(defun shen/shen.prolog-vector-size (V2155)
  (ignore V2155)
  (shen/if (shen/and (shen/integer? V2155) (shen/> V2155 0))
	   (shen/set 'shen.*size-prolog-vector* V2155)
	   (shen/simple-error
	    (shen/cn
	     "prolog vector size: size should be a positive integer; not "
	     (shen/shen.app V2155 "" 'shen.a)))))

(defun shen/shen.lzy=! (V2167 V2168 V2169 V2170)
  (ignore V2167 V2168 V2169 V2170)
  (cl-flet
      ((tail-trampoline (V2167 V2168 V2169 V2170)
	 (ignore V2167 V2168 V2169 V2170)
	 (shen/cond ((shen/= V2167 V2168) (shen/thaw V2170))
		    ((shen/and (shen/shen.pvar? V2167)
			       (shen/not
				(shen/shen.occurs-check? V2167
							 (shen/shen.deref
							  V2168 V2169))))
		     (shen/shen.bind! V2167 V2168 V2169 V2170))
		    ((shen/and (shen/shen.pvar? V2168)
			       (shen/not
				(shen/shen.occurs-check? V2168
							 (shen/shen.deref
							  V2167 V2169))))
		     (shen/shen.bind! V2168 V2167 V2169 V2170))
		    ((shen/and (shen/cons? V2167) (shen/cons? V2168))
		     (vector
		      (list
		       (shen/shen.lazyderef (shen/hd V2167) V2169)
		       (shen/shen.lazyderef (shen/hd V2168) V2169)
		       V2169
		       (shen/freeze
			(shen/shen.lzy=!
			 (shen/shen.lazyderef (nthcdr 1 V2167) V2169)
			 (shen/shen.lazyderef (nthcdr 1 V2168) V2169)
			 V2169 V2170)))))
		    (shen/true 'false))))
    (let
	((result (funcall #'tail-trampoline V2167 V2168 V2169 V2170)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.lzy= (V2182 V2183 V2184 V2185)
  (ignore V2182 V2183 V2184 V2185)
  (cl-flet
      ((tail-trampoline (V2182 V2183 V2184 V2185)
	 (ignore V2182 V2183 V2184 V2185)
	 (shen/cond ((shen/= V2182 V2183) (shen/thaw V2185))
		    ((shen/shen.pvar? V2182)
		     (shen/shen.bind! V2182 V2183 V2184 V2185))
		    ((shen/shen.pvar? V2183)
		     (shen/shen.bind! V2183 V2182 V2184 V2185))
		    ((shen/and (shen/cons? V2182) (shen/cons? V2183))
		     (vector
		      (list
		       (shen/shen.lazyderef (shen/hd V2182) V2184)
		       (shen/shen.lazyderef (shen/hd V2183) V2184)
		       V2184
		       (shen/freeze
			(shen/shen.lzy=
			 (shen/shen.lazyderef (nthcdr 1 V2182) V2184)
			 (shen/shen.lazyderef (nthcdr 1 V2183) V2184)
			 V2184 V2185)))))
		    (shen/true 'false))))
    (let
	((result (funcall #'tail-trampoline V2182 V2183 V2184 V2185)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.occurs-check? (V2191 V2192)
  (ignore V2191 V2192)
  (shen/cond ((shen/= V2191 V2192) 'true)
	     ((shen/cons? V2192)
	      (shen/or (shen/shen.occurs-check? V2191 (shen/hd V2192))
		       (shen/shen.occurs-check? V2191 (nthcdr 1 V2192))))
	     (shen/true 'false)))

(defun shen/call (V2193 V2194 V2195 V2196 V2197)
  (ignore V2193 V2194 V2195 V2196 V2197)
  (shen/internal/apply-function-expression
   (shen/internal/apply-function-expression
    (shen/internal/apply-function-expression
     (shen/internal/apply-higher-order-function V2193 (list V2194))
     (list V2195))
    (list V2196))
   (list V2197)))

(defun shen/return (V2204 V2205 V2206 V2207 V2208)
  (ignore V2204 V2205 V2206 V2207 V2208) (shen/shen.deref V2204 V2205))

(defun shen/when (V2215 V2216 V2217 V2218 V2219)
  (ignore V2215 V2216 V2217 V2218 V2219)
  (shen/if V2215 (shen/thaw V2219) 'false))

(defun shen/is (V2220 V2221 V2222 V2223 V2224 V2225)
  (ignore V2220 V2221 V2222 V2223 V2224 V2225)
  (shen/shen.lzy= (shen/shen.lazyderef V2220 V2222)
		  (shen/shen.lazyderef V2221 V2222) V2222 V2225))

(defun shen/is! (V2226 V2227 V2228 V2229 V2230 V2231)
  (ignore V2226 V2227 V2228 V2229 V2230 V2231)
  (shen/shen.lzy=! (shen/shen.lazyderef V2226 V2228)
		   (shen/shen.lazyderef V2227 V2228) V2228 V2231))

(defun shen/bind (V2236 V2237 V2238 V2239 V2240 V2241)
  (ignore V2236 V2237 V2238 V2239 V2240 V2241)
  (shen/shen.bind! V2236 V2237 V2238 V2241))

(defun shen/var? (V2242 V2243 V2244 V2245 V2246)
  (ignore V2242 V2243 V2244 V2245 V2246)
  (shen/if (shen/shen.pvar? (shen/shen.lazyderef V2242 V2243))
	   (shen/thaw V2246) 'false))

(defun shen/shen.print-prolog-vector (V2249)
  (ignore V2249) "|prolog vector|")

(defun shen/fork (V2268 V2269 V2270 V2271 V2272)
  (ignore V2268 V2269 V2270 V2271 V2272) (cl-flet ((tail-trampoline
						     (V2268 V2269
							    V2270
							    V2271
							    V2272)
						     (ignore V2268
							     V2269
							     V2270
							     V2271
							     V2272)
						     (shen/cond
						      ((shen/internal/predicate->shen
							(null V2268))
						       'false)
						      ((shen/cons?
							V2268)
						       (shen/let W2273
								 (shen/internal/apply-function-expression
								  (shen/internal/apply-function-expression
								   (shen/internal/apply-function-expression
								    (shen/internal/apply-function-expression
								     (shen/hd
								      V2268)
								     (list
								      V2269))
								    (list
								     V2270))
								   (list
								    V2271))
								  (list
								   V2272))
								 (shen/if
								  (shen/=
								   W2273
								   'false)
								  (vector
								   (list
								    (nthcdr
								     1
								     V2268)
								    V2269
								    V2270
								    V2271
								    V2272))
								  W2273)))
						      (shen/true
						       (shen/simple-error
							"fork expects a list of literals
")))))
					   (let
					       ((result
						 (funcall
						  #'tail-trampoline
						  V2268 V2269 V2270
						  V2271 V2272)))
					     (while (vectorp result)
					       (setq result
						     (apply
						      #'tail-trampoline
						      (aref result 0))))
					     result)))

(defun shen/findall (V2274 V2275 V2276 V2277 V2278 V2279 V2280)
  (ignore V2274 V2275 V2276 V2277 V2278 V2279 V2280)
  (shen/if (shen/shen.unlocked? V2278)
	   (shen/let W2281 (shen/shen.newpv V2277)
		     (shen/shen.gc V2277
				   (shen/do (shen/shen.incinfs)
					    (shen/is W2281 nil V2277
						     V2278 V2279
						     (shen/freeze
						      (shen/shen.findall-h
						       V2274 V2275
						       V2276 W2281
						       V2277 V2278
						       V2279 V2280))))))
	   'false))

(defun shen/shen.findall-h
    (V2282 V2283 V2284 V2285 V2286 V2287 V2288 V2289)
  (ignore V2282 V2283 V2284 V2285 V2286 V2287 V2288 V2289)
  (shen/let W2290
	    (shen/if (shen/shen.unlocked? V2287)
		     (shen/do (shen/shen.incinfs)
			      (shen/call V2283 V2286 V2287 V2288
					 (shen/freeze
					  (shen/shen.overbind V2282
							      V2285
							      V2286
							      V2287
							      V2288
							      V2289))))
		     'false)
	    (shen/if (shen/= W2290 'false)
		     (shen/if (shen/shen.unlocked? V2287)
			      (shen/do (shen/shen.incinfs)
				       (shen/is! V2284 V2285 V2286
						 V2287 V2288 V2289))
			      'false)
		     W2290)))

(defun shen/shen.overbind (V2297 V2298 V2299 V2300 V2301 V2302)
  (ignore V2297 V2298 V2299 V2300 V2301 V2302)
  (shen/do
   (shen/shen.bindv V2298
		    (append (list (shen/shen.deref V2297 V2299))
			    (shen/shen.lazyderef V2298 V2299))
		    V2299)
   'false))

(defun shen/occurs-check (V2305)
  (ignore V2305) (shen/cond
		  ((shen/= '+ V2305) (shen/set 'shen.*occurs* 'true))
		  ((shen/= '- V2305) (shen/set 'shen.*occurs* 'false))
		  (shen/true (shen/simple-error "occurs-check expects a + or a -.
"))))

(defun shen/shen.f-error (V5938)
  (ignore V5938) (shen/do (shen/pr (shen/cn "partial function "
					    (shen/shen.app V5938 ";
"
							   'shen.a))
				   (shen/stoutput))
			  (shen/do
			   (shen/if
			    (shen/and
			     (shen/not (shen/shen.tracked? V5938))
			     (shen/y-or-n?
			      (shen/cn "track "
				       (shen/shen.app V5938 "? "
						      'shen.a))))
			    (shen/shen.track-function (shen/ps V5938))
			    'shen.ok)
			   (shen/simple-error "aborted"))))

(defun shen/shen.tracked? (V5939)
  (ignore V5939) (shen/element? V5939 (shen/value 'shen.*tracking*)))

(defun shen/track (V5940)
  (ignore V5940)
  (shen/let W5941 (shen/ps V5940) (shen/shen.track-function W5941)))

(defun shen/shen.track-function (V5944)
  (ignore V5944)
  (shen/cond
   ((shen/and (shen/cons? V5944)
	      (shen/and (shen/= 'defun (shen/hd V5944))
			(shen/and (shen/cons? (nthcdr 1 V5944))
				  (shen/and
				   (shen/cons? (nthcdr 2 V5944))
				   (shen/and
				    (shen/cons? (nthcdr 3 V5944))
				    (shen/internal/predicate->shen
				     (null (nthcdr 4 V5944))))))))
    (shen/let W5945
	      (list 'defun (shen/hd (nthcdr 1 V5944))
		    (shen/hd (nthcdr 2 V5944))
		    (shen/shen.insert-tracking-code
		     (shen/hd (nthcdr 1 V5944))
		     (shen/hd (nthcdr 2 V5944))
		     (shen/hd (nthcdr 3 V5944))))
	      (shen/let W5946 (shen/eval-kl W5945)
			(shen/let W5947
				  (shen/set 'shen.*tracking*
					    (shen/adjoin
					     (shen/hd (nthcdr 1 V5944))
					     (shen/value
					      'shen.*tracking*)))
				  (shen/hd (nthcdr 1 V5944))))))
   (shen/true
    (shen/simple-error "implementation error in shen.track-function"))))

(defun shen/shen.insert-tracking-code (V5948 V5949 V5950)
  (ignore V5948 V5949 V5950)
  (list 'do
	(list 'set 'shen.*call* (list '+ (list 'value 'shen.*call*) 1))
	(list 'do
	      (list 'shen.input-track (list 'value 'shen.*call*) V5948
		    (shen/shen.cons-form
		     (shen/shen.prolog-track V5950 V5949)))
	      (list 'do (list 'shen.terpri-or-read-char)
		    (list 'let 'Result V5950
			  (list 'do
				(list 'shen.output-track
				      (list 'value 'shen.*call*) V5948
				      'Result)
				(list 'do
				      (list 'set 'shen.*call*
					    (list '-
						  (list 'value
							'shen.*call*)
						  1))
				      (list 'do
					    (list
					     'shen.terpri-or-read-char)
					    'Result))))))))

(defun shen/shen.prolog-track (V5951 V5952)
  (ignore V5951 V5952)
  (shen/cond ((shen/= (shen/occurrences 'shen.incinfs V5951) 0) V5952)
	     (shen/true
	      (shen/shen.vector-dereference V5952
					    (shen/shen.vector-parameter
					     V5952)))))

(defun shen/shen.vector-parameter (V5955)
  (ignore V5955)
  (cl-flet
      ((tail-trampoline (V5955) (ignore V5955)
	 (shen/cond ((shen/internal/predicate->shen (null V5955)) nil)
		    ((shen/and (shen/cons? V5955)
			       (shen/and (shen/cons? (nthcdr 1 V5955))
					 (shen/and
					  (shen/cons? (nthcdr 2 V5955))
					  (shen/and
					   (shen/cons?
					    (nthcdr 3 V5955))
					   (shen/internal/predicate->shen
					    (null (nthcdr 4 V5955)))))))
		     (shen/hd V5955))
		    ((shen/cons? V5955)
		     (vector (list (nthcdr 1 V5955))))
		    (shen/true
		     (shen/shen.f-error 'shen.vector-parameter)))))
    (let ((result (funcall #'tail-trampoline V5955)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.vector-dereference (V5958 V5959)
  (ignore V5958 V5959)
  (shen/cond ((shen/internal/predicate->shen (null V5959)) V5958)
	     ((shen/and (shen/cons? V5958)
			(shen/and (shen/cons? (nthcdr 1 V5958))
				  (shen/and
				   (shen/cons? (nthcdr 2 V5958))
				   (shen/and
				    (shen/cons? (nthcdr 3 V5958))
				    (shen/internal/predicate->shen
				     (null (nthcdr 4 V5958)))))))
	      V5958)
	     ((shen/cons? V5958)
	      (append (list (list 'shen.deref (shen/hd V5958) V5959))
		      (shen/shen.vector-dereference (nthcdr 1 V5958)
						    V5959)))
	     (shen/true (shen/shen.f-error 'shen.vector-dereference))))

(defun shen/step (V5962)
  (ignore V5962) (shen/cond
		  ((shen/= '+ V5962) (shen/set 'shen.*step* 'true))
		  ((shen/= '- V5962) (shen/set 'shen.*step* 'false))
		  (shen/true (shen/simple-error "step expects a + or a -.
"))))

(defun shen/step? nil (shen/value 'shen.*step*))

(defun shen/spy (V5965)
  (ignore V5965) (shen/cond
		  ((shen/= '+ V5965)
		   (shen/do (shen/set 'shen.*watching* 'true)
			    (shen/set 'shen.*spy* 'true)))
		  ((shen/= '- V5965)
		   (shen/do (shen/set 'shen.*watching* 'false)
			    (shen/set 'shen.*spy* 'false)))
		  (shen/true (shen/simple-error "spy expects a + or a -.
"))))

(defun shen/spy? nil (shen/value 'shen.*spy*))

(defun shen/shen.terpri-or-read-char nil
  (shen/if (shen/value 'shen.*step*)
	   (shen/shen.check-byte
	    (shen/read-byte (shen/value '*stinput*)))
	   (shen/nl 1)))

(defun shen/shen.check-byte (V5968)
  (ignore V5968)
  (shen/cond ((shen/= 94 V5968) (shen/simple-error "aborted"))
	     (shen/true 'true)))

(defun shen/shen.input-track (V5969 V5970 V5971)
  (ignore V5969 V5970 V5971) (shen/do (shen/pr (shen/cn "
"
							(shen/shen.app
							 (shen/shen.spaces
							  V5969)
							 (shen/cn "<"
								  (shen/shen.app
								   V5969
								   (shen/cn
								    "> Inputs to "
								    (shen/shen.app
								     V5970
								     (shen/cn
								      " 
"
								      (shen/shen.app
								       (shen/shen.spaces
									V5969)
								       ""
								       'shen.a))
								     'shen.a))
								   'shen.a))
							 'shen.a))
					       (shen/stoutput))
				      (shen/shen.recursively-print
				       V5971)))

(defun shen/shen.recursively-print (V5974)
  (ignore V5974)
  (cl-flet
      ((tail-trampoline (V5974) (ignore V5974)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V5974))
	   (shen/pr " ==>" (shen/stoutput)))
	  ((shen/cons? V5974)
	   (shen/do (shen/print (shen/hd V5974))
		    (shen/do (shen/pr ", " (shen/stoutput))
			     (vector (list (nthcdr 1 V5974))))))
	  (shen/true
	   (shen/simple-error
	    "implementation error in shen.recursively-print")))))
    (let ((result (funcall #'tail-trampoline V5974)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.spaces (V5975)
  (ignore V5975)
  (shen/cond ((shen/= 0 V5975) "")
	     (shen/true
	      (shen/cn " " (shen/shen.spaces (shen/- V5975 1))))))

(defun shen/shen.output-track (V5976 V5977 V5978)
  (ignore V5976 V5977 V5978) (shen/pr (shen/cn "
"
					       (shen/shen.app
						(shen/shen.spaces
						 V5976)
						(shen/cn "<"
							 (shen/shen.app
							  V5976
							  (shen/cn
							   "> Output from "
							   (shen/shen.app
							    V5977
							    (shen/cn " 
"
								     (shen/shen.app
								      (shen/shen.spaces
								       V5976)
								      (shen/cn
								       "==> "
								       (shen/shen.app
									V5978
									""
									'shen.s))
								      'shen.a))
							    'shen.a))
							  'shen.a))
						'shen.a))
				      (shen/stoutput)))

(defun shen/untrack (V5979)
  (ignore V5979)
  (shen/do
   (shen/set 'shen.*tracking*
	     (shen/remove V5979 (shen/value 'shen.*tracking*)))
   (shen/do
    (shen/trap-error (shen/eval (shen/ps V5979))
		     (shen/lambda Z5980 V5979))
    V5979)))

(defun shen/remove (V5981 V5982)
  (ignore V5981 V5982) (shen/shen.remove-h V5981 V5982 nil))

(defun shen/shen.remove-h (V5992 V5993 V5994)
  (ignore V5992 V5993 V5994)
  (cl-flet
      ((tail-trampoline (V5992 V5993 V5994) (ignore V5992 V5993 V5994)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V5993))
	   (shen/reverse V5994))
	  ((shen/and (shen/cons? V5993) (shen/= V5992 (shen/hd V5993)))
	   (vector (list (shen/hd V5993) (nthcdr 1 V5993) V5994)))
	  ((shen/cons? V5993)
	   (vector
	    (list V5992 (nthcdr 1 V5993)
		  (append (list (shen/hd V5993)) V5994))))
	  (shen/true
	   (shen/simple-error "implementation error in shen.remove-h")))))
    (let ((result (funcall #'tail-trampoline V5992 V5993 V5994)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/profile (V5995)
  (ignore V5995)
  (shen/do
   (shen/set 'shen.*profiled*
	     (append (list V5995) (shen/value 'shen.*profiled*)))
   (shen/shen.profile-help (shen/ps V5995))))

(defun shen/shen.profile-help (V5998)
  (ignore V5998) (shen/cond
		  ((shen/and (shen/cons? V5998)
			     (shen/and (shen/= 'defun (shen/hd V5998))
				       (shen/and
					(shen/cons? (nthcdr 1 V5998))
					(shen/and
					 (shen/cons? (nthcdr 2 V5998))
					 (shen/and
					  (shen/cons? (nthcdr 3 V5998))
					  (shen/internal/predicate->shen
					   (null (nthcdr 4 V5998))))))))
		   (shen/let W5999 (shen/gensym 'shen.f)
			     (shen/let W6000
				       (list 'defun
					     (shen/hd (nthcdr 1 V5998))
					     (shen/hd (nthcdr 2 V5998))
					     (shen/shen.profile-func
					      (shen/hd
					       (nthcdr 1 V5998))
					      (shen/hd
					       (nthcdr 2 V5998))
					      (append (list W5999)
						      (shen/hd
						       (nthcdr 2 V5998)))))
				       (shen/let W6001
						 (list 'defun W5999
						       (shen/hd
							(nthcdr 2
								V5998))
						       (shen/subst
							W5999
							(shen/hd
							 (nthcdr 1
								 V5998))
							(shen/hd
							 (nthcdr 3
								 V5998))))
						 (shen/let W6002
							   (shen/eval-kl
							    W6000)
							   (shen/let
							    W6003
							    (shen/eval-kl
							     W6001)
							    (shen/hd
							     (nthcdr 1
								     V5998))))))))
		  (shen/true (shen/simple-error "Cannot profile.
"))))

(defun shen/unprofile (V6004)
  (ignore V6004)
  (shen/do
   (shen/set 'shen.*profiled*
	     (shen/remove V6004 (shen/value 'shen.*profiled*)))
   (shen/trap-error (shen/eval (shen/ps V6004))
		    (shen/lambda Z6005 V6004))))

(defun shen/shen.profiled? (V6006)
  (ignore V6006) (shen/element? V6006 (shen/value 'shen.*profiled*)))

(defun shen/shen.profile-func (V6007 V6008 V6009)
  (ignore V6007 V6008 V6009)
  (list 'let 'Start (list 'get-time 'run)
	(list 'let 'Result V6009
	      (list 'let 'Finish
		    (list '- (list 'get-time 'run) 'Start)
		    (list 'let 'Record
			  (list 'shen.put-profile V6007
				(list '+
				      (list 'shen.get-profile V6007)
				      'Finish))
			  'Result)))))

(defun shen/profile-results (V6010)
  (ignore V6010)
  (shen/let W6011 (shen/shen.get-profile V6010)
	    (shen/let W6012 (shen/shen.put-profile V6010 0)
		      (shen/@p V6010 W6011))))

(defun shen/shen.get-profile (V6013)
  (ignore V6013)
  (shen/trap-error
   (shen/get V6013 'profile (shen/value '*property-vector*))
   (shen/lambda Z6014 0)))

(defun shen/shen.put-profile (V6015 V6016)
  (ignore V6015 V6016)
  (shen/put V6015 'profile V6016 (shen/value '*property-vector*)))

(defun shen/load (V1262)
  (ignore V1262) (shen/let W1263 (shen/value 'shen.*tc*) (shen/let
							  W1264
							  (shen/let
							   W1265
							   (shen/get-time
							    'run)
							   (shen/let
							    W1266
							    (shen/shen.load-help
							     W1263
							     (shen/read-file
							      V1262))
							    (shen/let
							     W1267
							     (shen/get-time
							      'run)
							     (shen/let
							      W1268
							      (shen/-
							       W1267
							       W1265)
							      (shen/let
							       W1269
							       (shen/pr
								(shen/cn
								 "
run time: "
								 (shen/cn
								  (shen/str
								   W1268)
								  " secs
"))
								(shen/stoutput))
							       W1266)))))
							  (shen/let
							   W1270
							   (shen/if
							    W1263
							    (shen/pr
							     (shen/cn "
typechecked in "
								      (shen/shen.app
								       (shen/inferences)
								       " inferences
"
								       'shen.a))
							     (shen/stoutput))
							    'shen.skip)
							   'loaded))))

(defun shen/shen.load-help (V1273 V1274)
  (ignore V1273 V1274)
  (shen/cond ((shen/= 'false V1273) (shen/shen.eval-and-print V1274))
	     (shen/true (shen/shen.check-eval-and-print V1274))))

(defun shen/shen.eval-and-print (V1275)
  (ignore V1275) (shen/shen.for-each (shen/lambda Z1276 (shen/pr
							 (shen/shen.app
							  (shen/eval-kl
							   (shen/shen.shen->kl
							    Z1276))
							  "
"
							  'shen.s)
							 (shen/stoutput)))
				     V1275))

(defun shen/shen.check-eval-and-print (V1277)
  (ignore V1277)
  (shen/let W1278
	    (shen/mapcan
	     (shen/lambda Z1279 (shen/shen.typetable Z1279)) V1277)
	    (shen/let W1280
		      (shen/trap-error (shen/shen.assumetypes W1278)
				       (shen/lambda Z1281
						    (shen/shen.unwind-types
						     Z1281 W1278)))
		      (shen/trap-error (shen/shen.work-through V1277)
				       (shen/lambda Z1282
						    (shen/shen.unwind-types
						     Z1282 W1278))))))

(defun shen/shen.typetable (V1287)
  (ignore V1287) (shen/cond
		  ((shen/and (shen/cons? V1287)
			     (shen/and
			      (shen/= 'define (shen/hd V1287))
			      (shen/and (shen/cons? (nthcdr 1 V1287))
					(shen/and
					 (shen/cons? (nthcdr 2 V1287))
					 (shen/=
					  '{ (shen/hd (nthcdr 2 V1287)))))))
		   (list (shen/hd (nthcdr 1 V1287))
			 (shen/shen.rectify-type
			  (shen/shen.type-F (shen/hd (nthcdr 1 V1287))
					    (nthcdr 3 V1287)))))
		  ((shen/and (shen/cons? V1287)
			     (shen/and
			      (shen/= 'define (shen/hd V1287))
			      (shen/cons? (nthcdr 1 V1287))))
		   (shen/simple-error (shen/cn "missing { in "
					       (shen/shen.app
						(shen/hd
						 (nthcdr 1 V1287))
						"
"
						'shen.a))))
		  (shen/true nil)))

(defun shen/shen.type-F (V1294 V1295)
  (ignore V1294 V1295) (shen/cond
			((shen/and (shen/cons? V1295)
				   (shen/= '} (shen/hd V1295)))
			 nil)
			((shen/cons? V1295)
			 (append (list (shen/hd V1295))
				 (shen/shen.type-F V1294
						   (nthcdr 1 V1295))))
			(shen/true (shen/simple-error (shen/cn
						       "missing } in "
						       (shen/shen.app
							V1294 "
"
							'shen.a))))))

(defun shen/shen.assumetypes (V1298)
  (ignore V1298)
  (cl-flet
      ((tail-trampoline (V1298) (ignore V1298)
	 (shen/cond ((shen/internal/predicate->shen (null V1298)) nil)
		    ((shen/and (shen/cons? V1298)
			       (shen/cons? (nthcdr 1 V1298)))
		     (shen/do
		      (shen/declare (shen/hd V1298)
				    (shen/hd (nthcdr 1 V1298)))
		      (vector (list (nthcdr 2 V1298)))))
		    (shen/true
		     (shen/simple-error
		      "implementation error in shen.assumetype")))))
    (let ((result (funcall #'tail-trampoline V1298)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.unwind-types (V1303 V1304)
  (ignore V1303 V1304)
  (cl-flet
      ((tail-trampoline (V1303 V1304) (ignore V1303 V1304)
	 (shen/cond
	  ((shen/and (shen/cons? V1304) (shen/cons? (nthcdr 1 V1304)))
	   (shen/do (shen/destroy (shen/hd V1304))
		    (vector (list V1303 (nthcdr 2 V1304)))))
	  (shen/true (shen/simple-error (shen/error-to-string V1303))))))
    (let ((result (funcall #'tail-trampoline V1303 V1304)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.work-through (V1307)
  (ignore V1307) (cl-flet ((tail-trampoline (V1307) (ignore V1307)
			     (shen/cond
			      ((shen/internal/predicate->shen
				(null V1307))
			       nil)
			      ((shen/and (shen/cons? V1307)
					 (shen/and
					  (shen/cons? (nthcdr 1 V1307))
					  (shen/and
					   (shen/cons?
					    (nthcdr 2 V1307))
					   (shen/=
					    (shen/hd (nthcdr 1 V1307))
					    (shen/intern ":")))))
			       (shen/let W1308
					 (shen/shen.typecheck
					  (shen/hd V1307)
					  (shen/hd (nthcdr 2 V1307)))
					 (shen/if
					  (shen/= W1308 'false)
					  (shen/shen.type-error)
					  (shen/let W1309
						    (shen/eval-kl
						     (shen/shen.shen->kl
						      (shen/hd V1307)))
						    (shen/let W1310
							      (shen/pr
							       (shen/shen.app
								W1309
								(shen/cn
								 " : "
								 (shen/shen.app
								  (shen/shen.pretty-type
								   W1308)
								  "
"
								  'shen.r))
								'shen.s)
							       (shen/stoutput))
							      (vector
							       (list
								(nthcdr
								 3
								 V1307))))))))
			      ((shen/cons? V1307)
			       (vector
				(list
				 (append
				  (list (shen/hd V1307)
					(shen/intern ":") 'A)
				  (nthcdr 1 V1307)))))
			      (shen/true
			       (shen/simple-error
				"implementation error in shen.work-through")))))
		   (let ((result (funcall #'tail-trampoline V1307)))
		     (while (vectorp result)
		       (setq result
			     (apply #'tail-trampoline (aref result 0))))
		     result)))

(defun shen/shen.pretty-type (V1312)
  (ignore V1312)
  (shen/cond
   ((shen/and (shen/cons? V1312)
	      (shen/and (shen/cons? (shen/hd V1312))
			(shen/and
			 (shen/= 'list (shen/hd (shen/hd V1312)))
			 (shen/and
			  (shen/cons? (nthcdr 1 (shen/hd V1312)))
			  (shen/and
			   (shen/internal/predicate->shen
			    (null (nthcdr 2 (shen/hd V1312))))
			   (shen/and (shen/cons? (nthcdr 1 V1312))
				     (shen/and
				      (shen/= '-->
					      (shen/hd
					       (nthcdr 1 V1312)))
				      (shen/and
				       (shen/cons? (nthcdr 2 V1312))
				       (shen/and
					(shen/cons?
					 (shen/hd (nthcdr 2 V1312)))
					(shen/and
					 (shen/= 'str
						 (shen/hd
						  (shen/hd
						   (nthcdr 2 V1312))))
					 (shen/and
					  (shen/cons?
					   (nthcdr 1
						   (shen/hd
						    (nthcdr 2 V1312))))
					  (shen/and
					   (shen/cons?
					    (shen/hd
					     (nthcdr 1
						     (shen/hd
						      (nthcdr 2 V1312)))))
					   (shen/and
					    (shen/= 'list
						    (shen/hd
						     (shen/hd
						      (nthcdr 1
							      (shen/hd
							       (nthcdr
								2
								V1312))))))
					    (shen/and
					     (shen/cons?
					      (nthcdr 1
						      (shen/hd
						       (nthcdr 1
							       (shen/hd
								(nthcdr
								 2
								 V1312))))))
					     (shen/and
					      (shen/internal/predicate->shen
					       (null
						(nthcdr 2
							(shen/hd
							 (nthcdr 1
								 (shen/hd
								  (nthcdr
								   2
								   V1312)))))))
					      (shen/and
					       (shen/cons?
						(nthcdr 2
							(shen/hd
							 (nthcdr 2
								 V1312))))
					       (shen/and
						(shen/internal/predicate->shen
						 (null
						  (nthcdr 3
							  (shen/hd
							   (nthcdr 2
								   V1312)))))
						(shen/and
						 (shen/internal/predicate->shen
						  (null
						   (nthcdr 3 V1312)))
						 (shen/=
						  (shen/hd
						   (nthcdr 1
							   (shen/hd
							    V1312)))
						  (shen/hd
						   (nthcdr 1
							   (shen/hd
							    (nthcdr 1
								    (shen/hd
								     (nthcdr
								      2
								      V1312)))))))))))))))))))))))))
    (append
     (list (shen/hd (nthcdr 1 (shen/hd (nthcdr 2 V1312)))) '==>)
     (nthcdr 2 (shen/hd (nthcdr 2 V1312)))))
   ((shen/cons? V1312)
    (shen/map (shen/lambda Z1313 (shen/shen.pretty-type Z1313)) V1312))
   (shen/true V1312)))

(defun shen/shen.type-error nil
  (shen/simple-error "type error
"))

(defun shen/bootstrap (V1314)
  (ignore V1314)
  (shen/let W1315 (shen/shen.klfile V1314)
	    (shen/let W1316 (shen/read-file V1314)
		      (shen/let W1317 (shen/open W1315 'out)
				(shen/let W1318
					  (shen/map
					   (shen/lambda Z1319
							(shen/shen.partial
							 (shen/shen.shen->kl-h
							  Z1319)))
					   W1316)
					  (shen/let W1320
						    (shen/shen.write-kl
						     W1318 W1317)
						    W1315))))))

(defun shen/shen.partial (V1321)
  (ignore V1321)
  (shen/cond
   ((shen/and (shen/cons? V1321)
	      (shen/and (shen/= 'shen.f-error (shen/hd V1321))
			(shen/and (shen/cons? (nthcdr 1 V1321))
				  (shen/internal/predicate->shen
				   (null (nthcdr 2 V1321))))))
    (list 'simple-error
	  (shen/cn "partial function "
		   (shen/str (shen/hd (nthcdr 1 V1321))))))
   ((shen/cons? V1321)
    (shen/map (shen/lambda Z1322 (shen/shen.partial Z1322)) V1321))
   (shen/true V1321)))

(defun shen/shen.write-kl (V1325 V1326)
  (ignore V1325 V1326)
  (cl-flet
      ((tail-trampoline (V1325 V1326) (ignore V1325 V1326)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V1325))
	   (shen/close V1326))
	  ((shen/and (shen/cons? V1325) (shen/cons? (shen/hd V1325)))
	   (vector
	    (list (nthcdr 1 V1325)
		  (shen/do
		   (shen/shen.write-kl-h (shen/hd V1325) V1326) V1326))))
	  ((shen/cons? V1325) (vector (list (nthcdr 1 V1325) V1326)))
	  (shen/true (shen/shen.f-error 'shen.write-kl)))))
    (let ((result (funcall #'tail-trampoline V1325 V1326)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.write-kl-h (V1329 V1330)
  (ignore V1329 V1330) (shen/cond
			((shen/and (shen/cons? V1329)
				   (shen/and
				    (shen/= 'defun (shen/hd V1329))
				    (shen/and
				     (shen/cons? (nthcdr 1 V1329))
				     (shen/and
				      (shen/= 'fail
					      (shen/hd
					       (nthcdr 1 V1329)))
				      (shen/and
				       (shen/cons? (nthcdr 2 V1329))
				       (shen/and
					(shen/internal/predicate->shen
					 (null
					  (shen/hd (nthcdr 2 V1329))))
					(shen/and
					 (shen/cons? (nthcdr 3 V1329))
					 (shen/internal/predicate->shen
					  (null (nthcdr 4 V1329))))))))))
			 (shen/pr "(defun fail () shen.fail!)" V1330))
			(shen/true (shen/pr (shen/shen.app V1329 "

"
							   'shen.r)
					    V1330))))

(defun shen/shen.klfile (V1331)
  (ignore V1331)
  (shen/cond ((shen/= "" V1331) ".kl") ((shen/= ".shen" V1331) ".kl")
	     ((shen/shen.+string? V1331)
	      (concat (concat (shen/hdstr V1331))
		      (shen/shen.klfile (shen/tlstr V1331))))
	     (shen/true (shen/shen.f-error 'shen.klfile))))

(defun shen/print (V7061)
  (ignore V7061)
  (shen/let W7062 (shen/shen.insert V7061 "~S")
	    (shen/let W7063 (shen/pr W7062 (shen/stoutput)) V7061)))

(defun shen/pr (String Stream)
  "Write STRING to STREAM, honoring `*hush*' for standard output only.
The Shen 43.9 kernel silences every stream when `*hush*' is true, which
prevents `write', `load' and other file-output functions from working while
hushed.  Silence only `*stoutput*' so `-q' / hushed batch runs can still
write files."
  (if
      (and (eq (shen/value '*hush*) 'true) (eq Stream (shen/stoutput)))
      String
    (if (shen/char-stream? Stream) (shen/write-string String Stream)
      (shen/shen.write-chars String Stream
			     (shen/shen.string->byte String 0) 1))))

(defun shen/shen.string->byte (V7066 V7067)
  (ignore V7066 V7067)
  (shen/trap-error (shen/string->n (shen/pos V7066 V7067))
		   (shen/lambda Z7068 'shen.eos)))

(defun shen/shen.write-chars (V7069 V7070 V7071 V7072)
  (ignore V7069 V7070 V7071 V7072)
  (cl-flet
      ((tail-trampoline (V7069 V7070 V7071 V7072)
	 (ignore V7069 V7070 V7071 V7072)
	 (shen/cond ((shen/= 'shen.eos V7071) V7069)
		    (shen/true
		     (vector
		      (list V7069 V7070
			    (shen/do (shen/write-byte V7071 V7070)
				     (shen/shen.string->byte V7069
							     V7072))
			    (1+ V7072)))))))
    (let
	((result (funcall #'tail-trampoline V7069 V7070 V7071 V7072)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.mkstr (V7073 V7074)
  (ignore V7073 V7074)
  (shen/cond
   ((shen/string? V7073)
    (shen/shen.mkstr-l (shen/shen.proc-nl V7073) V7074))
   (shen/true (shen/shen.mkstr-r (list 'shen.proc-nl V7073) V7074))))

(defun shen/shen.mkstr-l (V7079 V7080)
  (ignore V7079 V7080)
  (cl-flet
      ((tail-trampoline (V7079 V7080) (ignore V7079 V7080)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V7080)) V7079)
	  ((shen/cons? V7080)
	   (vector
	    (list (shen/shen.insert-l (shen/hd V7080) V7079)
		  (nthcdr 1 V7080))))
	  (shen/true
	   (shen/simple-error "implementation error in shen.mkstr-l")))))
    (let ((result (funcall #'tail-trampoline V7079 V7080)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.insert-l (V7087 V7088)
  (ignore V7087 V7088)
  (shen/cond ((shen/= "" V7088) "")
	     ((shen/and (shen/shen.+string? V7088)
			(shen/and (shen/= "~" (shen/hdstr V7088))
				  (shen/and
				   (shen/shen.+string?
				    (shen/tlstr V7088))
				   (shen/= "A"
					   (shen/hdstr
					    (shen/tlstr V7088))))))
	      (list 'shen.app V7087 (shen/tlstr (shen/tlstr V7088))
		    'shen.a))
	     ((shen/and (shen/shen.+string? V7088)
			(shen/and (shen/= "~" (shen/hdstr V7088))
				  (shen/and
				   (shen/shen.+string?
				    (shen/tlstr V7088))
				   (shen/= "R"
					   (shen/hdstr
					    (shen/tlstr V7088))))))
	      (list 'shen.app V7087 (shen/tlstr (shen/tlstr V7088))
		    'shen.r))
	     ((shen/and (shen/shen.+string? V7088)
			(shen/and (shen/= "~" (shen/hdstr V7088))
				  (shen/and
				   (shen/shen.+string?
				    (shen/tlstr V7088))
				   (shen/= "S"
					   (shen/hdstr
					    (shen/tlstr V7088))))))
	      (list 'shen.app V7087 (shen/tlstr (shen/tlstr V7088))
		    'shen.s))
	     ((shen/shen.+string? V7088)
	      (shen/shen.factor-cn
	       (list 'cn (shen/hdstr V7088)
		     (shen/shen.insert-l V7087 (shen/tlstr V7088)))))
	     ((shen/and (shen/cons? V7088)
			(shen/and (shen/= 'cn (shen/hd V7088))
				  (shen/and
				   (shen/cons? (nthcdr 1 V7088))
				   (shen/and
				    (shen/cons? (nthcdr 2 V7088))
				    (shen/internal/predicate->shen
				     (null (nthcdr 3 V7088)))))))
	      (list 'cn (shen/hd (nthcdr 1 V7088))
		    (shen/shen.insert-l V7087
					(shen/hd (nthcdr 2 V7088)))))
	     ((shen/and (shen/cons? V7088)
			(shen/and (shen/= 'shen.app (shen/hd V7088))
				  (shen/and
				   (shen/cons? (nthcdr 1 V7088))
				   (shen/and
				    (shen/cons? (nthcdr 2 V7088))
				    (shen/and
				     (shen/cons? (nthcdr 3 V7088))
				     (shen/internal/predicate->shen
				      (null (nthcdr 4 V7088))))))))
	      (append
	       (list 'shen.app (shen/hd (nthcdr 1 V7088))
		     (shen/shen.insert-l V7087
					 (shen/hd (nthcdr 2 V7088))))
	       (nthcdr 3 V7088)))
	     (shen/true
	      (shen/simple-error
	       "implementation error in shen.insert-l"))))

(defun shen/shen.factor-cn (V7089)
  (ignore V7089)
  (shen/cond
   ((shen/and (shen/cons? V7089)
	      (shen/and (shen/= 'cn (shen/hd V7089))
			(shen/and (shen/cons? (nthcdr 1 V7089))
				  (shen/and
				   (shen/cons? (nthcdr 2 V7089))
				   (shen/and
				    (shen/cons?
				     (shen/hd (nthcdr 2 V7089)))
				    (shen/and
				     (shen/= 'cn
					     (shen/hd
					      (shen/hd
					       (nthcdr 2 V7089))))
				     (shen/and
				      (shen/cons?
				       (nthcdr 1
					       (shen/hd
						(nthcdr 2 V7089))))
				      (shen/and
				       (shen/cons?
					(nthcdr 2
						(shen/hd
						 (nthcdr 2 V7089))))
				       (shen/and
					(shen/internal/predicate->shen
					 (null
					  (nthcdr 3
						  (shen/hd
						   (nthcdr 2 V7089)))))
					(shen/and
					 (shen/internal/predicate->shen
					  (null (nthcdr 3 V7089)))
					 (shen/and
					  (shen/string?
					   (shen/hd (nthcdr 1 V7089)))
					  (shen/string?
					   (shen/hd
					    (nthcdr 1
						    (shen/hd
						     (nthcdr 2 V7089))))))))))))))))
    (append
     (list 'cn
	   (shen/cn (shen/hd (nthcdr 1 V7089))
		    (shen/hd (nthcdr 1 (shen/hd (nthcdr 2 V7089))))))
     (nthcdr 2 (shen/hd (nthcdr 2 V7089)))))
   (shen/true V7089)))

(defun shen/shen.proc-nl (V7092)
  (ignore V7092)
  (shen/cond ((shen/= "" V7092) "")
	     ((shen/and (shen/shen.+string? V7092)
			(shen/and (shen/= "~" (shen/hdstr V7092))
				  (shen/and
				   (shen/shen.+string?
				    (shen/tlstr V7092))
				   (shen/= "%"
					   (shen/hdstr
					    (shen/tlstr V7092))))))
	      (shen/cn (shen/n->string 10)
		       (shen/shen.proc-nl
			(shen/tlstr (shen/tlstr V7092)))))
	     ((shen/shen.+string? V7092)
	      (shen/cn (shen/hdstr V7092)
		       (shen/shen.proc-nl (shen/tlstr V7092))))
	     (shen/true
	      (shen/simple-error
	       "implementation error in shen.proc-nl"))))

(defun shen/shen.mkstr-r (V7097 V7098)
  (ignore V7097 V7098)
  (cl-flet
      ((tail-trampoline (V7097 V7098) (ignore V7097 V7098)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V7098)) V7097)
	  ((shen/cons? V7098)
	   (vector
	    (list (list 'shen.insert (shen/hd V7098) V7097)
		  (nthcdr 1 V7098))))
	  (shen/true
	   (shen/simple-error "implementation error in shen.mkstr-r")))))
    (let ((result (funcall #'tail-trampoline V7097 V7098)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.insert (V7099 V7100)
  (ignore V7099 V7100) (shen/shen.insert-h V7099 V7100 ""))

(defun shen/shen.insert-h (V7109 V7110 V7111)
  (ignore V7109 V7110 V7111)
  (cl-flet
      ((tail-trampoline (V7109 V7110 V7111) (ignore V7109 V7110 V7111)
	 (shen/cond ((shen/= "" V7110) V7111)
		    ((shen/and (shen/shen.+string? V7110)
			       (shen/and
				(shen/= "~" (shen/hdstr V7110))
				(shen/and
				 (shen/shen.+string?
				  (shen/tlstr V7110))
				 (shen/= "A"
					 (shen/hdstr
					  (shen/tlstr V7110))))))
		     (shen/cn V7111
			      (shen/shen.app V7109
					     (shen/tlstr
					      (shen/tlstr V7110))
					     'shen.a)))
		    ((shen/and (shen/shen.+string? V7110)
			       (shen/and
				(shen/= "~" (shen/hdstr V7110))
				(shen/and
				 (shen/shen.+string?
				  (shen/tlstr V7110))
				 (shen/= "R"
					 (shen/hdstr
					  (shen/tlstr V7110))))))
		     (shen/cn V7111
			      (shen/shen.app V7109
					     (shen/tlstr
					      (shen/tlstr V7110))
					     'shen.r)))
		    ((shen/and (shen/shen.+string? V7110)
			       (shen/and
				(shen/= "~" (shen/hdstr V7110))
				(shen/and
				 (shen/shen.+string?
				  (shen/tlstr V7110))
				 (shen/= "S"
					 (shen/hdstr
					  (shen/tlstr V7110))))))
		     (shen/cn V7111
			      (shen/shen.app V7109
					     (shen/tlstr
					      (shen/tlstr V7110))
					     'shen.s)))
		    ((shen/shen.+string? V7110)
		     (vector
		      (list V7109 (shen/tlstr V7110)
			    (shen/cn V7111 (shen/hdstr V7110)))))
		    (shen/true
		     (shen/simple-error
		      "implementation error in shen.insert-h")))))
    (let ((result (funcall #'tail-trampoline V7109 V7110 V7111)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.app (V7112 V7113 V7114)
  (ignore V7112 V7113 V7114)
  (shen/cn (shen/shen.arg->str V7112 V7114) V7113))

(defun shen/shen.arg->str (V7118 V7119)
  (ignore V7118 V7119)
  (shen/cond ((shen/= V7118 (shen/fail)) "...")
	     ((shen/shen.list? V7118)
	      (shen/shen.list->str V7118 V7119))
	     ((shen/string? V7118) (shen/shen.str->str V7118 V7119))
	     ((shen/absvector? V7118)
	      (shen/shen.vector->str V7118 V7119))
	     (shen/true (shen/shen.atom->str V7118))))

(defun shen/shen.list->str (V7120 V7121)
  (ignore V7120 V7121)
  (shen/cond
   ((shen/= 'shen.r V7121)
    (concat
     (concat "("
	     (shen/shen.iter-list V7120 'shen.r (shen/shen.maxseq)))
     ")"))
   (shen/true
    (concat
     (concat "[" (shen/shen.iter-list V7120 V7121 (shen/shen.maxseq)))
     "]"))))

(defun shen/shen.maxseq nil
  (shen/value '*maximum-print-sequence-size*))

(defun shen/shen.iter-list (V7132 V7133 V7134)
  (ignore V7132 V7133 V7134)
  (shen/cond ((shen/internal/predicate->shen (null V7132)) "")
	     ((shen/= 0 V7134) "... etc")
	     ((shen/and (shen/cons? V7132)
			(shen/internal/predicate->shen
			 (null (nthcdr 1 V7132))))
	      (shen/shen.arg->str (shen/hd V7132) V7133))
	     ((shen/cons? V7132)
	      (concat
	       (concat (shen/shen.arg->str (shen/hd V7132) V7133) " ")
	       (shen/shen.iter-list (nthcdr 1 V7132) V7133
				    (shen/- V7134 1))))
	     (shen/true
	      (concat (concat "|" " ")
		      (shen/shen.arg->str V7132 V7133)))))

(defun shen/shen.str->str (V7137 V7138)
  (ignore V7137 V7138)
  (shen/cond ((shen/= 'shen.a V7138) V7137)
	     (shen/true
	      (concat (concat (shen/n->string 34) V7137)
		      (shen/n->string 34)))))

(defun shen/shen.vector->str (V7139 V7140)
  (ignore V7139 V7140)
  (shen/if (shen/shen.print-vector? V7139)
	   (shen/internal/apply-function-expression
	    (shen/fn (shen/<-address V7139 0)) (list V7139))
	   (shen/if (shen/vector? V7139)
		    (concat
		     (concat "<"
			     (shen/shen.iter-vector V7139 1 V7140
						    (shen/shen.maxseq)))
		     ">")
		    (concat
		     (concat "<" "<"
			     (shen/shen.iter-vector V7139 0 V7140
						    (shen/shen.maxseq)))
		     ">>"))))

(defun shen/shen.empty-absvector? (V7141)
  (ignore V7141) (shen/= V7141 (shen/value 'shen.*empty-absvector*)))

(defun shen/shen.print-vector? (V7142)
  (ignore V7142)
  (shen/and (shen/not (shen/shen.empty-absvector? V7142))
	    (shen/let W7143 (shen/<-address V7142 0)
		      (shen/or (shen/= W7143 'shen.tuple)
			       (shen/or (shen/= W7143 'shen.pvar)
					(shen/or
					 (shen/= W7143
						 'shen.dictionary)
					 (shen/and
					  (shen/not
					   (shen/number? W7143))
					  (shen/shen.fbound? W7143))))))))

(defun shen/shen.fbound? (V7144)
  (ignore V7144) (shen/not (shen/= (shen/arity V7144) -1)))

(defun shen/shen.tuple (V7145)
  (ignore V7145)
  (shen/cn "(@p "
	   (shen/shen.app (shen/<-address V7145 1)
			  (shen/cn " "
				   (shen/shen.app
				    (shen/<-address V7145 2) ")"
				    'shen.s))
			  'shen.s)))

(defun shen/shen.dictionary (V7146) (ignore V7146) "(dict ...)")

(defun shen/shen.iter-vector (V7153 V7154 V7155 V7156)
  (ignore V7153 V7154 V7155 V7156)
  (shen/cond ((shen/= 0 V7156) "... etc")
	     (shen/true
	      (shen/let W7157
			(shen/trap-error (shen/<-address V7153 V7154)
					 (shen/lambda Z7158
						      'shen.out-of-bounds))
			(shen/let W7159
				  (shen/trap-error
				   (shen/<-address V7153 (1+ V7154))
				   (shen/lambda Z7160
						'shen.out-of-bounds))
				  (shen/if
				   (shen/= W7157 'shen.out-of-bounds)
				   ""
				   (shen/if
				    (shen/= W7159 'shen.out-of-bounds)
				    (shen/shen.arg->str W7157 V7155)
				    (concat
				     (concat
				      (shen/shen.arg->str W7157 V7155)
				      " ")
				     (shen/shen.iter-vector V7153
							    (1+ V7154)
							    V7155
							    (shen/-
							     V7156 1))))))))))

(defun shen/shen.atom->str (V7161)
  (ignore V7161)
  (shen/trap-error (shen/str V7161)
		   (shen/lambda Z7162 (shen/shen.funexstring))))

(defun shen/shen.funexstring nil
  (concat
   (concat "" "f" "u" "n" "e"
	   (shen/shen.arg->str (shen/gensym (shen/intern "x")) 'shen.a))
   ""))

(defun shen/shen.list? (V7163)
  (ignore V7163) (shen/or (shen/empty? V7163) (shen/cons? V7163)))

(defun shen/macroexpand (V7202)
  (ignore V7202)
  (shen/let W7203
	    (shen/map (shen/lambda Z7204 (nthcdr 1 Z7204))
		      (shen/value '*macros*))
	    (shen/shen.macroexpand-h V7202 W7203 W7203
				     (shen/value
				      'shen.*source-form-handlers*))))

(defun shen/shen.macroexpand-h (V7217 V7218 V7219 V7220)
  (ignore V7217 V7218 V7219 V7220)
  (cl-flet
      ((tail-trampoline (V7217 V7218 V7219 V7220)
	 (ignore V7217 V7218 V7219 V7220)
	 (shen/if (shen/internal/predicate->shen (null V7218)) V7217
		  (shen/if (shen/cons? V7218)
			   (shen/let W7221
				     (shen/shen.source-macro-walk
				      (shen/hd V7218) V7217 V7220)
				     (shen/if (shen/= V7217 W7221)
					      (vector
					       (list V7217
						     (nthcdr 1 V7218)
						     V7219 V7220))
					      (vector
					       (list W7221 V7219 V7219
						     V7220))))
			   (shen/simple-error
			    "implementation error in shen.macroexpand-h")))))
    (let
	((result (funcall #'tail-trampoline V7217 V7218 V7219 V7220)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.source-macro-walk (V7225 V7226 V7227)
  (ignore V7225 V7226 V7227)
  (shen/if (shen/internal/predicate->shen (null V7227))
	   (shen/shen.walk V7225 V7226)
	   (shen/if
	    (shen/cons? (shen/shen.source-form-handler V7226 V7227))
	    V7226
	    (shen/if (shen/cons? V7226)
		     (shen/internal/apply-higher-order-function V7225
								(list
								 (shen/map
								  (shen/lambda
								   Z7228
								   (shen/shen.source-macro-walk
								    V7225
								    Z7228
								    V7227))
								  V7226)))
		     (shen/internal/apply-higher-order-function V7225
								(list
								 V7226))))))

(defun shen/shen.walk (V7229 V7230)
  (ignore V7229 V7230)
  (shen/if (shen/cons? V7230)
	   (shen/internal/apply-higher-order-function V7229
						      (list
						       (shen/map
							(shen/lambda
							 Z7231
							 (shen/shen.walk
							  V7229 Z7231))
							V7230)))
	   (shen/internal/apply-higher-order-function V7229
						      (list V7230))))

(defun shen/shen.macros (V7232)
  (ignore V7232)
  (shen/let GoTo7233 (shen/freeze V7232)
	    (shen/if (shen/cons? V7232)
		     (shen/let Select7247 (shen/hd V7232)
			       (shen/let Select7248 (nthcdr 1 V7232)
					 (shen/if
					  (shen/and
					   (shen/= 'defmacro
						   Select7247)
					   (shen/cons? Select7248))
					  (shen/shen.process-def
					   (shen/hd Select7248)
					   (nthcdr 1 Select7248))
					  (shen/if
					   (shen/= 'defcc Select7247)
					   (shen/shen.yacc->shen
					    Select7248)
					   (shen/if
					    (shen/and
					     (shen/= 'u! Select7247)
					     (shen/and
					      (shen/cons? Select7248)
					      (shen/internal/predicate->shen
					       (null
						(nthcdr 1 Select7248)))))
					    (list 'protect
						  (shen/shen.make-uppercase
						   (shen/hd Select7248)))
					    (shen/if
					     (shen/and
					      (shen/= 'error
						      Select7247)
					      (shen/cons? Select7248))
					     (list 'simple-error
						   (shen/shen.mkstr
						    (shen/hd
						     Select7248)
						    (nthcdr 1
							    Select7248)))
					     (shen/if
					      (shen/and
					       (shen/= 'output
						       Select7247)
					       (shen/cons? Select7248))
					      (list 'pr
						    (shen/shen.mkstr
						     (shen/hd
						      Select7248)
						     (nthcdr 1
							     Select7248))
						    (list 'stoutput))
					      (shen/if
					       (shen/and
						(shen/= 'pr Select7247)
						(shen/and
						 (shen/cons?
						  Select7248)
						 (shen/internal/predicate->shen
						  (null
						   (nthcdr 1
							   Select7248)))))
					       (list 'pr
						     (shen/hd
						      Select7248)
						     (list 'stoutput))
					       (shen/if
						(shen/and
						 (shen/= 'make-string
							 Select7247)
						 (shen/cons?
						  Select7248))
						(shen/shen.mkstr
						 (shen/hd Select7248)
						 (nthcdr 1 Select7248))
						(shen/if
						 (shen/and
						  (shen/= 'lineread
							  Select7247)
						  (shen/internal/predicate->shen
						   (null Select7248)))
						 (list 'lineread
						       (list 'stinput))
						 (shen/if
						  (shen/and
						   (shen/= 'input
							   Select7247)
						   (shen/internal/predicate->shen
						    (null Select7248)))
						  (list 'input
							(list 'stinput))
						  (shen/if
						   (shen/and
						    (shen/= 'read
							    Select7247)
						    (shen/internal/predicate->shen
						     (null Select7248)))
						   (list 'read
							 (list
							  'stinput))
						   (shen/if
						    (shen/and
						     (shen/= 'input+
							     Select7247)
						     (shen/cons?
						      Select7248))
						    (shen/shen.process-input+
						     V7232)
						    (shen/if
						     (shen/and
						      (shen/=
						       'read-byte
						       Select7247)
						      (shen/internal/predicate->shen
						       (null
							Select7248)))
						     (shen/shen.process-read-byte)
						     (shen/if
						      (shen/= 'prolog?
							      Select7247)
						      (shen/shen.call-prolog
						       Select7248)
						      (shen/if
						       (shen/and
							(shen/=
							 'defprolog
							 Select7247)
							(shen/cons?
							 Select7248))
						       (shen/shen.compile-prolog
							(shen/hd
							 Select7248)
							(nthcdr 1
								Select7248))
						       (shen/if
							(shen/and
							 (shen/=
							  'datatype
							  Select7247)
							 (shen/cons?
							  Select7248))
							(shen/shen.process-datatype
							 (shen/hd
							  Select7248)
							 (nthcdr 1
								 Select7248))
							(shen/if
							 (shen/= '@s
								 Select7247)
							 (shen/shen.process-@s
							  V7232)
							 (shen/if
							  (shen/=
							   'synonyms
							   Select7247)
							  (shen/shen.process-synonyms
							   Select7248)
							  (shen/if
							   (shen/and
							    (shen/=
							     'nl
							     Select7247)
							    (shen/internal/predicate->shen
							     (null
							      Select7248)))
							   (list 'nl 1)
							   (shen/if
							    (shen/=
							     'let
							     Select7247)
							    (shen/shen.process-let
							     V7232)
							    (shen/if
							     (shen/=
							      '/. Select7247)
							     (shen/shen.process-lambda
							      V7232)
							     (shen/if
							      (shen/=
							       'cases
							       Select7247)
							      (shen/shen.process-cases
							       V7232)
							      (shen/if
							       (shen/and
								(shen/=
								 'time
								 Select7247)
								(shen/and
								 (shen/cons?
								  Select7248)
								 (shen/internal/predicate->shen
								  (null
								   (nthcdr
								    1
								    Select7248)))))
							       (shen/shen.process-time
								(shen/hd
								 Select7248))
							       (shen/if
								(shen/and
								 (shen/=
								  'put
								  Select7247)
								 (shen/and
								  (shen/cons?
								   Select7248)
								  (shen/let
								   Select7234
								   (nthcdr
								    1
								    Select7248)
								   (shen/and
								    (shen/cons?
								     Select7234)
								    (shen/let
								     Select7236
								     (nthcdr
								      1
								      Select7234)
								     (shen/and
								      (shen/cons?
								       Select7236)
								      (shen/internal/predicate->shen
								       (null
									(nthcdr
									 1
									 Select7236)))))))))
								(shen/let
								 Select7235
								 (nthcdr
								  1
								  Select7248)
								 (list
								  'put
								  (shen/hd
								   Select7248)
								  (shen/hd
								   Select7235)
								  (shen/hd
								   (nthcdr
								    1
								    Select7235))
								  (list
								   'value
								   '*property-vector*)))
								(shen/if
								 (shen/and
								  (shen/=
								   'get
								   Select7247)
								  (shen/and
								   (shen/cons?
								    Select7248)
								   (shen/let
								    Select7237
								    (nthcdr
								     1
								     Select7248)
								    (shen/and
								     (shen/cons?
								      Select7237)
								     (shen/internal/predicate->shen
								      (null
								       (nthcdr
									1
									Select7237)))))))
								 (list
								  'get
								  (shen/hd
								   Select7248)
								  (shen/hd
								   (nthcdr
								    1
								    Select7248))
								  (list
								   'value
								   '*property-vector*))
								 (shen/if
								  (shen/and
								   (shen/=
								    'unput
								    Select7247)
								   (shen/and
								    (shen/cons?
								     Select7248)
								    (shen/let
								     Select7238
								     (nthcdr
								      1
								      Select7248)
								     (shen/and
								      (shen/cons?
								       Select7238)
								      (shen/internal/predicate->shen
								       (null
									(nthcdr
									 1
									 Select7238)))))))
								  (list
								   'unput
								   (shen/hd
								    Select7248)
								   (shen/hd
								    (nthcdr
								     1
								     Select7248))
								   (list
								    'value
								    '*property-vector*))
								  (shen/if
								   (shen/and
								    (shen/=
								     'shen.@c
								     Select7247)
								    (shen/and
								     (shen/cons?
								      Select7248)
								     (shen/internal/predicate->shen
								      (null
								       (nthcdr
									1
									Select7248)))))
								   (shen/shen.rcons_form
								    (shen/hd
								     Select7248))
								   (shen/let
								    GoTo7240
								    (shen/freeze
								     (shen/if
								      (shen/and
								       (shen/cons?
									Select7248)
								       (shen/let
									Select7239
									(nthcdr
									 1
									 Select7248)
									(shen/and
									 (shen/cons?
									  Select7239)
									 (shen/and
									  (shen/cons?
									   (nthcdr
									    1
									    Select7239))
									  (shen/element?
									   Select7247
									   (list
									    '@p
									    '@v
									    'append
									    'and
									    'or
									    '+
									    '*
									    'do))))))
								      (list
								       Select7247
								       (shen/hd
									Select7248)
								       (shen/shen.process-assoc
									(append
									 (list
									  Select7247)
									 (nthcdr
									  1
									  Select7248))))
								      (shen/thaw
								       GoTo7233)))
								    (shen/if
								     (shen/=
								      'shen.@ch
								      Select7247)
								     (shen/if
								      (shen/cons?
								       Select7248)
								      (shen/let
								       Select7245
								       (shen/hd
									Select7248)
								       (shen/let
									Select7246
									(nthcdr
									 1
									 Select7248)
									(shen/if
									 (shen/and
									  (shen/cons?
									   Select7245)
									  (shen/let
									   Select7242
									   (nthcdr
									    1
									    Select7245)
									   (shen/and
									    (shen/cons?
									     Select7242)
									    (shen/let
									     Select7244
									     (nthcdr
									      1
									      Select7242)
									     (shen/and
									      (shen/cons?
									       Select7244)
									      (shen/and
									       (shen/internal/predicate->shen
										(null
										 (nthcdr
										  1
										  Select7244)))
									       (shen/and
										(shen/internal/predicate->shen
										 (null
										  Select7246))
										(shen/=
										 (shen/hd
										  Select7242)
										 (shen/intern
										  ":")))))))))
									 (shen/let
									  Select7243
									  (nthcdr
									   1
									   Select7245)
									  (shen/shen.cons-form-respect-modes
									   (list
									    '-
									    (list
									     (shen/hd
									      Select7245)
									     (shen/hd
									      Select7243)
									     (append
									      (list
									       '+)
									      (nthcdr
									       1
									       Select7243))))))
									 (shen/if
									  (shen/internal/predicate->shen
									   (null
									    Select7246))
									  (shen/shen.cons-form-respect-modes
									   Select7245)
									  (shen/thaw
									   GoTo7240)))))
								      (shen/thaw
								       GoTo7240))
								     (shen/thaw
								      GoTo7240)))))))))))))))))))))))))))))))
		     (shen/thaw GoTo7233))))

(defun shen/shen.process-input+ (V7249)
  (ignore V7249)
  (shen/let GoTo7250
	    (shen/freeze (shen/shen.f-error 'shen.process-input+))
	    (shen/if (shen/cons? V7249)
		     (shen/let Select7255 (nthcdr 1 V7249)
			       (shen/if
				(shen/= 'input+ (shen/hd V7249))
				(shen/if (shen/cons? Select7255)
					 (shen/let Select7253
						   (shen/hd Select7255)
						   (shen/let
						    Select7254
						    (nthcdr 1
							    Select7255)
						    (shen/if
						     (shen/internal/predicate->shen
						      (null Select7254))
						     (list
						      'shen.input-h+
						      (shen/shen.rcons_form
						       Select7253)
						      (list 'stinput))
						     (shen/if
						      (shen/and
						       (shen/cons?
							Select7254)
						       (shen/internal/predicate->shen
							(null
							 (nthcdr 1
								 Select7254))))
						      (append
						       (list
							'shen.input-h+
							(shen/shen.rcons_form
							 Select7253))
						       Select7254)
						      (shen/thaw
						       GoTo7250)))))
					 (shen/thaw GoTo7250))
				(shen/thaw GoTo7250)))
		     (shen/thaw GoTo7250))))

(defun shen/shen.cons-form-respect-modes (V7256)
  (ignore V7256)
  (shen/let GoTo7257 (shen/freeze V7256)
	    (shen/if (shen/cons? V7256)
		     (shen/let Select7258 (shen/hd V7256)
			       (shen/let Select7259 (nthcdr 1 V7256)
					 (shen/if
					  (shen/and
					   (shen/= '+ Select7258)
					   (shen/and
					    (shen/cons? Select7259)
					    (shen/internal/predicate->shen
					     (null
					      (nthcdr 1 Select7259)))))
					  (list '+
						(shen/shen.cons-form-respect-modes
						 (shen/hd Select7259)))
					  (shen/if
					   (shen/and
					    (shen/= '- Select7258)
					    (shen/and
					     (shen/cons? Select7259)
					     (shen/internal/predicate->shen
					      (null
					       (nthcdr 1 Select7259)))))
					   (list '-
						 (shen/shen.cons-form-respect-modes
						  (shen/hd Select7259)))
					   (shen/if
					    (shen/and
					     (shen/= 'bar! Select7258)
					     (shen/and
					      (shen/cons? Select7259)
					      (shen/internal/predicate->shen
					       (null
						(nthcdr 1 Select7259)))))
					    (shen/hd Select7259)
					    (list 'cons
						  (shen/shen.cons-form-respect-modes
						   Select7258)
						  (shen/shen.cons-form-respect-modes
						   Select7259)))))))
		     (shen/thaw GoTo7257))))

(defun shen/shen.process-def (V7260 V7261)
  (ignore V7260 V7261)
  (shen/let W7262 (list 'X '-> 'X)
	    (shen/let W7263
		      (shen/eval
		       (append (list 'define V7260)
			       (shen/append V7261 W7262)))
		      (shen/let W7264
				(shen/shen.record-macro V7260
							(shen/fn V7260))
				V7260))))

(defun shen/shen.process-let (V7265)
  (ignore V7265)
  (shen/if
   (shen/and (shen/cons? V7265)
	     (shen/let Select7266 (nthcdr 1 V7265)
		       (shen/and (shen/= 'let (shen/hd V7265))
				 (shen/and (shen/cons? Select7266)
					   (shen/let Select7268
						     (nthcdr 1
							     Select7266)
						     (shen/and
						      (shen/cons?
						       Select7268)
						      (shen/let
						       Select7269
						       (nthcdr 1
							       Select7268)
						       (shen/and
							(shen/cons?
							 Select7269)
							(shen/cons?
							 (nthcdr 1
								 Select7269))))))))))
   (shen/let Select7267 (nthcdr 1 V7265)
	     (list 'let (shen/hd Select7267)
		   (shen/hd (nthcdr 1 Select7267))
		   (shen/shen.process-let
		    (append (list 'let) (nthcdr 2 Select7267)))))
   V7265))

(defun shen/shen.process-@s (V7270)
  (ignore V7270)
  (cl-flet
      ((tail-trampoline (V7270) (ignore V7270)
	 (shen/let GoTo7272 (shen/freeze V7270)
		   (shen/if (shen/cons? V7270)
			    (shen/let Select7279 (nthcdr 1 V7270)
				      (shen/if
				       (shen/= '@s (shen/hd V7270))
				       (shen/if
					(shen/cons? Select7279)
					(shen/let Select7277
						  (shen/hd Select7279)
						  (shen/let Select7278
							    (nthcdr 1
								    Select7279)
							    (shen/if
							     (shen/cons?
							      Select7278)
							     (shen/let
							      Select7276
							      (nthcdr
							       1
							       Select7278)
							      (shen/if
							       (shen/cons?
								Select7276)
							       (list
								'@s
								Select7277
								(shen/shen.process-@s
								 (append
								  (list
								   '@s)
								  Select7278)))
							       (shen/if
								(shen/and
								 (shen/internal/predicate->shen
								  (null
								   Select7276))
								 (shen/string?
								  Select7277))
								(shen/let
								 W7271
								 (shen/explode
								  Select7277)
								 (shen/if
								  (shen/>
								   (shen/length
								    W7271)
								   1)
								  (vector
								   (list
								    (append
								     (list
								      '@s)
								     (shen/append
								      W7271
								      Select7278))))
								  V7270))
								(shen/thaw
								 GoTo7272))))
							     (shen/thaw
							      GoTo7272))))
					(shen/thaw GoTo7272))
				       (shen/thaw GoTo7272)))
			    (shen/thaw GoTo7272)))))
    (let ((result (funcall #'tail-trampoline V7270)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.process-datatype (V7280 V7281)
  (ignore V7280 V7281)
  (shen/let W7282 (shen/shen.intern-type V7280)
	    (shen/let W7283
		      (shen/compile
		       (shen/lambda Z7284 (shen/shen.<datatype> Z7284))
		       (append (list W7282) V7281))
		      W7282)))

(defun shen/shen.intern-type (V7285)
  (ignore V7285) (shen/intern (shen/cn (shen/str V7285) "#type")))

(defun shen/shen.process-synonyms (V7286)
  (ignore V7286)
  (shen/shen.synonyms-h
   (shen/set 'shen.*synonyms*
	     (shen/append V7286 (shen/value 'shen.*synonyms*)))))

(defun shen/shen.lambda-of-defun (V7289)
  (ignore V7289)
  (shen/if
   (shen/and (shen/cons? V7289)
	     (shen/let Select7290 (nthcdr 1 V7289)
		       (shen/and (shen/= 'defun (shen/hd V7289))
				 (shen/and (shen/cons? Select7290)
					   (shen/let Select7292
						     (nthcdr 1
							     Select7290)
						     (shen/and
						      (shen/cons?
						       Select7292)
						      (shen/let
						       Select7293
						       (shen/hd
							Select7292)
						       (shen/let
							Select7294
							(nthcdr 1
								Select7292)
							(shen/and
							 (shen/cons?
							  Select7293)
							 (shen/and
							  (shen/internal/predicate->shen
							   (null
							    (nthcdr 1
								    Select7293)))
							  (shen/and
							   (shen/cons?
							    Select7294)
							   (shen/internal/predicate->shen
							    (null
							     (nthcdr 1
								     Select7294))))))))))))))
   (shen/let Select7291 (nthcdr 1 V7289)
	     (shen/eval
	      (append
	       (list '/. (shen/hd (shen/hd (nthcdr 1 Select7291))))
	       (nthcdr 2 Select7291))))
   (shen/shen.f-error 'shen.lambda-of-defun)))

(defun shen/shen.synonyms-h (V7295)
  (ignore V7295)
  (shen/let W7296
	    (shen/map (shen/lambda Z7297 (shen/shen.curry-type Z7297))
		      V7295)
	    (shen/let W7298
		      (shen/shen.lambda-of-defun
		       (shen/shen.shendef->kldef 'shen.demod
						 (shen/shen.compile-synonyms
						  W7296)))
		      (shen/let W7299
				(shen/set
				 'shen.*demodulation-function* W7298)
				'synonyms))))

(defun shen/shen.compile-synonyms (V7302)
  (ignore V7302) (shen/if (shen/internal/predicate->shen (null V7302))
			  (shen/let W7303 (shen/gensym 'X)
				    (list W7303 '-> W7303))
			  (shen/if
			   (shen/and (shen/cons? V7302)
				     (shen/cons? (nthcdr 1 V7302)))
			   (shen/let Select7304 (nthcdr 1 V7302)
				     (append
				      (list
				       (shen/shen.rcons_form
					(shen/hd V7302))
				       '->
				       (shen/shen.rcons_form
					(shen/hd Select7304)))
				      (shen/shen.compile-synonyms
				       (nthcdr 1 Select7304))))
			   (shen/simple-error "synonyms requires an even number of arguments
"))))

(defun shen/shen.process-lambda (V7305)
  (ignore V7305) (shen/let GoTo7306 (shen/freeze V7305) (shen/if
							 (shen/cons?
							  V7305)
							 (shen/let
							  Select7313
							  (nthcdr 1
								  V7305)
							  (shen/if
							   (shen/= '/. (shen/hd
								      V7305))
							   (shen/if
							    (shen/cons?
							     Select7313)
							    (shen/let
							     Select7311
							     (shen/hd
							      Select7313)
							     (shen/let
							      Select7312
							      (nthcdr
							       1
							       Select7313)
							      (shen/if
							       (shen/cons?
								Select7312)
							       (shen/let
								Select7310
								(nthcdr
								 1
								 Select7312)
								(shen/if
								 (shen/cons?
								  Select7310)
								 (list
								  'lambda
								  Select7311
								  (shen/shen.process-lambda
								   (append
								    (list
								     '/.)
								    Select7312)))
								 (shen/if
								  (shen/internal/predicate->shen
								   (null
								    Select7310))
								  (shen/if
								   (shen/variable?
								    Select7311)
								   (append
								    (list
								     'lambda)
								    Select7313)
								   (shen/simple-error
								    (shen/shen.app
								     Select7311
								     " is not a variable
"
								     'shen.s)))
								  (shen/thaw
								   GoTo7306))))
							       (shen/thaw
								GoTo7306))))
							    (shen/thaw
							     GoTo7306))
							   (shen/thaw
							    GoTo7306)))
							 (shen/thaw
							  GoTo7306))))

(defun shen/shen.process-cases (V7316)
  (ignore V7316) (shen/let GoTo7317 (shen/freeze V7316) (shen/if
							 (shen/cons?
							  V7316)
							 (shen/let
							  Select7325
							  (nthcdr 1
								  V7316)
							  (shen/if
							   (shen/=
							    'cases
							    (shen/hd
							     V7316))
							   (shen/if
							    (shen/cons?
							     Select7325)
							    (shen/let
							     Select7323
							     (shen/hd
							      Select7325)
							     (shen/let
							      Select7324
							      (nthcdr
							       1
							       Select7325)
							      (shen/if
							       (shen/and
								(shen/=
								 'true
								 Select7323)
								(shen/cons?
								 Select7324))
							       (shen/hd
								Select7324)
							       (shen/let
								GoTo7320
								(shen/freeze
								 (shen/if
								  (shen/internal/predicate->shen
								   (null
								    Select7324))
								  (shen/simple-error
								   "error: odd number of case elements
")
								  (shen/thaw
								   GoTo7317)))
								(shen/if
								 (shen/cons?
								  Select7324)
								 (shen/let
								  Select7321
								  (shen/hd
								   Select7324)
								  (shen/let
								   Select7322
								   (nthcdr
								    1
								    Select7324)
								   (shen/if
								    (shen/internal/predicate->shen
								     (null
								      Select7322))
								    (list
								     'if
								     Select7323
								     Select7321
								     (list
								      'simple-error
								      "error: cases exhausted"))
								    (list
								     'if
								     Select7323
								     Select7321
								     (shen/shen.process-cases
								      (append
								       (list
									'cases)
								       Select7322))))))
								 (shen/thaw
								  GoTo7320))))))
							    (shen/thaw
							     GoTo7317))
							   (shen/thaw
							    GoTo7317)))
							 (shen/thaw
							  GoTo7317))))

(defun shen/shen.process-time (V7326)
  (ignore V7326) (list 'let 'Start (list 'get-time 'run) 'Result V7326
		       'Finish (list 'get-time 'run) 'Time
		       (list '- 'Finish 'Start) 'Message (list 'pr
							       (list
								'cn "
run time: "
								(list
								 'cn
								 (list
								  'str
								  'Time)
								 " secs
"))
							       (list
								'stoutput))
		       'Result))

(defun shen/shen.process-assoc (V7327)
  (ignore V7327)
  (shen/if
   (shen/and (shen/cons? V7327)
	     (shen/let Select7328 (nthcdr 1 V7327)
		       (shen/and (shen/cons? Select7328)
				 (shen/let Select7331
					   (nthcdr 1 Select7328)
					   (shen/and
					    (shen/cons? Select7331)
					    (shen/cons?
					     (nthcdr 1 Select7331)))))))
   (shen/let Select7329 (shen/hd V7327)
	     (shen/let Select7330 (nthcdr 1 V7327)
		       (list Select7329 (shen/hd Select7330)
			     (shen/shen.process-assoc
			      (append (list Select7329)
				      (nthcdr 1 Select7330))))))
   V7327))

(defun shen/shen.make-uppercase (V7332)
  (ignore V7332) (shen/intern (shen/shen.mu-h (shen/str V7332))))

(defun shen/shen.mu-h (V7333)
  (ignore V7333)
  (shen/if (shen/= "" V7333) ""
	   (shen/if (shen/shen.+string? V7333)
		    (shen/let W7334
			      (shen/string->n (shen/hdstr V7333))
			      (shen/let W7335 (shen/- W7334 32)
					(shen/let W7336
						  (shen/if
						   (shen/and
						    (shen/>= W7334 97)
						    (shen/<= W7334 122))
						   (shen/n->string
						    W7335)
						   (shen/hdstr V7333))
						  (concat
						   (concat W7336)
						   (shen/shen.mu-h
						    (shen/tlstr V7333))))))
		    (shen/shen.f-error 'shen.mu-h))))

(defun shen/shen.record-macro (V7337 V7338)
  (ignore V7337 V7338)
  (shen/set '*macros*
	    (shen/shen.update-assoc V7337 V7338 (shen/value '*macros*))))

(defun shen/shen.update-assoc (V7348 V7349 V7350)
  (ignore V7348 V7349 V7350)
  (shen/if (shen/internal/predicate->shen (null V7350))
	   (list (append (list V7348) V7349))
	   (shen/let GoTo7351
		     (shen/freeze
		      (shen/simple-error
		       "implementation error in shen.update-assoc"))
		     (shen/if (shen/cons? V7350)
			      (shen/let Select7352 (shen/hd V7350)
					(shen/let Select7353
						  (nthcdr 1 V7350)
						  (shen/if
						   (shen/and
						    (shen/cons?
						     Select7352)
						    (shen/= V7348
							    (shen/hd
							     Select7352)))
						   (append
						    (list
						     (append
						      (list
						       (shen/hd
							Select7352))
						      V7349))
						    Select7353)
						   (append
						    (list Select7352)
						    (shen/shen.update-assoc
						     V7348 V7349
						     Select7353)))))
			      (shen/thaw GoTo7351)))))

(defun shen/shen.process-read-byte nil
  (shen/if (shen/char-stream? (shen/stinput))
	   (list 'string->n (list 'read-unit-string (list 'stinput)))
	   (list 'read-byte (list 'stinput))))

(defun shen/shen.call-prolog (V7354)
  (ignore V7354)
  (shen/let W7355 (list 'shen.prolog-vector)
	    (shen/let W7356 (list '@v 'true 0 (list 'vector 0))
		      (shen/let W7357 0
				(shen/let W7358 (list 'freeze 'true)
					  (shen/let W7359
						    (shen/compile
						     (shen/lambda
						      Z7360
						      (shen/shen.<body>
						       Z7360))
						     V7354)
						    (shen/let W7361
							      (shen/shen.received
							       V7354)
							      (shen/let
							       W7362
							       (shen/gensym
								'V)
							       (shen/let
								W7363
								(shen/gensym
								 'L)
								(shen/let
								 W7364
								 (shen/gensym
								  'K)
								 (shen/let
								  W7365
								  (shen/gensym
								   'C)
								  (shen/let
								   W7366
								   (list
								    'lambda
								    W7362
								    (list
								     'lambda
								     W7363
								     (list
								      'lambda
								      W7364
								      (list
								       'lambda
								       W7365
								       (shen/shen.continue
									W7361
									W7359
									W7362
									W7363
									W7364
									W7365)))))
								   (list
								    W7366
								    W7355
								    W7356
								    W7357
								    W7358)))))))))))))

(defun shen/shen.received (V7369)
  (ignore V7369)
  (shen/let GoTo7370 (shen/freeze nil)
	    (shen/if (shen/cons? V7369)
		     (shen/let Select7371 (shen/hd V7369)
			       (shen/let Select7372 (nthcdr 1 V7369)
					 (shen/if
					  (shen/and
					   (shen/= 'receive Select7371)
					   (shen/and
					    (shen/cons? Select7372)
					    (shen/internal/predicate->shen
					     (null
					      (nthcdr 1 Select7372)))))
					  Select7372
					  (shen/union
					   (shen/shen.received
					    Select7371)
					   (shen/shen.received
					    Select7372)))))
		     (shen/thaw GoTo7370))))

(defun shen/shen.prolog-vector nil
  (shen/let W7373 (shen/absvector (shen/value 'shen.*prolog-memory*))
	    (shen/let W7374
		      (shen/address-> W7373 0
				      'shen.print-prolog-vector)
		      (shen/let W7375 (shen/address-> W7373 1 2) W7375))))

(defun shen/receive (V7376) (ignore V7376) V7376)

(defun shen/shen.rcons_form (V7377)
  (ignore V7377)
  (shen/let GoTo7378 (shen/freeze V7377)
	    (shen/if (shen/cons? V7377)
		     (shen/let Select7379 (shen/hd V7377)
			       (shen/let Select7380 (nthcdr 1 V7377)
					 (shen/if
					  (shen/and
					   (shen/= 'bar! Select7379)
					   (shen/and
					    (shen/cons? Select7380)
					    (shen/internal/predicate->shen
					     (null
					      (nthcdr 1 Select7380)))))
					  (shen/hd Select7380)
					  (list 'cons
						(shen/shen.rcons_form
						 Select7379)
						(shen/shen.rcons_form
						 Select7380)))))
		     (shen/thaw GoTo7378))))

(defun shen/shen.tuple-up (V7381)
  (ignore V7381)
  (shen/if (shen/cons? V7381)
	   (list '@p (shen/hd V7381)
		 (shen/shen.tuple-up (nthcdr 1 V7381)))
	   V7381))

(defun shen/undefmacro (V7382)
  (ignore V7382)
  (shen/do
   (shen/set '*macros*
	     (shen/remove (shen/assoc V7382 (shen/value '*macros*))
			  (shen/value '*macros*)))
   V7382))

(defun shen/datatypes nil
  (shen/map (shen/lambda Z920 (shen/shen.typename Z920))
	    (shen/value 'shen.*alldatatypes*)))

(defun shen/included nil
  (shen/map (shen/lambda Z921 (shen/shen.typename Z921))
	    (shen/value 'shen.*datatypes*)))

(defun shen/shen.typename (V924)
  (ignore V924)
  (shen/cond
   ((shen/cons? V924)
    (shen/intern (shen/shen.typename-h (shen/str (shen/hd V924)))))
   (shen/true (shen/shen.f-error 'shen.typename))))

(defun shen/shen.typename-h (V925)
  (ignore V925)
  (shen/cond ((shen/= "#type" V925) "")
	     ((shen/shen.+string? V925)
	      (shen/cn (shen/hdstr V925)
		       (shen/shen.typename-h (shen/tlstr V925))))
	     (shen/true (shen/shen.f-error 'shen.typename-h))))

(defun shen/prolog-memory (V926)
  (ignore V926) (shen/if (shen/< V926 0)
			 (shen/value 'shen.*prolog-memory*) (shen/if
							     (shen/integer?
							      V926)
							     (shen/set
							      'shen.*prolog-memory*
							      V926)
							     (shen/simple-error
							      "prolog memory expects an integer value
"))))

(defun shen/arity (V927)
  (ignore V927)
  (shen/trap-error
   (shen/get V927 'arity (shen/value '*property-vector*))
   (shen/lambda Z928 -1)))

(defun shen/shen.initialise-arity-table (V931)
  (ignore V931)
  (cl-flet
      ((tail-trampoline (V931) (ignore V931)
	 (shen/cond ((shen/internal/predicate->shen (null V931)) nil)
		    ((shen/and (shen/cons? V931)
			       (shen/cons? (nthcdr 1 V931)))
		     (shen/let W932
			       (shen/put (shen/hd V931) 'arity
					 (shen/hd (nthcdr 1 V931))
					 (shen/value
					  '*property-vector*))
			       (vector (list (nthcdr 2 V931)))))
		    (shen/true
		     (shen/simple-error
		      "implementation error in shen.initialise-arity-table")))))
    (let ((result (funcall #'tail-trampoline V931)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/systemf (V933)
  (ignore V933)
  (shen/let W934
	    (shen/get 'shen 'shen.external-symbols
		      (shen/value '*property-vector*))
	    (shen/let W935
		      (shen/put 'shen 'shen.external-symbols
				(shen/adjoin V933 W934)
				(shen/value '*property-vector*))
		      V933)))

(defun shen/adjoin (V936 V937)
  (ignore V936 V937)
  (shen/if (shen/element? V936 V937) V937 (append (list V936) V937)))

(defun shen/shen.lambda-entry (V938)
  (ignore V938)
  (shen/let W939 (shen/arity V938)
	    (shen/if (shen/or (shen/= W939 -1) (shen/= W939 0)) nil
		     (append (list V938)
			     (shen/eval-kl
			      (shen/shen.lambda-function (list V938)
							 W939))))))

(defun shen/shen.set-lambda-form-entry (V940)
  (ignore V940)
  (shen/cond
   ((shen/cons? V940)
    (shen/put (shen/hd V940) 'shen.lambda-form (nthcdr 1 V940)
	      (shen/value '*property-vector*)))
   (shen/true (shen/shen.f-error 'shen.set-lambda-form-entry))))

(defun shen/shen.build-lambda-table (V941)
  (ignore V941)
  (shen/let W942
	    (shen/map (shen/lambda Z943 (shen/shen.lambda-entry Z943))
		      V941)
	    (shen/shen.for-each
	     (shen/lambda Z944 (shen/shen.set-lambda-form-entry Z944))
	     (append
	      (list
	       (append (list 'shen.register-source-form)
		       (shen/lambda Z945
				    (shen/lambda Z946
						 (shen/shen.register-source-form
						  Z945 Z946))))
	       (append (list 'shen.unregister-source-form)
		       (shen/lambda Z947
				    (shen/shen.unregister-source-form
				     Z947)))
	       (append (list 'shen.tuple)
		       (shen/lambda Z948 (shen/shen.tuple Z948)))
	       (append (list 'shen.pvar)
		       (shen/lambda Z949 (shen/shen.pvar Z949)))
	       (append (list 'shen.dictionary)
		       (shen/lambda Z950 (shen/shen.dictionary Z950)))
	       (append (list 'shen.print-prolog-vector)
		       (shen/lambda Z951
				    (shen/shen.print-prolog-vector
				     Z951)))
	       (append (list 'shen.print-freshterm)
		       (shen/lambda Z952
				    (shen/shen.print-freshterm Z952)))
	       (append (list 'shen.printF)
		       (shen/lambda Z953 (shen/shen.printF Z953))))
	      W942))))

(defun shen/shen.typecheck (V4955 V4956)
  (ignore V4955 V4956)
  (shen/let W4957 (shen/shen.extract-vars V4956)
	    (shen/let W4958 (shen/shen.rectify-type V4956)
		      (shen/let W4959 (shen/shen.curry V4955)
				(shen/internal/apply-function-expression
				 (shen/internal/apply-function-expression
				  (shen/internal/apply-function-expression
				   (shen/internal/apply-function-expression
				    (shen/lambda Z4960
						 (shen/lambda Z4961
							      (shen/lambda
							       Z4962
							       (shen/lambda
								Z4963
								(shen/let
								 W4964
								 (shen/shen.newpv
								  Z4960)
								 (shen/shen.gc
								  Z4960
								  (shen/do
								   (shen/shen.incinfs)
								   (shen/shen.insert-prolog-variables
								    (shen/receive
								     (shen/shen.deref
								      W4957
								      Z4960))
								    (shen/receive
								     (shen/shen.deref
								      W4958
								      Z4960))
								    W4964
								    Z4960
								    Z4961
								    Z4962
								    (shen/freeze
								     (shen/shen.toplevel-forms
								      (shen/receive
								       (shen/shen.deref
									W4959
									Z4960))
								      W4964
								      Z4960
								      Z4961
								      Z4962
								      (shen/freeze
								       (shen/return
									W4964
									Z4960
									Z4961
									Z4962
									Z4963))))))))))))
				    (list (shen/shen.prolog-vector)))
				   (list
				    (shen/@v 'true
					     (shen/@v 0
						      (shen/vector 0)))))
				  (list 0))
				 (list (shen/freeze 'true)))))))

(defun shen/shen.insert-prolog-variables
    (V4965 V4966 V4967 V4968 V4969 V4970 V4971)
  (ignore V4965 V4966 V4967 V4968 V4969 V4970 V4971)
  (cl-flet
      ((tail-trampoline (V4965 V4966 V4967 V4968 V4969 V4970 V4971)
	 (ignore V4965 V4966 V4967 V4968 V4969 V4970 V4971)
	 (shen/let W4972
		   (shen/if (shen/shen.unlocked? V4969)
			    (shen/let W4973
				      (shen/shen.lazyderef V4965 V4968)
				      (shen/if
				       (shen/internal/predicate->shen
					(null W4973))
				       (shen/do (shen/shen.incinfs)
						(shen/is! V4966 V4967
							  V4968 V4969
							  V4970 V4971))
				       'false))
			    'false)
		   (shen/if (shen/= W4972 'false)
			    (shen/if (shen/shen.unlocked? V4969)
				     (shen/let W4974
					       (shen/shen.lazyderef
						V4965 V4968)
					       (shen/if
						(shen/cons? W4974)
						(shen/let W4975
							  (shen/hd
							   W4974)
							  (shen/let
							   W4976
							   (nthcdr 1
								   W4974)
							   (shen/let
							    W4977
							    (shen/shen.newpv
							     V4968)
							    (shen/shen.gc
							     V4968
							     (shen/do
							      (shen/shen.incinfs)
							      (vector
							       (list
								W4976
								(shen/subst
								 (shen/shen.deref
								  W4977
								  V4968)
								 W4975
								 V4966)
								V4967
								V4968
								V4969
								V4970
								V4971)))))))
						'false))
				     'false)
			    W4972))))
    (let
	((result
	  (funcall #'tail-trampoline V4965 V4966 V4967 V4968 V4969
		   V4970 V4971)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.toplevel-forms (V4978 V4979 V4980 V4981 V4982 V4983)
  (ignore V4978 V4979 V4980 V4981 V4982 V4983)
  (shen/let W4984 (1+ V4982)
	    (shen/let W4985
		      (shen/if (shen/shen.unlocked? V4981)
			       (shen/let W4986
					 (shen/shen.lazyderef V4978
							      V4980)
					 (shen/if (shen/cons? W4986)
						  (shen/let W4987
							    (shen/shen.lazyderef
							     (shen/hd
							      W4986)
							     V4980)
							    (shen/if
							     (shen/=
							      W4987
							      'define)
							     (shen/let
							      W4988
							      (shen/shen.lazyderef
							       (nthcdr
								1
								W4986)
							       V4980)
							      (shen/if
							       (shen/cons?
								W4988)
							       (shen/let
								W4989
								(shen/hd
								 W4988)
								(shen/let
								 W4990
								 (nthcdr
								  1
								  W4988)
								 (shen/do
								  (shen/shen.incinfs)
								  (shen/when
								   (shen/shen.type-theory-enabled?)
								   V4980
								   V4981
								   W4984
								   (shen/freeze
								    (shen/shen.cut
								     V4980
								     V4981
								     W4984
								     (shen/freeze
								      (shen/shen.signal-def
								       (shen/value
									'shen.*spy*)
								       W4989
								       V4980
								       V4981
								       W4984
								       (shen/freeze
									(shen/shen.t*
									 (append
									  (list
									   'define
									   W4989)
									  W4990)
									 V4979
									 V4980
									 V4981
									 W4984
									 V4983))))))))))
							       'false))
							     'false))
						  'false))
			       'false)
		      (shen/if (shen/= W4985 'false)
			       (shen/let W4991
					 (shen/if
					  (shen/shen.unlocked? V4981)
					  (shen/do (shen/shen.incinfs)
						   (shen/shen.system-S
						    (list V4978
							  (shen/intern
							   ":")
							  V4979)
						    nil V4980 V4981
						    W4984 V4983))
					  'false)
					 (shen/if
					  (shen/= W4991 'false)
					  (shen/let W4992
						    (shen/if
						     (shen/shen.unlocked?
						      V4981)
						     (shen/do
						      (shen/shen.incinfs)
						      (shen/when
						       (shen/shen.watch-again)
						       V4980 V4981
						       W4984
						       (shen/freeze
							(shen/shen.system-S
							 (list V4978
							       (shen/intern
								":")
							       V4979)
							 nil V4980
							 V4981 W4984
							 V4983))))
						     'false)
						    (shen/if
						     (shen/= W4992
							     'false)
						     (shen/let W4993
							       (shen/if
								(shen/shen.unlocked?
								 V4981)
								(shen/do
								 (shen/shen.incinfs)
								 (shen/shen.expression-failed
								  V4978
								  V4980
								  V4981
								  W4984
								  V4983))
								'false)
							       (shen/if
								(shen/=
								 W4993
								 'false)
								(shen/shen.unlock
								 V4981
								 W4984)
								W4993))
						     W4992))
					  W4991))
			       W4985))))

(defun shen/shen.expression-failed (V5002 V5003 V5004 V5005 V5006)
  (ignore V5002 V5003 V5004 V5005 V5006)
  (shen/do
   (shen/shen.report-failure (list 'shen.expression-failed V5002))
   'false))

(defun shen/shen.signal-def (V5007 V5008 V5009 V5010 V5011 V5012)
  (ignore V5007 V5008 V5009 V5010 V5011 V5012) (shen/let W5013
							 (shen/if
							  (shen/shen.unlocked?
							   V5010)
							  (shen/let
							   W5014
							   (shen/shen.lazyderef
							    V5007
							    V5009)
							   (shen/if
							    (shen/=
							     W5014
							     'false)
							    (shen/do
							     (shen/shen.incinfs)
							     (shen/thaw
							      V5012))
							    'false))
							  'false)
							 (shen/if
							  (shen/=
							   W5013
							   'false)
							  (shen/if
							   (shen/shen.unlocked?
							    V5010)
							   (shen/let
							    W5015
							    (shen/shen.lazyderef
							     V5007
							     V5009)
							    (shen/if
							     (shen/=
							      W5015
							      'true)
							     (shen/let
							      W5016
							      (shen/shen.newpv
							       V5009)
							      (shen/shen.gc
							       V5009
							       (shen/do
								(shen/shen.incinfs)
								(shen/is
								 W5016
								 (shen/pr
								  (shen/cn
								   "
typechecking (fn "
								   (shen/shen.app
								    (shen/shen.deref
								     V5008
								     V5009)
								    ")
"
								    'shen.a))
								  (shen/stoutput))
								 V5009
								 V5010
								 V5011
								 V5012))))
							     'false))
							   'false)
							  W5013)))

(defun shen/shen.rectify-type (V5017)
  (ignore V5017) (shen/shen.demodulate (shen/shen.curry-type V5017)))

(defun shen/shen.demodulate (V5018)
  (ignore V5018)
  (cl-flet
      ((tail-trampoline (V5018) (ignore V5018)
	 (shen/trap-error
	  (shen/let W5019
		    (shen/shen.walk
		     (shen/lambda Z5020 (shen/shen.demod Z5020)) V5018)
		    (shen/if (shen/= W5019 V5018) V5018
			     (vector (list W5019))))
	  (shen/lambda Z5021 V5018))))
    (let ((result (funcall #'tail-trampoline V5018)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.curry-type (V5022)
  (ignore V5022)
  (cl-flet
      ((tail-trampoline (V5022) (ignore V5022)
	 (shen/cond
	  ((shen/and (shen/cons? V5022)
		     (shen/and (shen/cons? (nthcdr 1 V5022))
			       (shen/and
				(shen/= '-->
					(shen/hd (nthcdr 1 V5022)))
				(shen/and
				 (shen/cons? (nthcdr 2 V5022))
				 (shen/and
				  (shen/cons? (nthcdr 3 V5022))
				  (shen/= '-->
					  (shen/hd (nthcdr 3 V5022))))))))
	   (vector (list (list (shen/hd V5022) '--> (nthcdr 2 V5022)))))
	  ((shen/and (shen/cons? V5022)
		     (shen/and (shen/cons? (shen/hd V5022))
			       (shen/and
				(shen/= 'list
					(shen/hd (shen/hd V5022)))
				(shen/and
				 (shen/cons?
				  (nthcdr 1 (shen/hd V5022)))
				 (shen/and
				  (shen/internal/predicate->shen
				   (null (nthcdr 2 (shen/hd V5022))))
				  (shen/and
				   (shen/cons? (nthcdr 1 V5022))
				   (shen/and
				    (shen/= '==>
					    (shen/hd (nthcdr 1 V5022)))
				    (shen/and
				     (shen/cons? (nthcdr 2 V5022))
				     (shen/internal/predicate->shen
				      (null (nthcdr 3 V5022)))))))))))
	   (vector
	    (list
	     (list (shen/hd V5022) '-->
		   (append (list 'str (shen/hd V5022))
			   (nthcdr 2 V5022))))))
	  ((shen/and (shen/cons? V5022)
		     (shen/and (shen/cons? (nthcdr 1 V5022))
			       (shen/and
				(shen/= '* (shen/hd (nthcdr 1 V5022)))
				(shen/and
				 (shen/cons? (nthcdr 2 V5022))
				 (shen/and
				  (shen/cons? (nthcdr 3 V5022))
				  (shen/= '*
					  (shen/hd (nthcdr 3 V5022))))))))
	   (vector (list (list (shen/hd V5022) '* (nthcdr 2 V5022)))))
	  ((shen/cons? V5022)
	   (shen/map (shen/lambda Z5023 (shen/shen.curry-type Z5023))
		     V5022))
	  (shen/true V5022))))
    (let ((result (funcall #'tail-trampoline V5022)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.curry (V5024)
  (ignore V5024)
  (cl-flet
      ((tail-trampoline (V5024) (ignore V5024)
	 (shen/cond
	  ((shen/and (shen/cons? V5024)
		     (shen/and (shen/= 'define (shen/hd V5024))
			       (shen/cons? (nthcdr 1 V5024))))
	   V5024)
	  ((shen/and (shen/cons? V5024)
		     (shen/and (shen/= 'type (shen/hd V5024))
			       (shen/and (shen/cons? (nthcdr 1 V5024))
					 (shen/and
					  (shen/cons? (nthcdr 2 V5024))
					  (shen/internal/predicate->shen
					   (null (nthcdr 3 V5024)))))))
	   (append
	    (list 'type (shen/shen.curry (shen/hd (nthcdr 1 V5024))))
	    (nthcdr 2 V5024)))
	  ((shen/and (shen/cons? V5024)
		     (shen/shen.special? (shen/hd V5024)))
	   (append (list (shen/hd V5024))
		   (shen/map
		    (shen/lambda Z5025 (shen/shen.curry Z5025))
		    (nthcdr 1 V5024))))
	  ((shen/and (shen/cons? V5024)
		     (shen/shen.extraspecial? (shen/hd V5024)))
	   V5024)
	  ((shen/and (shen/cons? V5024)
		     (shen/and (shen/cons? (nthcdr 1 V5024))
			       (shen/cons? (nthcdr 2 V5024))))
	   (vector
	    (list
	     (append
	      (list (list (shen/hd V5024) (shen/hd (nthcdr 1 V5024))))
	      (nthcdr 2 V5024)))))
	  ((shen/and (shen/cons? V5024)
		     (shen/and (shen/cons? (nthcdr 1 V5024))
			       (shen/internal/predicate->shen
				(null (nthcdr 2 V5024)))))
	   (list (shen/shen.curry (shen/hd V5024))
		 (shen/shen.curry (shen/hd (nthcdr 1 V5024)))))
	  (shen/true V5024))))
    (let ((result (funcall #'tail-trampoline V5024)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.special? (V5026)
  (ignore V5026) (shen/element? V5026 (shen/value 'shen.*special*)))

(defun shen/shen.extraspecial? (V5027)
  (ignore V5027)
  (shen/element? V5027 (shen/value 'shen.*extraspecial*)))

(defun shen/shen.system-S (V5028 V5029 V5030 V5031 V5032 V5033)
  (ignore V5028 V5029 V5030 V5031 V5032 V5033)
  (shen/let W5034 (1+ V5032)
	    (shen/let W5035
		      (shen/if (shen/shen.unlocked? V5031)
			       (shen/do (shen/shen.incinfs)
					(shen/when
					 (shen/shen.maxinfexceeded?)
					 V5030 V5031 W5034 V5033))
			       'false)
		      (shen/if (shen/= W5035 'false)
			       (shen/let W5036
					 (shen/if
					  (shen/shen.unlocked? V5031)
					  (shen/let W5037
						    (shen/shen.lazyderef
						     V5028 V5030)
						    (shen/if
						     (shen/cons? W5037)
						     (shen/let W5038
							       (shen/hd
								W5037)
							       (shen/let
								W5039
								(shen/shen.lazyderef
								 (nthcdr
								  1
								  W5037)
								 V5030)
								(shen/if
								 (shen/cons?
								  W5039)
								 (shen/let
								  W5040
								  (shen/hd
								   W5039)
								  (shen/let
								   W5041
								   (shen/shen.lazyderef
								    (nthcdr
								     1
								     W5039)
								    V5030)
								   (shen/if
								    (shen/cons?
								     W5041)
								    (shen/let
								     W5042
								     (shen/hd
								      W5041)
								     (shen/let
								      W5043
								      (shen/shen.lazyderef
								       (nthcdr
									1
									W5041)
								       V5030)
								      (shen/if
								       (shen/internal/predicate->shen
									(null
									 W5043))
								       (shen/do
									(shen/shen.incinfs)
									(shen/when
									 (shen/=
									  (shen/shen.deref
									   W5040
									   V5030)
									  (shen/intern
									   ":"))
									 V5030
									 V5031
									 W5034
									 (shen/freeze
									  (shen/when
									   (shen/shen.type-theory-enabled?)
									   V5030
									   V5031
									   W5034
									   (shen/freeze
									    (shen/shen.cut
									     V5030
									     V5031
									     W5034
									     (shen/freeze
									      (shen/shen.system-S-h
									       W5038
									       W5042
									       V5029
									       V5030
									       V5031
									       W5034
									       V5033))))))))
								       'false)))
								    'false)))
								 'false)))
						     'false))
					  'false)
					 (shen/if
					  (shen/= W5036 'false)
					  (shen/let W5044
						    (shen/if
						     (shen/shen.unlocked?
						      V5031)
						     (shen/do
						      (shen/shen.incinfs)
						      (shen/when
						       (shen/value
							'shen.*spy*)
						       V5030 V5031
						       W5034
						       (shen/freeze
							(shen/shen.show
							 V5028 V5029
							 V5030 V5031
							 W5034 V5033))))
						     'false)
						    (shen/if
						     (shen/= W5044
							     'false)
						     (shen/let W5045
							       (shen/if
								(shen/shen.unlocked?
								 V5031)
								(shen/do
								 (shen/shen.incinfs)
								 (shen/shen.search-user-datatypes
								  V5028
								  V5029
								  (shen/value
								   'shen.*datatypes*)
								  V5030
								  V5031
								  W5034
								  V5033))
								'false)
							       (shen/if
								(shen/=
								 W5045
								 'false)
								(shen/shen.unlock
								 V5031
								 W5034)
								W5045))
						     W5044))
					  W5036))
			       W5035))))

(defun shen/shen.show (V5052 V5053 V5054 V5055 V5056 V5057)
  (ignore V5052 V5053 V5054 V5055 V5056 V5057)
  (shen/do (shen/shen.line)
	   (shen/do (shen/shen.show-p (shen/shen.deref V5052 V5054))
		    (shen/do (shen/nl 2)
			     (shen/do
			      (shen/shen.show-assumptions
			       (shen/shen.deref V5053 V5054) 1)
			      (shen/do (shen/shen.pause-for-user)
				       'false))))))

(defun shen/shen.line nil
  (shen/let W5058 (shen/inferences) (shen/pr (shen/cn
					      "____________________________________________________________ "
					      (shen/shen.app W5058
							     (shen/cn
							      " inference"
							      (shen/shen.app
							       (shen/if
								(shen/=
								 1
								 W5058)
								"" "s")
							       " 
?- "
							       'shen.a))
							     'shen.a))
					     (shen/stoutput))))

(defun shen/shen.show-p (V5059)
  (ignore V5059)
  (shen/cond
   ((shen/and (shen/cons? V5059)
	      (shen/and (shen/cons? (nthcdr 1 V5059))
			(shen/and (shen/cons? (nthcdr 2 V5059))
				  (shen/and
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V5059)))
				   (shen/= (shen/hd (nthcdr 1 V5059))
					   (shen/intern ":"))))))
    (shen/do (shen/shen.prterm (shen/hd V5059))
	     (shen/do (shen/pr " : " (shen/stoutput))
		      (shen/pr
		       (shen/shen.app (shen/hd (nthcdr 2 V5059)) ""
				      'shen.r)
		       (shen/stoutput)))))
   (shen/true (shen/shen.prterm V5059))))

(defun shen/shen.prterm (V5060)
  (ignore V5060)
  (shen/cond
   ((shen/and (shen/cons? V5060)
	      (shen/and (shen/= 'cons (shen/hd V5060))
			(shen/and (shen/cons? (nthcdr 1 V5060))
				  (shen/and
				   (shen/cons? (nthcdr 2 V5060))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V5060)))))))
    (shen/do (shen/pr "[" (shen/stoutput))
	     (shen/do (shen/shen.prterm (shen/hd (nthcdr 1 V5060)))
		      (shen/do
		       (shen/shen.prtl (shen/hd (nthcdr 2 V5060)))
		       (shen/pr "]" (shen/stoutput))))))
   ((shen/cons? V5060)
    (shen/do (shen/pr "(" (shen/stoutput))
	     (shen/do (shen/shen.prterm (shen/hd V5060))
		      (shen/do
		       (shen/map
			(shen/lambda Z5061
				     (shen/do
				      (shen/pr " " (shen/stoutput))
				      (shen/shen.prterm Z5061)))
			(nthcdr 1 V5060))
		       (shen/pr ")" (shen/stoutput))))))
   (shen/true (shen/print V5060))))

(defun shen/shen.prtl (V5062)
  (ignore V5062)
  (cl-flet
      ((tail-trampoline (V5062) (ignore V5062)
	 (shen/cond ((shen/internal/predicate->shen (null V5062)) "")
		    ((shen/and (shen/cons? V5062)
			       (shen/and
				(shen/= 'cons (shen/hd V5062))
				(shen/and
				 (shen/cons? (nthcdr 1 V5062))
				 (shen/and
				  (shen/cons? (nthcdr 2 V5062))
				  (shen/internal/predicate->shen
				   (null (nthcdr 3 V5062)))))))
		     (shen/do (shen/pr " " (shen/stoutput))
			      (shen/do
			       (shen/shen.prterm
				(shen/hd (nthcdr 1 V5062)))
			       (vector
				(list (shen/hd (nthcdr 2 V5062)))))))
		    (shen/true
		     (shen/do (shen/pr " | " (shen/stoutput))
			      (shen/shen.prterm V5062))))))
    (let ((result (funcall #'tail-trampoline V5062)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.show-assumptions (V5069 V5070)
  (ignore V5069 V5070) (cl-flet ((tail-trampoline (V5069 V5070)
				   (ignore V5069 V5070) (shen/cond
							 ((shen/internal/predicate->shen
							   (null V5069))
							  (shen/pr "
> "
								   (shen/stoutput)))
							 ((shen/cons?
							   V5069)
							  (shen/do
							   (shen/pr
							    (shen/shen.app
							     V5070
							     ". "
							     'shen.a)
							    (shen/stoutput))
							   (shen/do
							    (shen/shen.show-p
							     (shen/hd
							      V5069))
							    (shen/do
							     (shen/nl
							      1)
							     (vector
							      (list
							       (nthcdr
								1
								V5069)
							       (1+
								V5070)))))))
							 (shen/true
							  (shen/simple-error
							   "implementation error in shen.show-assumptions")))))
			 (let
			     ((result
			       (funcall #'tail-trampoline V5069 V5070)))
			   (while (vectorp result)
			     (setq result
				   (apply #'tail-trampoline
					  (aref result 0))))
			   result)))

(defun shen/shen.pause-for-user nil
  (shen/let W5071 (shen/read-byte (shen/stinput)) (shen/if
						   (shen/= W5071 94)
						   (shen/simple-error "input aborted
")
						   (shen/nl 1))))

(defun shen/shen.watch (V5072 V5073 V5074 V5075 V5076 V5077 V5078)
  (ignore V5072 V5073 V5074 V5075 V5076 V5077 V5078)
  (shen/if (shen/value 'shen.*spy*)
	   (shen/shen.show (list V5072 (shen/intern ":") V5073) V5074
			   V5075 V5076 V5077 V5078)
	   (shen/do
	    (shen/internal/apply-function-expression
	     (shen/value 'shen.*type-failure-hook*)
	     (list
	      (list 'shen.goal (shen/shen.lazyderef V5072 V5075)
		    (shen/shen.deref V5073 V5075)
		    (shen/shen.deref V5074 V5075) V5078)))
	    'false)))

(defun shen/shen.type-theory-enabled? nil
  (shen/value 'shen.*shen-type-theory-enabled?*))

(defun shen/shen.maxinfexceeded? nil
  (shen/if
   (shen/> (shen/inferences) (shen/value 'shen.*maxinferences*))
   (shen/simple-error "maximum inferences exceeded") 'false))

(defun shen/shen.system-S-h
    (V5079 V5080 V5081 V5082 V5083 V5084 V5085)
  (ignore V5079 V5080 V5081 V5082 V5083 V5084 V5085)
  (shen/let W5086 (1+ V5084)
	    (shen/let W5087
		      (shen/if (shen/shen.unlocked? V5083)
			       (shen/do (shen/shen.incinfs)
					(shen/when
					 (shen/value 'shen.*watching*)
					 V5082 V5083 W5086
					 (shen/freeze
					  (shen/shen.watch V5079 V5080
							   V5081 V5082
							   V5083 W5086
							   V5085))))
			       'false)
		      (shen/if (shen/= W5087 'false)
			       (shen/let W5088
					 (shen/if
					  (shen/shen.unlocked? V5083)
					  (shen/do (shen/shen.incinfs)
						   (shen/when
						    (shen/not
						     (shen/cons?
						      (shen/shen.lazyderef
						       V5079 V5082)))
						    V5082 V5083 W5086
						    (shen/freeze
						     (shen/shen.primitive
						      V5079 V5080
						      V5082 V5083
						      W5086 V5085))))
					  'false)
					 (shen/if
					  (shen/= W5088 'false)
					  (shen/let W5089
						    (shen/if
						     (shen/shen.unlocked?
						      V5083)
						     (shen/do
						      (shen/shen.incinfs)
						      (shen/shen.by-hypothesis
						       V5079 V5080
						       V5081 V5082
						       V5083 W5086
						       V5085))
						     'false)
						    (shen/if
						     (shen/= W5089
							     'false)
						     (shen/let W5090
							       (shen/if
								(shen/shen.unlocked?
								 V5083)
								(shen/let
								 W5091
								 (shen/shen.lazyderef
								  V5079
								  V5082)
								 (shen/if
								  (shen/cons?
								   W5091)
								  (shen/let
								   W5092
								   (shen/hd
								    W5091)
								   (shen/let
								    W5093
								    (shen/shen.lazyderef
								     (nthcdr
								      1
								      W5091)
								     V5082)
								    (shen/if
								     (shen/internal/predicate->shen
								      (null
								       W5093))
								     (shen/do
								      (shen/shen.incinfs)
								      (shen/shen.lookupsig
								       W5092
								       (list
									'-->
									V5080)
								       V5082
								       V5083
								       W5086
								       V5085))
								     'false)))
								  'false))
								'false)
							       (shen/if
								(shen/=
								 W5090
								 'false)
								(shen/let
								 W5094
								 (shen/if
								  (shen/shen.unlocked?
								   V5083)
								  (shen/let
								   W5095
								   (shen/shen.lazyderef
								    V5079
								    V5082)
								   (shen/if
								    (shen/cons?
								     W5095)
								    (shen/let
								     W5096
								     (shen/shen.lazyderef
								      (shen/hd
								       W5095)
								      V5082)
								     (shen/if
								      (shen/=
								       W5096
								       'fn)
								      (shen/let
								       W5097
								       (shen/shen.lazyderef
									(nthcdr
									 1
									 W5095)
									V5082)
								       (shen/if
									(shen/cons?
									 W5097)
									(shen/let
									 W5098
									 (shen/hd
									  W5097)
									 (shen/let
									  W5099
									  (shen/shen.lazyderef
									   (nthcdr
									    1
									    W5097)
									   V5082)
									  (shen/if
									   (shen/internal/predicate->shen
									    (null
									     W5099))
									   (shen/do
									    (shen/shen.incinfs)
									    (shen/when
									     (shen/=
									      (shen/arity
									       (shen/shen.deref
										W5098
										V5082))
									      0)
									     V5082
									     V5083
									     W5086
									     (shen/freeze
									      (shen/shen.cut
									       V5082
									       V5083
									       W5086
									       (shen/freeze
										(shen/shen.system-S-h
										 (list
										  W5098)
										 V5080
										 V5081
										 V5082
										 V5083
										 W5086
										 V5085))))))
									   'false)))
									'false))
								      'false))
								    'false))
								  'false)
								 (shen/if
								  (shen/=
								   W5094
								   'false)
								  (shen/let
								   W5100
								   (shen/if
								    (shen/shen.unlocked?
								     V5083)
								    (shen/let
								     W5101
								     (shen/shen.lazyderef
								      V5079
								      V5082)
								     (shen/if
								      (shen/cons?
								       W5101)
								      (shen/let
								       W5102
								       (shen/shen.lazyderef
									(shen/hd
									 W5101)
									V5082)
								       (shen/if
									(shen/=
									 W5102
									 'fn)
									(shen/let
									 W5103
									 (shen/shen.lazyderef
									  (nthcdr
									   1
									   W5101)
									  V5082)
									 (shen/if
									  (shen/cons?
									   W5103)
									  (shen/let
									   W5104
									   (shen/hd
									    W5103)
									   (shen/let
									    W5105
									    (shen/shen.lazyderef
									     (nthcdr
									      1
									      W5103)
									     V5082)
									    (shen/if
									     (shen/internal/predicate->shen
									      (null
									       W5105))
									     (shen/do
									      (shen/shen.incinfs)
									      (shen/shen.lookupsig
									       W5104
									       V5080
									       V5082
									       V5083
									       W5086
									       V5085))
									     'false)))
									  'false))
									'false))
								      'false))
								    'false)
								   (shen/if
								    (shen/=
								     W5100
								     'false)
								    (shen/let
								     W5106
								     (shen/if
								      (shen/shen.unlocked?
								       V5083)
								      (shen/let
								       W5107
								       (shen/shen.lazyderef
									V5079
									V5082)
								       (shen/if
									(shen/cons?
									 W5107)
									(shen/let
									 W5108
									 (shen/hd
									  W5107)
									 (shen/let
									  W5109
									  (shen/shen.lazyderef
									   (nthcdr
									    1
									    W5107)
									   V5082)
									  (shen/if
									   (shen/cons?
									    W5109)
									   (shen/let
									    W5110
									    (shen/hd
									     W5109)
									    (shen/let
									     W5111
									     (shen/shen.lazyderef
									      (nthcdr
									       1
									       W5109)
									      V5082)
									     (shen/if
									      (shen/internal/predicate->shen
									       (null
										W5111))
									      (shen/let
									       W5112
									       (shen/shen.newpv
										V5082)
									       (shen/shen.gc
										V5082
										(shen/do
										 (shen/shen.incinfs)
										 (shen/when
										  (shen/not
										   (shen/cons?
										    (shen/shen.lazyderef
										     W5108
										     V5082)))
										  V5082
										  V5083
										  W5086
										  (shen/freeze
										   (shen/shen.lookupsig
										    W5108
										    (list
										     W5112
										     '-->
										     V5080)
										    V5082
										    V5083
										    W5086
										    (shen/freeze
										     (shen/shen.system-S-h
										      W5110
										      W5112
										      V5081
										      V5082
										      V5083
										      W5086
										      V5085))))))))
									      'false)))
									   'false)))
									'false))
								      'false)
								     (shen/if
								      (shen/=
								       W5106
								       'false)
								      (shen/let
								       W5113
								       (shen/if
									(shen/shen.unlocked?
									 V5083)
									(shen/let
									 W5114
									 (shen/shen.lazyderef
									  V5079
									  V5082)
									 (shen/if
									  (shen/cons?
									   W5114)
									  (shen/let
									   W5115
									   (shen/hd
									    W5114)
									   (shen/let
									    W5116
									    (shen/shen.lazyderef
									     (nthcdr
									      1
									      W5114)
									     V5082)
									    (shen/if
									     (shen/cons?
									      W5116)
									     (shen/let
									      W5117
									      (shen/hd
									       W5116)
									      (shen/let
									       W5118
									       (shen/shen.lazyderef
										(nthcdr
										 1
										 W5116)
										V5082)
									       (shen/if
										(shen/internal/predicate->shen
										 (null
										  W5118))
										(shen/let
										 W5119
										 (shen/shen.newpv
										  V5082)
										 (shen/shen.gc
										  V5082
										  (shen/do
										   (shen/shen.incinfs)
										   (shen/shen.system-S-h
										    W5115
										    (list
										     W5119
										     '-->
										     V5080)
										    V5081
										    V5082
										    V5083
										    W5086
										    (shen/freeze
										     (shen/shen.system-S-h
										      W5117
										      W5119
										      V5081
										      V5082
										      V5083
										      W5086
										      V5085))))))
										'false)))
									     'false)))
									  'false))
									'false)
								       (shen/if
									(shen/=
									 W5113
									 'false)
									(shen/let
									 W5120
									 (shen/if
									  (shen/shen.unlocked?
									   V5083)
									  (shen/let
									   W5121
									   (shen/shen.lazyderef
									    V5079
									    V5082)
									   (shen/if
									    (shen/cons?
									     W5121)
									    (shen/let
									     W5122
									     (shen/shen.lazyderef
									      (shen/hd
									       W5121)
									      V5082)
									     (shen/if
									      (shen/=
									       W5122
									       'cons)
									      (shen/let
									       W5123
									       (shen/shen.lazyderef
										(nthcdr
										 1
										 W5121)
										V5082)
									       (shen/if
										(shen/cons?
										 W5123)
										(shen/let
										 W5124
										 (shen/hd
										  W5123)
										 (shen/let
										  W5125
										  (shen/shen.lazyderef
										   (nthcdr
										    1
										    W5123)
										   V5082)
										  (shen/if
										   (shen/cons?
										    W5125)
										   (shen/let
										    W5126
										    (shen/hd
										     W5125)
										    (shen/let
										     W5127
										     (shen/shen.lazyderef
										      (nthcdr
										       1
										       W5125)
										      V5082)
										     (shen/if
										      (shen/internal/predicate->shen
										       (null
											W5127))
										      (shen/let
										       W5128
										       (shen/shen.lazyderef
											V5080
											V5082)
										       (shen/let
											W5129
											(shen/lambda
											 Z5130
											 (shen/do
											  (shen/shen.incinfs)
											  (shen/shen.system-S-h
											   W5124
											   Z5130
											   V5081
											   V5082
											   V5083
											   W5086
											   (shen/freeze
											    (shen/shen.system-S-h
											     W5126
											     (list
											      'list
											      Z5130)
											     V5081
											     V5082
											     V5083
											     W5086
											     V5085)))))
											(shen/if
											 (shen/cons?
											  W5128)
											 (shen/let
											  W5131
											  (shen/shen.lazyderef
											   (shen/hd
											    W5128)
											   V5082)
											  (shen/let
											   W5132
											   (shen/freeze
											    (shen/let
											     W5133
											     (shen/shen.lazyderef
											      (nthcdr
											       1
											       W5128)
											      V5082)
											     (shen/let
											      W5134
											      (shen/lambda
											       Z5135
											       (shen/internal/apply-higher-order-function
												W5129
												(list
												 Z5135)))
											      (shen/if
											       (shen/cons?
												W5133)
											       (shen/let
												W5136
												(shen/hd
												 W5133)
												(shen/let
												 W5137
												 (shen/shen.lazyderef
												  (nthcdr
												   1
												   W5133)
												  V5082)
												 (shen/let
												  W5138
												  (shen/freeze
												   (shen/internal/apply-higher-order-function
												    W5134
												    (list
												     W5136)))
												  (shen/if
												   (shen/internal/predicate->shen
												    (null
												     W5137))
												   (shen/thaw
												    W5138)
												   (shen/if
												    (shen/shen.pvar?
												     W5137)
												    (shen/shen.bind!
												     W5137
												     nil
												     V5082
												     W5138)
												    'false)))))
											       (shen/if
												(shen/shen.pvar?
												 W5133)
												(shen/let
												 W5139
												 (shen/shen.newpv
												  V5082)
												 (shen/shen.gc
												  V5082
												  (shen/shen.bind!
												   W5133
												   (list
												    W5139)
												   V5082
												   (shen/freeze
												    (shen/internal/apply-higher-order-function
												     W5134
												     (list
												      W5139))))))
												'false)))))
											   (shen/if
											    (shen/=
											     W5131
											     'list)
											    (shen/thaw
											     W5132)
											    (shen/if
											     (shen/shen.pvar?
											      W5131)
											     (shen/shen.bind!
											      W5131
											      'list
											      V5082
											      W5132)
											     'false))))
											 (shen/if
											  (shen/shen.pvar?
											   W5128)
											  (shen/let
											   W5140
											   (shen/shen.newpv
											    V5082)
											   (shen/shen.gc
											    V5082
											    (shen/shen.bind!
											     W5128
											     (list
											      'list
											      W5140)
											     V5082
											     (shen/freeze
											      (shen/internal/apply-higher-order-function
											       W5129
											       (list
												W5140))))))
											  'false))))
										      'false)))
										   'false)))
										'false))
									      'false))
									    'false))
									  'false)
									 (shen/if
									  (shen/=
									   W5120
									   'false)
									  (shen/let
									   W5141
									   (shen/if
									    (shen/shen.unlocked?
									     V5083)
									    (shen/let
									     W5142
									     (shen/shen.lazyderef
									      V5079
									      V5082)
									     (shen/if
									      (shen/cons?
									       W5142)
									      (shen/let
									       W5143
									       (shen/shen.lazyderef
										(shen/hd
										 W5142)
										V5082)
									       (shen/if
										(shen/=
										 W5143
										 '@p)
										(shen/let
										 W5144
										 (shen/shen.lazyderef
										  (nthcdr
										   1
										   W5142)
										  V5082)
										 (shen/if
										  (shen/cons?
										   W5144)
										  (shen/let
										   W5145
										   (shen/hd
										    W5144)
										   (shen/let
										    W5146
										    (shen/shen.lazyderef
										     (nthcdr
										      1
										      W5144)
										     V5082)
										    (shen/if
										     (shen/cons?
										      W5146)
										     (shen/let
										      W5147
										      (shen/hd
										       W5146)
										      (shen/let
										       W5148
										       (shen/shen.lazyderef
											(nthcdr
											 1
											 W5146)
											V5082)
										       (shen/if
											(shen/internal/predicate->shen
											 (null
											  W5148))
											(shen/let
											 W5149
											 (shen/shen.lazyderef
											  V5080
											  V5082)
											 (shen/let
											  W5150
											  (shen/lambda
											   Z5151
											   (shen/lambda
											    Z5152
											    (shen/do
											     (shen/shen.incinfs)
											     (shen/shen.system-S-h
											      W5145
											      Z5151
											      V5081
											      V5082
											      V5083
											      W5086
											      (shen/freeze
											       (shen/shen.system-S-h
												W5147
												Z5152
												V5081
												V5082
												V5083
												W5086
												V5085))))))
											  (shen/if
											   (shen/cons?
											    W5149)
											   (shen/let
											    W5153
											    (shen/hd
											     W5149)
											    (shen/let
											     W5154
											     (shen/shen.lazyderef
											      (nthcdr
											       1
											       W5149)
											      V5082)
											     (shen/let
											      W5155
											      (shen/lambda
											       Z5156
											       (shen/internal/apply-function-expression
												(shen/internal/apply-higher-order-function
												 W5150
												 (list
												  W5153))
												(list
												 Z5156)))
											      (shen/if
											       (shen/cons?
												W5154)
											       (shen/let
												W5157
												(shen/shen.lazyderef
												 (shen/hd
												  W5154)
												 V5082)
												(shen/let
												 W5158
												 (shen/freeze
												  (shen/let
												   W5159
												   (shen/shen.lazyderef
												    (nthcdr
												     1
												     W5154)
												    V5082)
												   (shen/let
												    W5160
												    (shen/lambda
												     Z5161
												     (shen/internal/apply-higher-order-function
												      W5155
												      (list
												       Z5161)))
												    (shen/if
												     (shen/cons?
												      W5159)
												     (shen/let
												      W5162
												      (shen/hd
												       W5159)
												      (shen/let
												       W5163
												       (shen/shen.lazyderef
													(nthcdr
													 1
													 W5159)
													V5082)
												       (shen/let
													W5164
													(shen/freeze
													 (shen/internal/apply-higher-order-function
													  W5160
													  (list
													   W5162)))
													(shen/if
													 (shen/internal/predicate->shen
													  (null
													   W5163))
													 (shen/thaw
													  W5164)
													 (shen/if
													  (shen/shen.pvar?
													   W5163)
													  (shen/shen.bind!
													   W5163
													   nil
													   V5082
													   W5164)
													  'false)))))
												     (shen/if
												      (shen/shen.pvar?
												       W5159)
												      (shen/let
												       W5165
												       (shen/shen.newpv
													V5082)
												       (shen/shen.gc
													V5082
													(shen/shen.bind!
													 W5159
													 (list
													  W5165)
													 V5082
													 (shen/freeze
													  (shen/internal/apply-higher-order-function
													   W5160
													   (list
													    W5165))))))
												      'false)))))
												 (shen/if
												  (shen/=
												   W5157
												   '*)
												  (shen/thaw
												   W5158)
												  (shen/if
												   (shen/shen.pvar?
												    W5157)
												   (shen/shen.bind!
												    W5157
												    '*
												    V5082
												    W5158)
												   'false))))
											       (shen/if
												(shen/shen.pvar?
												 W5154)
												(shen/let
												 W5166
												 (shen/shen.newpv
												  V5082)
												 (shen/shen.gc
												  V5082
												  (shen/shen.bind!
												   W5154
												   (list
												    '*
												    W5166)
												   V5082
												   (shen/freeze
												    (shen/internal/apply-higher-order-function
												     W5155
												     (list
												      W5166))))))
												'false)))))
											   (shen/if
											    (shen/shen.pvar?
											     W5149)
											    (shen/let
											     W5167
											     (shen/shen.newpv
											      V5082)
											     (shen/shen.gc
											      V5082
											      (shen/let
											       W5168
											       (shen/shen.newpv
												V5082)
											       (shen/shen.gc
												V5082
												(shen/shen.bind!
												 W5149
												 (list
												  W5167
												  '*
												  W5168)
												 V5082
												 (shen/freeze
												  (shen/internal/apply-function-expression
												   (shen/internal/apply-higher-order-function
												    W5150
												    (list
												     W5167))
												   (list
												    W5168))))))))
											    'false))))
											'false)))
										     'false)))
										  'false))
										'false))
									      'false))
									    'false)
									   (shen/if
									    (shen/=
									     W5141
									     'false)
									    (shen/let
									     W5169
									     (shen/if
									      (shen/shen.unlocked?
									       V5083)
									      (shen/let
									       W5170
									       (shen/shen.lazyderef
										V5079
										V5082)
									       (shen/if
										(shen/cons?
										 W5170)
										(shen/let
										 W5171
										 (shen/shen.lazyderef
										  (shen/hd
										   W5170)
										  V5082)
										 (shen/if
										  (shen/=
										   W5171
										   '@v)
										  (shen/let
										   W5172
										   (shen/shen.lazyderef
										    (nthcdr
										     1
										     W5170)
										    V5082)
										   (shen/if
										    (shen/cons?
										     W5172)
										    (shen/let
										     W5173
										     (shen/hd
										      W5172)
										     (shen/let
										      W5174
										      (shen/shen.lazyderef
										       (nthcdr
											1
											W5172)
										       V5082)
										      (shen/if
										       (shen/cons?
											W5174)
										       (shen/let
											W5175
											(shen/hd
											 W5174)
											(shen/let
											 W5176
											 (shen/shen.lazyderef
											  (nthcdr
											   1
											   W5174)
											  V5082)
											 (shen/if
											  (shen/internal/predicate->shen
											   (null
											    W5176))
											  (shen/let
											   W5177
											   (shen/shen.lazyderef
											    V5080
											    V5082)
											   (shen/let
											    W5178
											    (shen/lambda
											     Z5179
											     (shen/do
											      (shen/shen.incinfs)
											      (shen/shen.system-S-h
											       W5173
											       Z5179
											       V5081
											       V5082
											       V5083
											       W5086
											       (shen/freeze
												(shen/shen.system-S-h
												 W5175
												 (list
												  'vector
												  Z5179)
												 V5081
												 V5082
												 V5083
												 W5086
												 V5085)))))
											    (shen/if
											     (shen/cons?
											      W5177)
											     (shen/let
											      W5180
											      (shen/shen.lazyderef
											       (shen/hd
												W5177)
											       V5082)
											      (shen/let
											       W5181
											       (shen/freeze
												(shen/let
												 W5182
												 (shen/shen.lazyderef
												  (nthcdr
												   1
												   W5177)
												  V5082)
												 (shen/let
												  W5183
												  (shen/lambda
												   Z5184
												   (shen/internal/apply-higher-order-function
												    W5178
												    (list
												     Z5184)))
												  (shen/if
												   (shen/cons?
												    W5182)
												   (shen/let
												    W5185
												    (shen/hd
												     W5182)
												    (shen/let
												     W5186
												     (shen/shen.lazyderef
												      (nthcdr
												       1
												       W5182)
												      V5082)
												     (shen/let
												      W5187
												      (shen/freeze
												       (shen/internal/apply-higher-order-function
													W5183
													(list
													 W5185)))
												      (shen/if
												       (shen/internal/predicate->shen
													(null
													 W5186))
												       (shen/thaw
													W5187)
												       (shen/if
													(shen/shen.pvar?
													 W5186)
													(shen/shen.bind!
													 W5186
													 nil
													 V5082
													 W5187)
													'false)))))
												   (shen/if
												    (shen/shen.pvar?
												     W5182)
												    (shen/let
												     W5188
												     (shen/shen.newpv
												      V5082)
												     (shen/shen.gc
												      V5082
												      (shen/shen.bind!
												       W5182
												       (list
													W5188)
												       V5082
												       (shen/freeze
													(shen/internal/apply-higher-order-function
													 W5183
													 (list
													  W5188))))))
												    'false)))))
											       (shen/if
												(shen/=
												 W5180
												 'vector)
												(shen/thaw
												 W5181)
												(shen/if
												 (shen/shen.pvar?
												  W5180)
												 (shen/shen.bind!
												  W5180
												  'vector
												  V5082
												  W5181)
												 'false))))
											     (shen/if
											      (shen/shen.pvar?
											       W5177)
											      (shen/let
											       W5189
											       (shen/shen.newpv
												V5082)
											       (shen/shen.gc
												V5082
												(shen/shen.bind!
												 W5177
												 (list
												  'vector
												  W5189)
												 V5082
												 (shen/freeze
												  (shen/internal/apply-higher-order-function
												   W5178
												   (list
												    W5189))))))
											      'false))))
											  'false)))
										       'false)))
										    'false))
										  'false))
										'false))
									      'false)
									     (shen/if
									      (shen/=
									       W5169
									       'false)
									      (shen/let
									       W5190
									       (shen/if
										(shen/shen.unlocked?
										 V5083)
										(shen/let
										 W5191
										 (shen/shen.lazyderef
										  V5079
										  V5082)
										 (shen/if
										  (shen/cons?
										   W5191)
										  (shen/let
										   W5192
										   (shen/shen.lazyderef
										    (shen/hd
										     W5191)
										    V5082)
										   (shen/if
										    (shen/=
										     W5192
										     '@s)
										    (shen/let
										     W5193
										     (shen/shen.lazyderef
										      (nthcdr
										       1
										       W5191)
										      V5082)
										     (shen/if
										      (shen/cons?
										       W5193)
										      (shen/let
										       W5194
										       (shen/hd
											W5193)
										       (shen/let
											W5195
											(shen/shen.lazyderef
											 (nthcdr
											  1
											  W5193)
											 V5082)
											(shen/if
											 (shen/cons?
											  W5195)
											 (shen/let
											  W5196
											  (shen/hd
											   W5195)
											  (shen/let
											   W5197
											   (shen/shen.lazyderef
											    (nthcdr
											     1
											     W5195)
											    V5082)
											   (shen/if
											    (shen/internal/predicate->shen
											     (null
											      W5197))
											    (shen/let
											     W5198
											     (shen/shen.lazyderef
											      V5080
											      V5082)
											     (shen/let
											      W5199
											      (shen/freeze
											       (shen/do
												(shen/shen.incinfs)
												(shen/shen.system-S-h
												 W5194
												 'string
												 V5081
												 V5082
												 V5083
												 W5086
												 (shen/freeze
												  (shen/shen.system-S-h
												   W5196
												   'string
												   V5081
												   V5082
												   V5083
												   W5086
												   V5085)))))
											      (shen/if
											       (shen/=
												W5198
												'string)
											       (shen/thaw
												W5199)
											       (shen/if
												(shen/shen.pvar?
												 W5198)
												(shen/shen.bind!
												 W5198
												 'string
												 V5082
												 W5199)
												'false))))
											    'false)))
											 'false)))
										      'false))
										    'false))
										  'false))
										'false)
									       (shen/if
										(shen/=
										 W5190
										 'false)
										(shen/let
										 W5200
										 (shen/if
										  (shen/shen.unlocked?
										   V5083)
										  (shen/let
										   W5201
										   (shen/shen.lazyderef
										    V5079
										    V5082)
										   (shen/if
										    (shen/cons?
										     W5201)
										    (shen/let
										     W5202
										     (shen/shen.lazyderef
										      (shen/hd
										       W5201)
										      V5082)
										     (shen/if
										      (shen/=
										       W5202
										       'lambda)
										      (shen/let
										       W5203
										       (shen/shen.lazyderef
											(nthcdr
											 1
											 W5201)
											V5082)
										       (shen/if
											(shen/cons?
											 W5203)
											(shen/let
											 W5204
											 (shen/hd
											  W5203)
											 (shen/let
											  W5205
											  (shen/shen.lazyderef
											   (nthcdr
											    1
											    W5203)
											   V5082)
											  (shen/if
											   (shen/cons?
											    W5205)
											   (shen/let
											    W5206
											    (shen/hd
											     W5205)
											    (shen/let
											     W5207
											     (shen/shen.lazyderef
											      (nthcdr
											       1
											       W5205)
											      V5082)
											     (shen/if
											      (shen/internal/predicate->shen
											       (null
												W5207))
											      (shen/let
											       W5208
											       (shen/shen.lazyderef
												V5080
												V5082)
											       (shen/let
												W5209
												(shen/lambda
												 Z5210
												 (shen/lambda
												  Z5211
												  (shen/let
												   W5212
												   (shen/shen.newpv
												    V5082)
												   (shen/shen.gc
												    V5082
												    (shen/let
												     W5213
												     (shen/shen.newpv
												      V5082)
												     (shen/shen.gc
												      V5082
												      (shen/do
												       (shen/shen.incinfs)
												       (shen/bind
													W5213
													(shen/shen.freshterm
													 (shen/shen.lazyderef
													  W5204
													  V5082))
													V5082
													V5083
													W5086
													(shen/freeze
													 (shen/bind
													  W5212
													  (shen/shen.beta
													   (shen/shen.lazyderef
													    W5204
													    V5082)
													   (shen/shen.deref
													    W5213
													    V5082)
													   (shen/shen.deref
													    W5206
													    V5082))
													  V5082
													  V5083
													  W5086
													  (shen/freeze
													   (shen/shen.system-S-h
													    W5212
													    Z5211
													    (append
													     (list
													      (list
													       W5213
													       (shen/intern
														":")
													       Z5210))
													     V5081)
													    V5082
													    V5083
													    W5086
													    V5085))))))))))))
												(shen/if
												 (shen/cons?
												  W5208)
												 (shen/let
												  W5214
												  (shen/hd
												   W5208)
												  (shen/let
												   W5215
												   (shen/shen.lazyderef
												    (nthcdr
												     1
												     W5208)
												    V5082)
												   (shen/let
												    W5216
												    (shen/lambda
												     Z5217
												     (shen/internal/apply-function-expression
												      (shen/internal/apply-higher-order-function
												       W5209
												       (list
													W5214))
												      (list
												       Z5217)))
												    (shen/if
												     (shen/cons?
												      W5215)
												     (shen/let
												      W5218
												      (shen/shen.lazyderef
												       (shen/hd
													W5215)
												       V5082)
												      (shen/let
												       W5219
												       (shen/freeze
													(shen/let
													 W5220
													 (shen/shen.lazyderef
													  (nthcdr
													   1
													   W5215)
													  V5082)
													 (shen/let
													  W5221
													  (shen/lambda
													   Z5222
													   (shen/internal/apply-higher-order-function
													    W5216
													    (list
													     Z5222)))
													  (shen/if
													   (shen/cons?
													    W5220)
													   (shen/let
													    W5223
													    (shen/hd
													     W5220)
													    (shen/let
													     W5224
													     (shen/shen.lazyderef
													      (nthcdr
													       1
													       W5220)
													      V5082)
													     (shen/let
													      W5225
													      (shen/freeze
													       (shen/internal/apply-higher-order-function
														W5221
														(list
														 W5223)))
													      (shen/if
													       (shen/internal/predicate->shen
														(null
														 W5224))
													       (shen/thaw
														W5225)
													       (shen/if
														(shen/shen.pvar?
														 W5224)
														(shen/shen.bind!
														 W5224
														 nil
														 V5082
														 W5225)
														'false)))))
													   (shen/if
													    (shen/shen.pvar?
													     W5220)
													    (shen/let
													     W5226
													     (shen/shen.newpv
													      V5082)
													     (shen/shen.gc
													      V5082
													      (shen/shen.bind!
													       W5220
													       (list
														W5226)
													       V5082
													       (shen/freeze
														(shen/internal/apply-higher-order-function
														 W5221
														 (list
														  W5226))))))
													    'false)))))
												       (shen/if
													(shen/=
													 W5218
													 '-->)
													(shen/thaw
													 W5219)
													(shen/if
													 (shen/shen.pvar?
													  W5218)
													 (shen/shen.bind!
													  W5218
													  '-->
													  V5082
													  W5219)
													 'false))))
												     (shen/if
												      (shen/shen.pvar?
												       W5215)
												      (shen/let
												       W5227
												       (shen/shen.newpv
													V5082)
												       (shen/shen.gc
													V5082
													(shen/shen.bind!
													 W5215
													 (list
													  '-->
													  W5227)
													 V5082
													 (shen/freeze
													  (shen/internal/apply-higher-order-function
													   W5216
													   (list
													    W5227))))))
												      'false)))))
												 (shen/if
												  (shen/shen.pvar?
												   W5208)
												  (shen/let
												   W5228
												   (shen/shen.newpv
												    V5082)
												   (shen/shen.gc
												    V5082
												    (shen/let
												     W5229
												     (shen/shen.newpv
												      V5082)
												     (shen/shen.gc
												      V5082
												      (shen/shen.bind!
												       W5208
												       (list
													W5228
													'-->
													W5229)
												       V5082
												       (shen/freeze
													(shen/internal/apply-function-expression
													 (shen/internal/apply-higher-order-function
													  W5209
													  (list
													   W5228))
													 (list
													  W5229))))))))
												  'false))))
											      'false)))
											   'false)))
											'false))
										      'false))
										    'false))
										  'false)
										 (shen/if
										  (shen/=
										   W5200
										   'false)
										  (shen/let
										   W5230
										   (shen/if
										    (shen/shen.unlocked?
										     V5083)
										    (shen/let
										     W5231
										     (shen/shen.lazyderef
										      V5079
										      V5082)
										     (shen/if
										      (shen/cons?
										       W5231)
										      (shen/let
										       W5232
										       (shen/shen.lazyderef
											(shen/hd
											 W5231)
											V5082)
										       (shen/if
											(shen/=
											 W5232
											 'let)
											(shen/let
											 W5233
											 (shen/shen.lazyderef
											  (nthcdr
											   1
											   W5231)
											  V5082)
											 (shen/if
											  (shen/cons?
											   W5233)
											  (shen/let
											   W5234
											   (shen/hd
											    W5233)
											   (shen/let
											    W5235
											    (shen/shen.lazyderef
											     (nthcdr
											      1
											      W5233)
											     V5082)
											    (shen/if
											     (shen/cons?
											      W5235)
											     (shen/let
											      W5236
											      (shen/hd
											       W5235)
											      (shen/let
											       W5237
											       (shen/shen.lazyderef
												(nthcdr
												 1
												 W5235)
												V5082)
											       (shen/if
												(shen/cons?
												 W5237)
												(shen/let
												 W5238
												 (shen/hd
												  W5237)
												 (shen/let
												  W5239
												  (shen/shen.lazyderef
												   (nthcdr
												    1
												    W5237)
												   V5082)
												  (shen/if
												   (shen/internal/predicate->shen
												    (null
												     W5239))
												   (shen/let
												    W5240
												    (shen/shen.newpv
												     V5082)
												    (shen/shen.gc
												     V5082
												     (shen/let
												      W5241
												      (shen/shen.newpv
												       V5082)
												      (shen/shen.gc
												       V5082
												       (shen/let
													W5242
													(shen/shen.newpv
													 V5082)
													(shen/shen.gc
													 V5082
													 (shen/do
													  (shen/shen.incinfs)
													  (shen/shen.system-S-h
													   W5236
													   W5242
													   V5081
													   V5082
													   V5083
													   W5086
													   (shen/freeze
													    (shen/bind
													     W5241
													     (shen/shen.freshterm
													      (shen/shen.lazyderef
													       W5234
													       V5082))
													     V5082
													     V5083
													     W5086
													     (shen/freeze
													      (shen/bind
													       W5240
													       (shen/shen.beta
														(shen/shen.lazyderef
														 W5234
														 V5082)
														(shen/shen.lazyderef
														 W5241
														 V5082)
														(shen/shen.lazyderef
														 W5238
														 V5082))
													       V5082
													       V5083
													       W5086
													       (shen/freeze
														(shen/shen.system-S-h
														 W5240
														 V5080
														 (append
														  (list
														   (list
														    W5241
														    (shen/intern
														     ":")
														    W5242))
														  V5081)
														 V5082
														 V5083
														 W5086
														 V5085))))))))))))))
												   'false)))
												'false)))
											     'false)))
											  'false))
											'false))
										      'false))
										    'false)
										   (shen/if
										    (shen/=
										     W5230
										     'false)
										    (shen/let
										     W5243
										     (shen/if
										      (shen/shen.unlocked?
										       V5083)
										      (shen/let
										       W5244
										       (shen/shen.lazyderef
											V5079
											V5082)
										       (shen/if
											(shen/cons?
											 W5244)
											(shen/let
											 W5245
											 (shen/shen.lazyderef
											  (shen/hd
											   W5244)
											  V5082)
											 (shen/if
											  (shen/=
											   W5245
											   'open)
											  (shen/let
											   W5246
											   (shen/shen.lazyderef
											    (nthcdr
											     1
											     W5244)
											    V5082)
											   (shen/if
											    (shen/cons?
											     W5246)
											    (shen/let
											     W5247
											     (shen/hd
											      W5246)
											     (shen/let
											      W5248
											      (shen/shen.lazyderef
											       (nthcdr
												1
												W5246)
											       V5082)
											      (shen/if
											       (shen/cons?
												W5248)
											       (shen/let
												W5249
												(shen/hd
												 W5248)
												(shen/let
												 W5250
												 (shen/shen.lazyderef
												  (nthcdr
												   1
												   W5248)
												  V5082)
												 (shen/if
												  (shen/internal/predicate->shen
												   (null
												    W5250))
												  (shen/let
												   W5251
												   (shen/shen.lazyderef
												    V5080
												    V5082)
												   (shen/let
												    W5252
												    (shen/lambda
												     Z5253
												     (shen/do
												      (shen/shen.incinfs)
												      (shen/is!
												       W5249
												       Z5253
												       V5082
												       V5083
												       W5086
												       (shen/freeze
													(shen/when
													 (shen/element?
													  (shen/shen.lazyderef
													   Z5253
													   V5082)
													  (list
													   'in
													   'out))
													 V5082
													 V5083
													 W5086
													 (shen/freeze
													  (shen/shen.system-S-h
													   W5247
													   'string
													   V5081
													   V5082
													   V5083
													   W5086
													   V5085)))))))
												    (shen/if
												     (shen/cons?
												      W5251)
												     (shen/let
												      W5254
												      (shen/shen.lazyderef
												       (shen/hd
													W5251)
												       V5082)
												      (shen/let
												       W5255
												       (shen/freeze
													(shen/let
													 W5256
													 (shen/shen.lazyderef
													  (nthcdr
													   1
													   W5251)
													  V5082)
													 (shen/let
													  W5257
													  (shen/lambda
													   Z5258
													   (shen/internal/apply-higher-order-function
													    W5252
													    (list
													     Z5258)))
													  (shen/if
													   (shen/cons?
													    W5256)
													   (shen/let
													    W5259
													    (shen/hd
													     W5256)
													    (shen/let
													     W5260
													     (shen/shen.lazyderef
													      (nthcdr
													       1
													       W5256)
													      V5082)
													     (shen/let
													      W5261
													      (shen/freeze
													       (shen/internal/apply-higher-order-function
														W5257
														(list
														 W5259)))
													      (shen/if
													       (shen/internal/predicate->shen
														(null
														 W5260))
													       (shen/thaw
														W5261)
													       (shen/if
														(shen/shen.pvar?
														 W5260)
														(shen/shen.bind!
														 W5260
														 nil
														 V5082
														 W5261)
														'false)))))
													   (shen/if
													    (shen/shen.pvar?
													     W5256)
													    (shen/let
													     W5262
													     (shen/shen.newpv
													      V5082)
													     (shen/shen.gc
													      V5082
													      (shen/shen.bind!
													       W5256
													       (list
														W5262)
													       V5082
													       (shen/freeze
														(shen/internal/apply-higher-order-function
														 W5257
														 (list
														  W5262))))))
													    'false)))))
												       (shen/if
													(shen/=
													 W5254
													 'stream)
													(shen/thaw
													 W5255)
													(shen/if
													 (shen/shen.pvar?
													  W5254)
													 (shen/shen.bind!
													  W5254
													  'stream
													  V5082
													  W5255)
													 'false))))
												     (shen/if
												      (shen/shen.pvar?
												       W5251)
												      (shen/let
												       W5263
												       (shen/shen.newpv
													V5082)
												       (shen/shen.gc
													V5082
													(shen/shen.bind!
													 W5251
													 (list
													  'stream
													  W5263)
													 V5082
													 (shen/freeze
													  (shen/internal/apply-higher-order-function
													   W5252
													   (list
													    W5263))))))
												      'false))))
												  'false)))
											       'false)))
											    'false))
											  'false))
											'false))
										      'false)
										     (shen/if
										      (shen/=
										       W5243
										       'false)
										      (shen/let
										       W5264
										       (shen/if
											(shen/shen.unlocked?
											 V5083)
											(shen/let
											 W5265
											 (shen/shen.lazyderef
											  V5079
											  V5082)
											 (shen/if
											  (shen/cons?
											   W5265)
											  (shen/let
											   W5266
											   (shen/shen.lazyderef
											    (shen/hd
											     W5265)
											    V5082)
											   (shen/if
											    (shen/=
											     W5266
											     'type)
											    (shen/let
											     W5267
											     (shen/shen.lazyderef
											      (nthcdr
											       1
											       W5265)
											      V5082)
											     (shen/if
											      (shen/cons?
											       W5267)
											      (shen/let
											       W5268
											       (shen/hd
												W5267)
											       (shen/let
												W5269
												(shen/shen.lazyderef
												 (nthcdr
												  1
												  W5267)
												 V5082)
												(shen/if
												 (shen/cons?
												  W5269)
												 (shen/let
												  W5270
												  (shen/hd
												   W5269)
												  (shen/let
												   W5271
												   (shen/shen.lazyderef
												    (nthcdr
												     1
												     W5269)
												    V5082)
												   (shen/if
												    (shen/internal/predicate->shen
												     (null
												      W5271))
												    (shen/do
												     (shen/shen.incinfs)
												     (shen/shen.cut
												      V5082
												      V5083
												      W5086
												      (shen/freeze
												       (shen/is!
													(shen/shen.rectify-type
													 (shen/shen.deref
													  W5270
													  V5082))
													V5080
													V5082
													V5083
													W5086
													(shen/freeze
													 (shen/shen.system-S-h
													  W5268
													  V5080
													  V5081
													  V5082
													  V5083
													  W5086
													  V5085))))))
												    'false)))
												 'false)))
											      'false))
											    'false))
											  'false))
											'false)
										       (shen/if
											(shen/=
											 W5264
											 'false)
											(shen/let
											 W5272
											 (shen/if
											  (shen/shen.unlocked?
											   V5083)
											  (shen/let
											   W5273
											   (shen/shen.lazyderef
											    V5079
											    V5082)
											   (shen/if
											    (shen/cons?
											     W5273)
											    (shen/let
											     W5274
											     (shen/shen.lazyderef
											      (shen/hd
											       W5273)
											      V5082)
											     (shen/if
											      (shen/=
											       W5274
											       'shen.input-h+)
											      (shen/let
											       W5275
											       (shen/shen.lazyderef
												(nthcdr
												 1
												 W5273)
												V5082)
											       (shen/if
												(shen/cons?
												 W5275)
												(shen/let
												 W5276
												 (shen/hd
												  W5275)
												 (shen/let
												  W5277
												  (shen/shen.lazyderef
												   (nthcdr
												    1
												    W5275)
												   V5082)
												  (shen/if
												   (shen/cons?
												    W5277)
												   (shen/let
												    W5278
												    (shen/hd
												     W5277)
												    (shen/let
												     W5279
												     (shen/shen.lazyderef
												      (nthcdr
												       1
												       W5277)
												      V5082)
												     (shen/if
												      (shen/internal/predicate->shen
												       (null
													W5279))
												      (shen/do
												       (shen/shen.incinfs)
												       (shen/is
													V5080
													(shen/shen.rectify-type
													 (shen/shen.rdecons
													  (shen/shen.deref
													   W5276
													   V5082)))
													V5082
													V5083
													W5086
													(shen/freeze
													 (shen/shen.system-S-h
													  W5278
													  (list
													   'stream
													   'in)
													  V5081
													  V5082
													  V5083
													  W5086
													  V5085))))
												      'false)))
												   'false)))
												'false))
											      'false))
											    'false))
											  'false)
											 (shen/if
											  (shen/=
											   W5272
											   'false)
											  (shen/let
											   W5280
											   (shen/if
											    (shen/shen.unlocked?
											     V5083)
											    (shen/let
											     W5281
											     (shen/shen.lazyderef
											      V5079
											      V5082)
											     (shen/if
											      (shen/cons?
											       W5281)
											      (shen/let
											       W5282
											       (shen/shen.lazyderef
												(shen/hd
												 W5281)
												V5082)
											       (shen/if
												(shen/=
												 W5282
												 'set)
												(shen/let
												 W5283
												 (shen/shen.lazyderef
												  (nthcdr
												   1
												   W5281)
												  V5082)
												 (shen/if
												  (shen/cons?
												   W5283)
												  (shen/let
												   W5284
												   (shen/hd
												    W5283)
												   (shen/let
												    W5285
												    (shen/shen.lazyderef
												     (nthcdr
												      1
												      W5283)
												     V5082)
												    (shen/if
												     (shen/cons?
												      W5285)
												     (shen/let
												      W5286
												      (shen/hd
												       W5285)
												      (shen/let
												       W5287
												       (shen/shen.lazyderef
													(nthcdr
													 1
													 W5285)
													V5082)
												       (shen/if
													(shen/internal/predicate->shen
													 (null
													  W5287))
													(shen/do
													 (shen/shen.incinfs)
													 (shen/shen.system-S-h
													  W5284
													  'symbol
													  V5081
													  V5082
													  V5083
													  W5086
													  (shen/freeze
													   (shen/shen.system-S-h
													    (list
													     'value
													     W5284)
													    V5080
													    V5081
													    V5082
													    V5083
													    W5086
													    (shen/freeze
													     (shen/shen.system-S-h
													      W5286
													      V5080
													      V5081
													      V5082
													      V5083
													      W5086
													      V5085))))))
													'false)))
												     'false)))
												  'false))
												'false))
											      'false))
											    'false)
											   (shen/if
											    (shen/=
											     W5280
											     'false)
											    (shen/let
											     W5288
											     (shen/if
											      (shen/shen.unlocked?
											       V5083)
											      (shen/let
											       W5289
											       (shen/shen.newpv
												V5082)
											       (shen/shen.gc
												V5082
												(shen/do
												 (shen/shen.incinfs)
												 (shen/shen.l-rules
												  V5081
												  W5289
												  'false
												  V5082
												  V5083
												  W5086
												  (shen/freeze
												   (shen/shen.cut
												    V5082
												    V5083
												    W5086
												    (shen/freeze
												     (shen/shen.system-S-h
												      V5079
												      V5080
												      W5289
												      V5082
												      V5083
												      W5086
												      V5085))))))))
											      'false)
											     (shen/if
											      (shen/=
											       W5288
											       'false)
											      (shen/let
											       W5290
											       (shen/if
												(shen/shen.unlocked?
												 V5083)
												(shen/do
												 (shen/shen.incinfs)
												 (shen/shen.search-user-datatypes
												  (list
												   V5079
												   (shen/intern
												    ":")
												   V5080)
												  V5081
												  (shen/value
												   'shen.*datatypes*)
												  V5082
												  V5083
												  W5086
												  V5085))
												'false)
											       (shen/if
												(shen/=
												 W5290
												 'false)
												(shen/shen.unlock
												 V5083
												 W5086)
												W5290))
											      W5288))
											    W5280))
											  W5272))
											W5264))
										      W5243))
										    W5230))
										  W5200))
										W5190))
									      W5169))
									    W5141))
									  W5120))
									W5113))
								      W5106))
								    W5100))
								  W5094))
								W5090))
						     W5089))
					  W5088))
			       W5087))))

(defun shen/shen.rdecons (V5291)
  (ignore V5291)
  (shen/cond
   ((shen/and (shen/cons? V5291)
	      (shen/and (shen/= 'cons (shen/hd V5291))
			(shen/and (shen/cons? (nthcdr 1 V5291))
				  (shen/and
				   (shen/cons? (nthcdr 2 V5291))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V5291)))))))
    (append (list (shen/shen.rdecons (shen/hd (nthcdr 1 V5291))))
	    (shen/shen.rdecons (shen/hd (nthcdr 2 V5291)))))
   ((shen/cons? V5291)
    (append (list (shen/shen.rdecons (shen/hd V5291)))
	    (shen/shen.rdecons (nthcdr 1 V5291))))
   (shen/true V5291)))

(defun shen/shen.primitive (V5292 V5293 V5294 V5295 V5296 V5297)
  (ignore V5292 V5293 V5294 V5295 V5296 V5297)
  (shen/let W5298
	    (shen/if (shen/shen.unlocked? V5295)
		     (shen/let W5299 (shen/shen.lazyderef V5293 V5294)
			       (shen/let W5300
					 (shen/freeze
					  (shen/do (shen/shen.incinfs)
						   (shen/when
						    (shen/number?
						     (shen/shen.lazyderef
						      V5292 V5294))
						    V5294 V5295 V5296
						    V5297)))
					 (shen/if
					  (shen/= W5299 'number)
					  (shen/thaw W5300)
					  (shen/if
					   (shen/shen.pvar? W5299)
					   (shen/shen.bind! W5299
							    'number
							    V5294
							    W5300)
					   'false))))
		     'false)
	    (shen/if (shen/= W5298 'false)
		     (shen/let W5301
			       (shen/if (shen/shen.unlocked? V5295)
					(shen/let W5302
						  (shen/shen.lazyderef
						   V5293 V5294)
						  (shen/let W5303
							    (shen/freeze
							     (shen/do
							      (shen/shen.incinfs)
							      (shen/when
							       (shen/boolean?
								(shen/shen.lazyderef
								 V5292
								 V5294))
							       V5294
							       V5295
							       V5296
							       V5297)))
							    (shen/if
							     (shen/=
							      W5302
							      'boolean)
							     (shen/thaw
							      W5303)
							     (shen/if
							      (shen/shen.pvar?
							       W5302)
							      (shen/shen.bind!
							       W5302
							       'boolean
							       V5294
							       W5303)
							      'false))))
					'false)
			       (shen/if (shen/= W5301 'false)
					(shen/let W5304
						  (shen/if
						   (shen/shen.unlocked?
						    V5295)
						   (shen/let W5305
							     (shen/shen.lazyderef
							      V5293
							      V5294)
							     (shen/let
							      W5306
							      (shen/freeze
							       (shen/do
								(shen/shen.incinfs)
								(shen/when
								 (shen/string?
								  (shen/shen.lazyderef
								   V5292
								   V5294))
								 V5294
								 V5295
								 V5296
								 V5297)))
							      (shen/if
							       (shen/=
								W5305
								'string)
							       (shen/thaw
								W5306)
							       (shen/if
								(shen/shen.pvar?
								 W5305)
								(shen/shen.bind!
								 W5305
								 'string
								 V5294
								 W5306)
								'false))))
						   'false)
						  (shen/if
						   (shen/= W5304
							   'false)
						   (shen/let W5307
							     (shen/if
							      (shen/shen.unlocked?
							       V5295)
							      (shen/let
							       W5308
							       (shen/shen.lazyderef
								V5293
								V5294)
							       (shen/let
								W5309
								(shen/freeze
								 (shen/do
								  (shen/shen.incinfs)
								  (shen/when
								   (shen/symbol?
								    (shen/shen.lazyderef
								     V5292
								     V5294))
								   V5294
								   V5295
								   V5296
								   V5297)))
								(shen/if
								 (shen/=
								  W5308
								  'symbol)
								 (shen/thaw
								  W5309)
								 (shen/if
								  (shen/shen.pvar?
								   W5308)
								  (shen/shen.bind!
								   W5308
								   'symbol
								   V5294
								   W5309)
								  'false))))
							      'false)
							     (shen/if
							      (shen/=
							       W5307
							       'false)
							      (shen/if
							       (shen/shen.unlocked?
								V5295)
							       (shen/let
								W5310
								(shen/shen.lazyderef
								 V5292
								 V5294)
								(shen/if
								 (shen/internal/predicate->shen
								  (null
								   W5310))
								 (shen/let
								  W5311
								  (shen/shen.lazyderef
								   V5293
								   V5294)
								  (shen/let
								   W5312
								   (shen/lambda
								    Z5313
								    (shen/do
								     (shen/shen.incinfs)
								     (shen/thaw
								      V5297)))
								   (shen/if
								    (shen/cons?
								     W5311)
								    (shen/let
								     W5314
								     (shen/shen.lazyderef
								      (shen/hd
								       W5311)
								      V5294)
								     (shen/let
								      W5315
								      (shen/freeze
								       (shen/let
									W5316
									(shen/shen.lazyderef
									 (nthcdr
									  1
									  W5311)
									 V5294)
									(shen/let
									 W5317
									 (shen/lambda
									  Z5318
									  (shen/internal/apply-higher-order-function
									   W5312
									   (list
									    Z5318)))
									 (shen/if
									  (shen/cons?
									   W5316)
									  (shen/let
									   W5319
									   (shen/hd
									    W5316)
									   (shen/let
									    W5320
									    (shen/shen.lazyderef
									     (nthcdr
									      1
									      W5316)
									     V5294)
									    (shen/let
									     W5321
									     (shen/freeze
									      (shen/internal/apply-higher-order-function
									       W5317
									       (list
										W5319)))
									     (shen/if
									      (shen/internal/predicate->shen
									       (null
										W5320))
									      (shen/thaw
									       W5321)
									      (shen/if
									       (shen/shen.pvar?
										W5320)
									       (shen/shen.bind!
										W5320
										nil
										V5294
										W5321)
									       'false)))))
									  (shen/if
									   (shen/shen.pvar?
									    W5316)
									   (shen/let
									    W5322
									    (shen/shen.newpv
									     V5294)
									    (shen/shen.gc
									     V5294
									     (shen/shen.bind!
									      W5316
									      (list
									       W5322)
									      V5294
									      (shen/freeze
									       (shen/internal/apply-higher-order-function
										W5317
										(list
										 W5322))))))
									   'false)))))
								      (shen/if
								       (shen/=
									W5314
									'list)
								       (shen/thaw
									W5315)
								       (shen/if
									(shen/shen.pvar?
									 W5314)
									(shen/shen.bind!
									 W5314
									 'list
									 V5294
									 W5315)
									'false))))
								    (shen/if
								     (shen/shen.pvar?
								      W5311)
								     (shen/let
								      W5323
								      (shen/shen.newpv
								       V5294)
								      (shen/shen.gc
								       V5294
								       (shen/shen.bind!
									W5311
									(list
									 'list
									 W5323)
									V5294
									(shen/freeze
									 (shen/internal/apply-higher-order-function
									  W5312
									  (list
									   W5323))))))
								     'false))))
								 'false))
							       'false)
							      W5307))
						   W5304))
					W5301))
		     W5298)))

(defun shen/shen.by-hypothesis
    (V5324 V5325 V5326 V5327 V5328 V5329 V5330)
  (ignore V5324 V5325 V5326 V5327 V5328 V5329 V5330)
  (shen/if
   (shen/internal/predicate->shen
    (null (shen/shen.lazyderef V5326 V5327)))
   'false
   (shen/shen.by-hypothesis-h (shen/shen.deref V5324 V5327) V5325
			      V5326 V5327 V5328 V5329 V5330)))

(defun shen/shen.by-hypothesis-h
    (V5331 V5332 V5333 V5334 V5335 V5336 V5337)
  (ignore V5331 V5332 V5333 V5334 V5335 V5336 V5337)
  (cl-flet
      ((tail-trampoline (V5331 V5332 V5333 V5334 V5335 V5336 V5337)
	 (ignore V5331 V5332 V5333 V5334 V5335 V5336 V5337)
	 (shen/let W5338
		   (shen/if (shen/shen.unlocked? V5335)
			    (shen/let W5339
				      (shen/shen.lazyderef V5333 V5334)
				      (shen/if (shen/cons? W5339)
					       (shen/let W5340
							 (shen/shen.lazyderef
							  (shen/hd
							   W5339)
							  V5334)
							 (shen/if
							  (shen/cons?
							   W5340)
							  (shen/let
							   W5341
							   (shen/hd
							    W5340)
							   (shen/let
							    W5342
							    (shen/shen.lazyderef
							     (nthcdr 1
								     W5340)
							     V5334)
							    (shen/if
							     (shen/cons?
							      W5342)
							     (shen/let
							      W5343
							      (shen/hd
							       W5342)
							      (shen/let
							       W5344
							       (shen/shen.lazyderef
								(nthcdr
								 1
								 W5342)
								V5334)
							       (shen/if
								(shen/cons?
								 W5344)
								(shen/let
								 W5345
								 (shen/hd
								  W5344)
								 (shen/let
								  W5346
								  (shen/shen.lazyderef
								   (nthcdr
								    1
								    W5344)
								   V5334)
								  (shen/if
								   (shen/internal/predicate->shen
								    (null
								     W5346))
								   (shen/do
								    (shen/shen.incinfs)
								    (shen/when
								     (shen/=
								      (shen/shen.deref
								       W5343
								       V5334)
								      (shen/intern
								       ":"))
								     V5334
								     V5335
								     V5336
								     (shen/freeze
								      (shen/when
								       (shen/=
									V5331
									(shen/shen.deref
									 W5341
									 V5334))
								       V5334
								       V5335
								       V5336
								       (shen/freeze
									(shen/is!
									 V5332
									 W5345
									 V5334
									 V5335
									 V5336
									 V5337))))))
								   'false)))
								'false)))
							     'false)))
							  'false))
					       'false))
			    'false)
		   (shen/if (shen/= W5338 'false)
			    (shen/if (shen/shen.unlocked? V5335)
				     (shen/let W5347
					       (shen/shen.lazyderef
						V5333 V5334)
					       (shen/if
						(shen/cons? W5347)
						(shen/let W5348
							  (nthcdr 1
								  W5347)
							  (shen/do
							   (shen/shen.incinfs)
							   (vector
							    (list
							     V5331
							     V5332
							     W5348
							     V5334
							     V5335
							     V5336
							     V5337))))
						'false))
				     'false)
			    W5338))))
    (let
	((result
	  (funcall #'tail-trampoline V5331 V5332 V5333 V5334 V5335
		   V5336 V5337)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.lookupsig (V5349 V5350 V5351 V5352 V5353 V5354)
  (ignore V5349 V5350 V5351 V5352 V5353 V5354)
  (shen/if (shen/shen.unlocked? V5352)
	   (shen/do (shen/shen.incinfs)
		    (shen/shen.sigf
		     (shen/assoc V5349 (shen/value 'shen.*sigf*))
		     V5350 V5351 V5352 V5353 V5354))
	   'false))

(defun shen/shen.sigf (V5369 V5370 V5371 V5372 V5373 V5374)
  (ignore V5369 V5370 V5371 V5372 V5373 V5374)
  (shen/cond
   ((shen/cons? V5369)
    (shen/internal/apply-function-expression
     (shen/internal/apply-function-expression
      (shen/internal/apply-function-expression
       (shen/internal/apply-function-expression
	(shen/internal/apply-function-expression (nthcdr 1 V5369)
						 (list V5370))
	(list V5371))
       (list V5372))
      (list V5373))
     (list V5374)))
   (shen/true 'false)))

(defun shen/shen.freshterm (V5375)
  (ignore V5375)
  (shen/let W5376 (shen/absvector 3)
	    (shen/let W5377
		      (shen/address-> W5376 0 'shen.print-freshterm)
		      (shen/let W5378 (shen/address-> W5377 1 V5375)
				(shen/let W5379
					  (shen/address-> W5378 2
							  (shen/set
							   'shen.*gensym*
							   (1+
							    (shen/value
							     'shen.*gensym*))))
					  W5379)))))

(defun shen/shen.print-freshterm (V5380)
  (ignore V5380)
  (shen/cn "&&" (shen/shen.app (shen/<-address V5380 1) "" 'shen.a)))

(defun shen/shen.search-user-datatypes
    (V5381 V5382 V5383 V5384 V5385 V5386 V5387)
  (ignore V5381 V5382 V5383 V5384 V5385 V5386 V5387)
  (shen/if
   (shen/internal/predicate->shen
    (null (shen/shen.lazyderef V5383 V5384)))
   'false
   (shen/shen.search-user-datatypes-h (shen/shen.deref V5381 V5384)
				      (shen/shen.deref V5382 V5384)
				      V5383 V5384 V5385 V5386 V5387)))

(defun shen/shen.search-user-datatypes-h
    (V5388 V5389 V5390 V5391 V5392 V5393 V5394)
  (ignore V5388 V5389 V5390 V5391 V5392 V5393 V5394)
  (cl-flet
      ((tail-trampoline (V5388 V5389 V5390 V5391 V5392 V5393 V5394)
	 (ignore V5388 V5389 V5390 V5391 V5392 V5393 V5394)
	 (shen/let W5395
		   (shen/if (shen/shen.unlocked? V5392)
			    (shen/let W5396
				      (shen/shen.lazyderef V5390 V5391)
				      (shen/if (shen/cons? W5396)
					       (shen/let W5397
							 (shen/shen.lazyderef
							  (shen/hd
							   W5396)
							  V5391)
							 (shen/if
							  (shen/cons?
							   W5397)
							  (shen/let
							   W5398
							   (nthcdr 1
								   W5397)
							   (shen/do
							    (shen/shen.incinfs)
							    (shen/call
							     (shen/internal/apply-function-expression
							      (shen/internal/apply-function-expression
							       (shen/shen.deref
								W5398
								V5391)
							       (list
								V5388))
							      (list
							       V5389))
							     V5391
							     V5392
							     V5393
							     V5394)))
							  'false))
					       'false))
			    'false)
		   (shen/if (shen/= W5395 'false)
			    (shen/if (shen/shen.unlocked? V5392)
				     (shen/let W5399
					       (shen/shen.lazyderef
						V5390 V5391)
					       (shen/if
						(shen/cons? W5399)
						(shen/let W5400
							  (nthcdr 1
								  W5399)
							  (shen/do
							   (shen/shen.incinfs)
							   (vector
							    (list
							     V5388
							     V5389
							     W5400
							     V5391
							     V5392
							     V5393
							     V5394))))
						'false))
				     'false)
			    W5395))))
    (let
	((result
	  (funcall #'tail-trampoline V5388 V5389 V5390 V5391 V5392
		   V5393 V5394)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.l-rules (V5401 V5402 V5403 V5404 V5405 V5406 V5407)
  (ignore V5401 V5402 V5403 V5404 V5405 V5406 V5407)
  (shen/let W5408 (1+ V5406)
	    (shen/let W5409
		      (shen/if (shen/shen.unlocked? V5405)
			       (shen/let W5410
					 (shen/shen.lazyderef V5401
							      V5404)
					 (shen/if
					  (shen/internal/predicate->shen
					   (null W5410))
					  (shen/let W5411
						    (shen/shen.lazyderef
						     V5403 V5404)
						    (shen/if
						     (shen/= W5411
							     'true)
						     (shen/do
						      (shen/shen.incinfs)
						      (shen/shen.cut
						       V5404 V5405
						       W5408
						       (shen/freeze
							(shen/bind
							 V5402 nil
							 V5404 V5405
							 W5408 V5407))))
						     'false))
					  'false))
			       'false)
		      (shen/if (shen/= W5409 'false)
			       (shen/let W5412
					 (shen/if
					  (shen/shen.unlocked? V5405)
					  (shen/let W5413
						    (shen/shen.lazyderef
						     V5401 V5404)
						    (shen/if
						     (shen/cons? W5413)
						     (shen/let W5414
							       (shen/shen.lazyderef
								(shen/hd
								 W5413)
								V5404)
							       (shen/if
								(shen/cons?
								 W5414)
								(shen/let
								 W5415
								 (shen/shen.lazyderef
								  (shen/hd
								   W5414)
								  V5404)
								 (shen/if
								  (shen/cons?
								   W5415)
								  (shen/let
								   W5416
								   (shen/shen.lazyderef
								    (shen/hd
								     W5415)
								    V5404)
								   (shen/if
								    (shen/=
								     W5416
								     'cons)
								    (shen/let
								     W5417
								     (shen/shen.lazyderef
								      (nthcdr
								       1
								       W5415)
								      V5404)
								     (shen/if
								      (shen/cons?
								       W5417)
								      (shen/let
								       W5418
								       (shen/hd
									W5417)
								       (shen/let
									W5419
									(shen/shen.lazyderef
									 (nthcdr
									  1
									  W5417)
									 V5404)
									(shen/if
									 (shen/cons?
									  W5419)
									 (shen/let
									  W5420
									  (shen/hd
									   W5419)
									  (shen/let
									   W5421
									   (shen/shen.lazyderef
									    (nthcdr
									     1
									     W5419)
									    V5404)
									   (shen/if
									    (shen/internal/predicate->shen
									     (null
									      W5421))
									    (shen/let
									     W5422
									     (shen/shen.lazyderef
									      (nthcdr
									       1
									       W5414)
									      V5404)
									     (shen/if
									      (shen/cons?
									       W5422)
									      (shen/let
									       W5423
									       (shen/hd
										W5422)
									       (shen/let
										W5424
										(shen/shen.lazyderef
										 (nthcdr
										  1
										  W5422)
										 V5404)
										(shen/if
										 (shen/cons?
										  W5424)
										 (shen/let
										  W5425
										  (shen/shen.lazyderef
										   (shen/hd
										    W5424)
										   V5404)
										  (shen/if
										   (shen/cons?
										    W5425)
										   (shen/let
										    W5426
										    (shen/shen.lazyderef
										     (shen/hd
										      W5425)
										     V5404)
										    (shen/if
										     (shen/=
										      W5426
										      'list)
										     (shen/let
										      W5427
										      (shen/shen.lazyderef
										       (nthcdr
											1
											W5425)
										       V5404)
										      (shen/if
										       (shen/cons?
											W5427)
										       (shen/let
											W5428
											(shen/hd
											 W5427)
											(shen/let
											 W5429
											 (shen/shen.lazyderef
											  (nthcdr
											   1
											   W5427)
											  V5404)
											 (shen/if
											  (shen/internal/predicate->shen
											   (null
											    W5429))
											  (shen/let
											   W5430
											   (shen/shen.lazyderef
											    (nthcdr
											     1
											     W5424)
											    V5404)
											   (shen/if
											    (shen/internal/predicate->shen
											     (null
											      W5430))
											    (shen/let
											     W5431
											     (nthcdr
											      1
											      W5413)
											     (shen/do
											      (shen/shen.incinfs)
											      (shen/when
											       (shen/=
												(shen/shen.deref
												 W5423
												 V5404)
												(shen/intern
												 ":"))
											       V5404
											       V5405
											       W5408
											       (shen/freeze
												(shen/shen.cut
												 V5404
												 V5405
												 W5408
												 (shen/freeze
												  (shen/shen.l-rules
												   (append
												    (list
												     (list
												      W5418
												      W5423
												      W5428)
												     (list
												      W5420
												      W5423
												      (list
												       'list
												       W5428)))
												    W5431)
												   V5402
												   'true
												   V5404
												   V5405
												   W5408
												   V5407)))))))
											    'false))
											  'false)))
										       'false))
										     'false))
										   'false))
										 'false)))
									      'false))
									    'false)))
									 'false)))
								      'false))
								    'false))
								  'false))
								'false))
						     'false))
					  'false)
					 (shen/if
					  (shen/= W5412 'false)
					  (shen/let W5432
						    (shen/if
						     (shen/shen.unlocked?
						      V5405)
						     (shen/let W5433
							       (shen/shen.lazyderef
								V5401
								V5404)
							       (shen/if
								(shen/cons?
								 W5433)
								(shen/let
								 W5434
								 (shen/shen.lazyderef
								  (shen/hd
								   W5433)
								  V5404)
								 (shen/if
								  (shen/cons?
								   W5434)
								  (shen/let
								   W5435
								   (shen/shen.lazyderef
								    (shen/hd
								     W5434)
								    V5404)
								   (shen/if
								    (shen/cons?
								     W5435)
								    (shen/let
								     W5436
								     (shen/shen.lazyderef
								      (shen/hd
								       W5435)
								      V5404)
								     (shen/if
								      (shen/=
								       W5436
								       '@p)
								      (shen/let
								       W5437
								       (shen/shen.lazyderef
									(nthcdr
									 1
									 W5435)
									V5404)
								       (shen/if
									(shen/cons?
									 W5437)
									(shen/let
									 W5438
									 (shen/hd
									  W5437)
									 (shen/let
									  W5439
									  (shen/shen.lazyderef
									   (nthcdr
									    1
									    W5437)
									   V5404)
									  (shen/if
									   (shen/cons?
									    W5439)
									   (shen/let
									    W5440
									    (shen/hd
									     W5439)
									    (shen/let
									     W5441
									     (shen/shen.lazyderef
									      (nthcdr
									       1
									       W5439)
									      V5404)
									     (shen/if
									      (shen/internal/predicate->shen
									       (null
										W5441))
									      (shen/let
									       W5442
									       (shen/shen.lazyderef
										(nthcdr
										 1
										 W5434)
										V5404)
									       (shen/if
										(shen/cons?
										 W5442)
										(shen/let
										 W5443
										 (shen/hd
										  W5442)
										 (shen/let
										  W5444
										  (shen/shen.lazyderef
										   (nthcdr
										    1
										    W5442)
										   V5404)
										  (shen/if
										   (shen/cons?
										    W5444)
										   (shen/let
										    W5445
										    (shen/shen.lazyderef
										     (shen/hd
										      W5444)
										     V5404)
										    (shen/if
										     (shen/cons?
										      W5445)
										     (shen/let
										      W5446
										      (shen/hd
										       W5445)
										      (shen/let
										       W5447
										       (shen/shen.lazyderef
											(nthcdr
											 1
											 W5445)
											V5404)
										       (shen/if
											(shen/cons?
											 W5447)
											(shen/let
											 W5448
											 (shen/shen.lazyderef
											  (shen/hd
											   W5447)
											  V5404)
											 (shen/if
											  (shen/=
											   W5448
											   '*)
											  (shen/let
											   W5449
											   (shen/shen.lazyderef
											    (nthcdr
											     1
											     W5447)
											    V5404)
											   (shen/if
											    (shen/cons?
											     W5449)
											    (shen/let
											     W5450
											     (shen/hd
											      W5449)
											     (shen/let
											      W5451
											      (shen/shen.lazyderef
											       (nthcdr
												1
												W5449)
											       V5404)
											      (shen/if
											       (shen/internal/predicate->shen
												(null
												 W5451))
											       (shen/let
												W5452
												(shen/shen.lazyderef
												 (nthcdr
												  1
												  W5444)
												 V5404)
												(shen/if
												 (shen/internal/predicate->shen
												  (null
												   W5452))
												 (shen/let
												  W5453
												  (nthcdr
												   1
												   W5433)
												  (shen/do
												   (shen/shen.incinfs)
												   (shen/when
												    (shen/=
												     (shen/shen.deref
												      W5443
												      V5404)
												     (shen/intern
												      ":"))
												    V5404
												    V5405
												    W5408
												    (shen/freeze
												     (shen/shen.cut
												      V5404
												      V5405
												      W5408
												      (shen/freeze
												       (shen/shen.l-rules
													(append
													 (list
													  (list
													   W5438
													   W5443
													   W5446)
													  (list
													   W5440
													   W5443
													   W5450))
													 W5453)
													V5402
													'true
													V5404
													V5405
													W5408
													V5407)))))))
												 'false))
											       'false)))
											    'false))
											  'false))
											'false)))
										     'false))
										   'false)))
										'false))
									      'false)))
									   'false)))
									'false))
								      'false))
								    'false))
								  'false))
								'false))
						     'false)
						    (shen/if
						     (shen/= W5432
							     'false)
						     (shen/let W5454
							       (shen/if
								(shen/shen.unlocked?
								 V5405)
								(shen/let
								 W5455
								 (shen/shen.lazyderef
								  V5401
								  V5404)
								 (shen/if
								  (shen/cons?
								   W5455)
								  (shen/let
								   W5456
								   (shen/shen.lazyderef
								    (shen/hd
								     W5455)
								    V5404)
								   (shen/if
								    (shen/cons?
								     W5456)
								    (shen/let
								     W5457
								     (shen/shen.lazyderef
								      (shen/hd
								       W5456)
								      V5404)
								     (shen/if
								      (shen/cons?
								       W5457)
								      (shen/let
								       W5458
								       (shen/shen.lazyderef
									(shen/hd
									 W5457)
									V5404)
								       (shen/if
									(shen/=
									 W5458
									 '@s)
									(shen/let
									 W5459
									 (shen/shen.lazyderef
									  (nthcdr
									   1
									   W5457)
									  V5404)
									 (shen/if
									  (shen/cons?
									   W5459)
									  (shen/let
									   W5460
									   (shen/hd
									    W5459)
									   (shen/let
									    W5461
									    (shen/shen.lazyderef
									     (nthcdr
									      1
									      W5459)
									     V5404)
									    (shen/if
									     (shen/cons?
									      W5461)
									     (shen/let
									      W5462
									      (shen/hd
									       W5461)
									      (shen/let
									       W5463
									       (shen/shen.lazyderef
										(nthcdr
										 1
										 W5461)
										V5404)
									       (shen/if
										(shen/internal/predicate->shen
										 (null
										  W5463))
										(shen/let
										 W5464
										 (shen/shen.lazyderef
										  (nthcdr
										   1
										   W5456)
										  V5404)
										 (shen/if
										  (shen/cons?
										   W5464)
										  (shen/let
										   W5465
										   (shen/hd
										    W5464)
										   (shen/let
										    W5466
										    (shen/shen.lazyderef
										     (nthcdr
										      1
										      W5464)
										     V5404)
										    (shen/if
										     (shen/cons?
										      W5466)
										     (shen/let
										      W5467
										      (shen/shen.lazyderef
										       (shen/hd
											W5466)
										       V5404)
										      (shen/if
										       (shen/=
											W5467
											'string)
										       (shen/let
											W5468
											(shen/shen.lazyderef
											 (nthcdr
											  1
											  W5466)
											 V5404)
											(shen/if
											 (shen/internal/predicate->shen
											  (null
											   W5468))
											 (shen/let
											  W5469
											  (nthcdr
											   1
											   W5455)
											  (shen/do
											   (shen/shen.incinfs)
											   (shen/when
											    (shen/=
											     (shen/shen.deref
											      W5465
											      V5404)
											     (shen/intern
											      ":"))
											    V5404
											    V5405
											    W5408
											    (shen/freeze
											     (shen/shen.cut
											      V5404
											      V5405
											      W5408
											      (shen/freeze
											       (shen/shen.l-rules
												(append
												 (list
												  (list
												   W5460
												   W5465
												   'string)
												  (list
												   W5462
												   W5465
												   'string))
												 W5469)
												V5402
												'true
												V5404
												V5405
												W5408
												V5407)))))))
											 'false))
										       'false))
										     'false)))
										  'false))
										'false)))
									     'false)))
									  'false))
									'false))
								      'false))
								    'false))
								  'false))
								'false)
							       (shen/if
								(shen/=
								 W5454
								 'false)
								(shen/let
								 W5470
								 (shen/if
								  (shen/shen.unlocked?
								   V5405)
								  (shen/let
								   W5471
								   (shen/shen.lazyderef
								    V5401
								    V5404)
								   (shen/if
								    (shen/cons?
								     W5471)
								    (shen/let
								     W5472
								     (shen/shen.lazyderef
								      (shen/hd
								       W5471)
								      V5404)
								     (shen/if
								      (shen/cons?
								       W5472)
								      (shen/let
								       W5473
								       (shen/shen.lazyderef
									(shen/hd
									 W5472)
									V5404)
								       (shen/if
									(shen/cons?
									 W5473)
									(shen/let
									 W5474
									 (shen/shen.lazyderef
									  (shen/hd
									   W5473)
									  V5404)
									 (shen/if
									  (shen/=
									   W5474
									   '@v)
									  (shen/let
									   W5475
									   (shen/shen.lazyderef
									    (nthcdr
									     1
									     W5473)
									    V5404)
									   (shen/if
									    (shen/cons?
									     W5475)
									    (shen/let
									     W5476
									     (shen/hd
									      W5475)
									     (shen/let
									      W5477
									      (shen/shen.lazyderef
									       (nthcdr
										1
										W5475)
									       V5404)
									      (shen/if
									       (shen/cons?
										W5477)
									       (shen/let
										W5478
										(shen/hd
										 W5477)
										(shen/let
										 W5479
										 (shen/shen.lazyderef
										  (nthcdr
										   1
										   W5477)
										  V5404)
										 (shen/if
										  (shen/internal/predicate->shen
										   (null
										    W5479))
										  (shen/let
										   W5480
										   (shen/shen.lazyderef
										    (nthcdr
										     1
										     W5472)
										    V5404)
										   (shen/if
										    (shen/cons?
										     W5480)
										    (shen/let
										     W5481
										     (shen/hd
										      W5480)
										     (shen/let
										      W5482
										      (shen/shen.lazyderef
										       (nthcdr
											1
											W5480)
										       V5404)
										      (shen/if
										       (shen/cons?
											W5482)
										       (shen/let
											W5483
											(shen/shen.lazyderef
											 (shen/hd
											  W5482)
											 V5404)
											(shen/if
											 (shen/cons?
											  W5483)
											 (shen/let
											  W5484
											  (shen/shen.lazyderef
											   (shen/hd
											    W5483)
											   V5404)
											  (shen/if
											   (shen/=
											    W5484
											    'vector)
											   (shen/let
											    W5485
											    (shen/shen.lazyderef
											     (nthcdr
											      1
											      W5483)
											     V5404)
											    (shen/if
											     (shen/cons?
											      W5485)
											     (shen/let
											      W5486
											      (shen/hd
											       W5485)
											      (shen/let
											       W5487
											       (shen/shen.lazyderef
												(nthcdr
												 1
												 W5485)
												V5404)
											       (shen/if
												(shen/internal/predicate->shen
												 (null
												  W5487))
												(shen/let
												 W5488
												 (shen/shen.lazyderef
												  (nthcdr
												   1
												   W5482)
												  V5404)
												 (shen/if
												  (shen/internal/predicate->shen
												   (null
												    W5488))
												  (shen/let
												   W5489
												   (nthcdr
												    1
												    W5471)
												   (shen/do
												    (shen/shen.incinfs)
												    (shen/when
												     (shen/=
												      (shen/shen.deref
												       W5481
												       V5404)
												      (shen/intern
												       ":"))
												     V5404
												     V5405
												     W5408
												     (shen/freeze
												      (shen/shen.cut
												       V5404
												       V5405
												       W5408
												       (shen/freeze
													(shen/shen.l-rules
													 (append
													  (list
													   (list
													    W5476
													    W5481
													    W5486)
													   (list
													    W5478
													    W5481
													    (list
													     'vector
													     W5486)))
													  W5489)
													 V5402
													 'true
													 V5404
													 V5405
													 W5408
													 V5407)))))))
												  'false))
												'false)))
											     'false))
											   'false))
											 'false))
										       'false)))
										    'false))
										  'false)))
									       'false)))
									    'false))
									  'false))
									'false))
								      'false))
								    'false))
								  'false)
								 (shen/if
								  (shen/=
								   W5470
								   'false)
								  (shen/let
								   W5490
								   (shen/if
								    (shen/shen.unlocked?
								     V5405)
								    (shen/let
								     W5491
								     (shen/shen.lazyderef
								      V5401
								      V5404)
								     (shen/if
								      (shen/cons?
								       W5491)
								      (shen/let
								       W5492
								       (shen/hd
									W5491)
								       (shen/let
									W5493
									(nthcdr
									 1
									 W5491)
									(shen/let
									 W5494
									 (shen/shen.lazyderef
									  V5402
									  V5404)
									 (shen/let
									  W5495
									  (shen/lambda
									   Z5496
									   (shen/lambda
									    Z5497
									    (shen/do
									     (shen/shen.incinfs)
									     (shen/bind
									      Z5496
									      W5492
									      V5404
									      V5405
									      W5408
									      (shen/freeze
									       (shen/shen.l-rules
										W5493
										Z5497
										V5403
										V5404
										V5405
										W5408
										V5407))))))
									  (shen/if
									   (shen/cons?
									    W5494)
									   (shen/let
									    W5498
									    (shen/hd
									     W5494)
									    (shen/let
									     W5499
									     (nthcdr
									      1
									      W5494)
									     (shen/internal/apply-function-expression
									      (shen/internal/apply-higher-order-function
									       W5495
									       (list
										W5498))
									      (list
									       W5499))))
									   (shen/if
									    (shen/shen.pvar?
									     W5494)
									    (shen/let
									     W5500
									     (shen/shen.newpv
									      V5404)
									     (shen/shen.gc
									      V5404
									      (shen/let
									       W5501
									       (shen/shen.newpv
										V5404)
									       (shen/shen.gc
										V5404
										(shen/shen.bind!
										 W5494
										 (append
										  (list
										   W5500)
										  W5501)
										 V5404
										 (shen/freeze
										  (shen/internal/apply-function-expression
										   (shen/internal/apply-higher-order-function
										    W5495
										    (list
										     W5500))
										   (list
										    W5501))))))))
									    'false))))))
								      'false))
								    'false)
								   (shen/if
								    (shen/=
								     W5490
								     'false)
								    (shen/shen.unlock
								     V5405
								     W5408)
								    W5490))
								  W5470))
								W5454))
						     W5432))
					  W5412))
			       W5409))))

(defun shen/shen.t* (V5502 V5503 V5504 V5505 V5506 V5507)
  (ignore V5502 V5503 V5504 V5505 V5506 V5507)
  (shen/let W5508 (1+ V5506)
	    (shen/let W5509
		      (shen/if (shen/shen.unlocked? V5505)
			       (shen/let W5510
					 (shen/shen.lazyderef V5502
							      V5504)
					 (shen/if (shen/cons? W5510)
						  (shen/let W5511
							    (shen/shen.lazyderef
							     (shen/hd
							      W5510)
							     V5504)
							    (shen/if
							     (shen/=
							      W5511
							      'define)
							     (shen/let
							      W5512
							      (shen/shen.lazyderef
							       (nthcdr
								1
								W5510)
							       V5504)
							      (shen/if
							       (shen/cons?
								W5512)
							       (shen/let
								W5513
								(shen/hd
								 W5512)
								(shen/let
								 W5514
								 (nthcdr
								  1
								  W5512)
								 (shen/let
								  W5515
								  (shen/shen.newpv
								   V5504)
								  (shen/shen.gc
								   V5504
								   (shen/let
								    W5516
								    (shen/shen.newpv
								     V5504)
								    (shen/shen.gc
								     V5504
								     (shen/let
								      W5517
								      (shen/shen.newpv
								       V5504)
								      (shen/shen.gc
								       V5504
								       (shen/let
									W5518
									(shen/shen.newpv
									 V5504)
									(shen/shen.gc
									 V5504
									 (shen/do
									  (shen/shen.incinfs)
									  (shen/shen.cut
									   V5504
									   V5505
									   W5508
									   (shen/freeze
									    (shen/bind
									     W5515
									     (shen/shen.sigxrules
									      (append
									       (list
										W5513)
									       W5514))
									     V5504
									     V5505
									     W5508
									     (shen/freeze
									      (shen/bind
									       W5518
									       (shen/fst
										(shen/shen.lazyderef
										 W5515
										 V5504))
									       V5504
									       V5505
									       W5508
									       (shen/freeze
										(shen/bind
										 W5516
										 (shen/snd
										  (shen/shen.lazyderef
										   W5515
										   V5504))
										 V5504
										 V5505
										 W5508
										 (shen/freeze
										  (shen/bind
										   W5517
										   (shen/shen.freshen-sig
										    (shen/shen.deref
										     W5518
										     V5504))
										   V5504
										   V5505
										   W5508
										   (shen/freeze
										    (shen/shen.t*-rules
										     W5513
										     W5516
										     W5517
										     1
										     V5504
										     V5505
										     W5508
										     (shen/freeze
										      (shen/is
										       W5518
										       V5503
										       V5504
										       V5505
										       W5508
										       V5507))))))))))))))))))))))))
							       'false))
							     'false))
						  'false))
			       'false)
		      (shen/if (shen/= W5509 'false)
			       (shen/shen.unlock V5505 W5508) W5509))))

(defun shen/shen.sigxrules/original (V5519)
  (ignore V5519)
  (shen/compile (shen/lambda Z5520 (shen/shen.<sig*rules> Z5520))
		V5519))

(defun shen/shen.sigxrules (V5521)
  (ignore V5521)
  (shen/let W5522 (shen/shen.sigxrules/original V5521)
	    (shen/@p (shen/fst W5522)
		     (shen/map
		      (shen/lambda Z5523
				   (shen/shen.unmark-rule-custom-patterns
				    Z5523))
		      (shen/snd W5522)))))

(defun shen/shen.unmark-rule-custom-patterns (V5524)
  (ignore V5524)
  (shen/cond
   ((shen/tuple? V5524)
    (shen/@p
     (shen/map
      (shen/lambda Z5525 (shen/shen.unmark-custom-pattern Z5525))
      (shen/fst V5524))
     (shen/snd V5524)))
   (shen/true (shen/shen.f-error 'shen.unmark-rule-custom-patterns))))

(defun shen/shen.unmark-custom-pattern (V5526)
  (ignore V5526)
  (cl-flet
      ((tail-trampoline (V5526) (ignore V5526)
	 (shen/cond
	  ((shen/and (shen/cons? V5526)
		     (shen/and (shen/= '@p (shen/hd V5526))
			       (shen/and (shen/cons? (nthcdr 1 V5526))
					 (shen/and
					  (shen/= 'shen.custom-pattern
						  (shen/hd
						   (nthcdr 1 V5526)))
					  (shen/and
					   (shen/cons?
					    (nthcdr 2 V5526))
					   (shen/internal/predicate->shen
					    (null (nthcdr 3 V5526))))))))
	   (vector (list (shen/shen.curry (shen/hd (nthcdr 2 V5526))))))
	  ((shen/cons? V5526)
	   (append
	    (list (shen/shen.unmark-custom-pattern (shen/hd V5526)))
	    (shen/shen.unmark-custom-pattern (nthcdr 1 V5526))))
	  (shen/true V5526))))
    (let ((result (funcall #'tail-trampoline V5526)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.<sig*rules> (V5527)
  (ignore V5527)
  (shen/let W5528
	    (shen/if (shen/cons? V5527)
		     (shen/let W5529 (shen/tail V5527)
			       (shen/if (shen/shen.hds=? W5529 '{)
					(shen/let W5530
						  (shen/tail W5529)
						  (shen/let W5531
							    (shen/shen.<signature>
							     W5530)
							    (shen/if
							     (shen/shen.parse-failure?
							      W5531)
							     (shen/shen.parse-failure)
							     (shen/let
							      W5532
							      (shen/shen.<-out
							       W5531)
							      (shen/let
							       W5533
							       (shen/shen.in->
								W5531)
							       (shen/if
								(shen/shen.hds=?
								 W5533
								 '})
								(shen/let
								 W5534
								 (shen/tail
								  W5533)
								 (shen/let
								  W5535
								  (shen/shen.<rules*>
								   W5534)
								  (shen/if
								   (shen/shen.parse-failure?
								    W5535)
								   (shen/shen.parse-failure)
								   (shen/let
								    W5536
								    (shen/shen.<-out
								     W5535)
								    (shen/let
								     W5537
								     (shen/shen.in->
								      W5535)
								     (shen/shen.comb
								      W5537
								      (shen/let
								       W5538
								       (shen/shen.rectify-type
									W5532)
								       (shen/@p
									W5538
									W5536))))))))
								(shen/shen.parse-failure)))))))
					(shen/shen.parse-failure)))
		     (shen/shen.parse-failure))
	    (shen/if (shen/shen.parse-failure? W5528)
		     (shen/shen.parse-failure) W5528)))

(defun shen/shen.freshen-sig (V5539)
  (ignore V5539)
  (shen/let W5540 (shen/shen.extract-vars V5539)
	    (shen/let W5541
		      (shen/map
		       (shen/lambda Z5542
				    (append (list Z5542)
					    (shen/shen.freshterm
					     (shen/concat '& Z5542))))
		       W5540)
		      (shen/shen.freshen-type W5541 V5539))))

(defun shen/shen.freshen-type (V5543 V5544)
  (ignore V5543 V5544)
  (cl-flet
      ((tail-trampoline (V5543 V5544) (ignore V5543 V5544)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V5543)) V5544)
	  ((shen/and (shen/cons? V5543) (shen/cons? (shen/hd V5543)))
	   (vector
	    (list (nthcdr 1 V5543)
		  (shen/subst (nthcdr 1 (shen/hd V5543))
			      (shen/hd (shen/hd V5543)) V5544))))
	  (shen/true (shen/shen.f-error 'shen.freshen-type)))))
    (let ((result (funcall #'tail-trampoline V5543 V5544)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.<rules*> (V5545)
  (ignore V5545)
  (shen/let W5546
	    (shen/let W5547 (shen/shen.<rule*> V5545)
		      (shen/if (shen/shen.parse-failure? W5547)
			       (shen/shen.parse-failure)
			       (shen/let W5548 (shen/shen.<-out W5547)
					 (shen/let W5549
						   (shen/shen.in->
						    W5547)
						   (shen/let W5550
							     (shen/shen.<rules*>
							      W5549)
							     (shen/if
							      (shen/shen.parse-failure?
							       W5550)
							      (shen/shen.parse-failure)
							      (shen/let
							       W5551
							       (shen/shen.<-out
								W5550)
							       (shen/let
								W5552
								(shen/shen.in->
								 W5550)
								(shen/shen.comb
								 W5552
								 (append
								  (list
								   W5548)
								  W5551))))))))))
	    (shen/if (shen/shen.parse-failure? W5546)
		     (shen/let W5553
			       (shen/let W5554
					 (shen/shen.<rule*> V5545)
					 (shen/if
					  (shen/shen.parse-failure?
					   W5554)
					  (shen/shen.parse-failure)
					  (shen/let W5555
						    (shen/shen.<-out
						     W5554)
						    (shen/let W5556
							      (shen/shen.in->
							       W5554)
							      (shen/shen.comb
							       W5556
							       (list
								W5555))))))
			       (shen/if
				(shen/shen.parse-failure? W5553)
				(shen/shen.parse-failure) W5553))
		     W5546)))

(defun shen/shen.<rule*> (V5557)
  (ignore V5557)
  (shen/let W5558
	    (shen/let W5559 (shen/shen.<patterns> V5557)
		      (shen/if (shen/shen.parse-failure? W5559)
			       (shen/shen.parse-failure)
			       (shen/let W5560 (shen/shen.<-out W5559)
					 (shen/let W5561
						   (shen/shen.in->
						    W5559)
						   (shen/if
						    (shen/shen.hds=?
						     W5561 '->)
						    (shen/let W5562
							      (shen/tail
							       W5561)
							      (shen/if
							       (shen/cons?
								W5562)
							       (shen/let
								W5563
								(shen/head
								 W5562)
								(shen/let
								 W5564
								 (shen/tail
								  W5562)
								 (shen/if
								  (shen/shen.hds=?
								   W5564
								   'where)
								  (shen/let
								   W5565
								   (shen/tail
								    W5564)
								   (shen/if
								    (shen/cons?
								     W5565)
								    (shen/let
								     W5566
								     (shen/head
								      W5565)
								     (shen/let
								      W5567
								      (shen/tail
								       W5565)
								      (shen/shen.comb
								       W5567
								       (shen/@p
									W5560
									(list
									 'where
									 W5566
									 W5563)))))
								    (shen/shen.parse-failure)))
								  (shen/shen.parse-failure))))
							       (shen/shen.parse-failure)))
						    (shen/shen.parse-failure))))))
	    (shen/if (shen/shen.parse-failure? W5558)
		     (shen/let W5568
			       (shen/let W5569
					 (shen/shen.<patterns> V5557)
					 (shen/if
					  (shen/shen.parse-failure?
					   W5569)
					  (shen/shen.parse-failure)
					  (shen/let W5570
						    (shen/shen.<-out
						     W5569)
						    (shen/let W5571
							      (shen/shen.in->
							       W5569)
							      (shen/if
							       (shen/shen.hds=?
								W5571
								'<-)
							       (shen/let
								W5572
								(shen/tail
								 W5571)
								(shen/if
								 (shen/cons?
								  W5572)
								 (shen/let
								  W5573
								  (shen/head
								   W5572)
								  (shen/let
								   W5574
								   (shen/tail
								    W5572)
								   (shen/if
								    (shen/shen.hds=?
								     W5574
								     'where)
								    (shen/let
								     W5575
								     (shen/tail
								      W5574)
								     (shen/if
								      (shen/cons?
								       W5575)
								      (shen/let
								       W5576
								       (shen/head
									W5575)
								       (shen/let
									W5577
									(shen/tail
									 W5575)
									(shen/shen.comb
									 W5577
									 (shen/@p
									  W5570
									  (shen/shen.correct
									   (list
									    'where
									    W5576
									    W5573))))))
								      (shen/shen.parse-failure)))
								    (shen/shen.parse-failure))))
								 (shen/shen.parse-failure)))
							       (shen/shen.parse-failure))))))
			       (shen/if
				(shen/shen.parse-failure? W5568)
				(shen/let W5578
					  (shen/let W5579
						    (shen/shen.<patterns>
						     V5557)
						    (shen/if
						     (shen/shen.parse-failure?
						      W5579)
						     (shen/shen.parse-failure)
						     (shen/let W5580
							       (shen/shen.<-out
								W5579)
							       (shen/let
								W5581
								(shen/shen.in->
								 W5579)
								(shen/if
								 (shen/shen.hds=?
								  W5581
								  '<-)
								 (shen/let
								  W5582
								  (shen/tail
								   W5581)
								  (shen/if
								   (shen/cons?
								    W5582)
								   (shen/let
								    W5583
								    (shen/head
								     W5582)
								    (shen/let
								     W5584
								     (shen/tail
								      W5582)
								     (shen/shen.comb
								      W5584
								      (shen/@p
								       W5580
								       (shen/shen.correct
									W5583)))))
								   (shen/shen.parse-failure)))
								 (shen/shen.parse-failure))))))
					  (shen/if
					   (shen/shen.parse-failure?
					    W5578)
					   (shen/let W5585
						     (shen/let W5586
							       (shen/shen.<patterns>
								V5557)
							       (shen/if
								(shen/shen.parse-failure?
								 W5586)
								(shen/shen.parse-failure)
								(shen/let
								 W5587
								 (shen/shen.<-out
								  W5586)
								 (shen/let
								  W5588
								  (shen/shen.in->
								   W5586)
								  (shen/if
								   (shen/shen.hds=?
								    W5588
								    '->)
								   (shen/let
								    W5589
								    (shen/tail
								     W5588)
								    (shen/if
								     (shen/cons?
								      W5589)
								     (shen/let
								      W5590
								      (shen/head
								       W5589)
								      (shen/let
								       W5591
								       (shen/tail
									W5589)
								       (shen/shen.comb
									W5591
									(shen/@p
									 W5587
									 W5590))))
								     (shen/shen.parse-failure)))
								   (shen/shen.parse-failure))))))
						     (shen/if
						      (shen/shen.parse-failure?
						       W5585)
						      (shen/shen.parse-failure)
						      W5585))
					   W5578))
				W5568))
		     W5558)))

(defun shen/shen.correct (V5592)
  (ignore V5592)
  (shen/cond
   ((shen/and (shen/cons? V5592)
	      (shen/and (shen/= 'where (shen/hd V5592))
			(shen/and (shen/cons? (nthcdr 1 V5592))
				  (shen/and
				   (shen/cons? (nthcdr 2 V5592))
				   (shen/and
				    (shen/cons?
				     (shen/hd (nthcdr 2 V5592)))
				    (shen/and
				     (shen/= 'fail-if
					     (shen/hd
					      (shen/hd
					       (nthcdr 2 V5592))))
				     (shen/and
				      (shen/cons?
				       (nthcdr 1
					       (shen/hd
						(nthcdr 2 V5592))))
				      (shen/and
				       (shen/cons?
					(nthcdr 2
						(shen/hd
						 (nthcdr 2 V5592))))
				       (shen/and
					(shen/internal/predicate->shen
					 (null
					  (nthcdr 3
						  (shen/hd
						   (nthcdr 2 V5592)))))
					(shen/internal/predicate->shen
					 (null (nthcdr 3 V5592))))))))))))
    (append
     (list 'where
	   (list 'and (shen/hd (nthcdr 1 V5592))
		 (list 'not (nthcdr 1 (shen/hd (nthcdr 2 V5592))))))
     (nthcdr 2 (shen/hd (nthcdr 2 V5592)))))
   ((shen/and (shen/cons? V5592)
	      (shen/and (shen/= 'where (shen/hd V5592))
			(shen/and (shen/cons? (nthcdr 1 V5592))
				  (shen/and
				   (shen/cons? (nthcdr 2 V5592))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V5592)))))))
    (append
     (list 'where
	   (list 'and (shen/hd (nthcdr 1 V5592))
		 (list 'not
		       (list '== (shen/hd (nthcdr 2 V5592))
			     (list 'fail)))))
     (nthcdr 2 V5592)))
   ((shen/and (shen/cons? V5592)
	      (shen/and (shen/= 'fail-if (shen/hd V5592))
			(shen/and (shen/cons? (nthcdr 1 V5592))
				  (shen/and
				   (shen/cons? (nthcdr 2 V5592))
				   (shen/internal/predicate->shen
				    (null (nthcdr 3 V5592)))))))
    (append (list 'where (list 'not (nthcdr 1 V5592)))
	    (nthcdr 2 V5592)))
   (shen/true
    (list 'where (list 'not (list '== V5592 (list 'fail))) V5592))))

(defun shen/shen.t*-rules
    (V5593 V5594 V5595 V5596 V5597 V5598 V5599 V5600)
  (ignore V5593 V5594 V5595 V5596 V5597 V5598 V5599 V5600)
  (shen/let W5601 (1+ V5599)
	    (shen/let W5602
		      (shen/if (shen/shen.unlocked? V5598)
			       (shen/let W5603
					 (shen/shen.lazyderef V5594
							      V5597)
					 (shen/if
					  (shen/internal/predicate->shen
					   (null W5603))
					  (shen/do (shen/shen.incinfs)
						   (shen/thaw V5600))
					  'false))
			       'false)
		      (shen/if (shen/= W5602 'false)
			       (shen/let W5604
					 (shen/if
					  (shen/shen.unlocked? V5598)
					  (shen/let W5605
						    (shen/shen.lazyderef
						     V5594 V5597)
						    (shen/if
						     (shen/cons? W5605)
						     (shen/let W5606
							       (shen/hd
								W5605)
							       (shen/let
								W5607
								(nthcdr
								 1
								 W5605)
								(shen/let
								 W5608
								 (shen/shen.newpv
								  V5597)
								 (shen/shen.gc
								  V5597
								  (shen/do
								   (shen/shen.incinfs)
								   (shen/bind
								    W5608
								    (shen/shen.freshen-rule
								     (shen/shen.deref
								      W5606
								      V5597))
								    V5597
								    V5598
								    W5601
								    (shen/freeze
								     (shen/shen.t*-rule
								      V5593
								      V5596
								      (shen/fst
								       (shen/shen.lazyderef
									W5608
									V5597))
								      (shen/snd
								       (shen/shen.lazyderef
									W5608
									V5597))
								      V5595
								      V5597
								      V5598
								      W5601
								      (shen/freeze
								       (shen/shen.cut
									V5597
									V5598
									W5601
									(shen/freeze
									 (shen/shen.t*-rules
									  V5593
									  W5607
									  V5595
									  (1+
									   V5596)
									  V5597
									  V5598
									  W5601
									  V5600))))))))))))
						     'false))
					  'false)
					 (shen/if
					  (shen/= W5604 'false)
					  (shen/shen.unlock V5598
							    W5601)
					  W5604))
			       W5602))))

(defun shen/shen.freshen-rule (V5609)
  (ignore V5609)
  (shen/cond
   ((shen/tuple? V5609)
    (shen/let W5610 (shen/shen.extract-vars (shen/fst V5609))
	      (shen/let W5611
			(shen/map
			 (shen/lambda Z5612
				      (append (list Z5612)
					      (shen/shen.freshterm
					       Z5612)))
			 W5610)
			(shen/@p
			 (shen/shen.freshen W5611 (shen/fst V5609))
			 (shen/shen.freshen W5611 (shen/snd V5609))))))
   (shen/true (shen/shen.f-error 'shen.freshen-rule))))

(defun shen/shen.freshen (V5613 V5614)
  (ignore V5613 V5614)
  (cl-flet
      ((tail-trampoline (V5613 V5614) (ignore V5613 V5614)
	 (shen/cond
	  ((shen/internal/predicate->shen (null V5613)) V5614)
	  ((shen/and (shen/cons? V5613) (shen/cons? (shen/hd V5613)))
	   (vector
	    (list (nthcdr 1 V5613)
		  (shen/shen.beta (shen/hd (shen/hd V5613))
				  (nthcdr 1 (shen/hd V5613)) V5614))))
	  (shen/true (shen/shen.f-error 'shen.freshen)))))
    (let ((result (funcall #'tail-trampoline V5613 V5614)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.t*-rule
    (V5615 V5616 V5617 V5618 V5619 V5620 V5621 V5622 V5623)
  (ignore V5615 V5616 V5617 V5618 V5619 V5620 V5621 V5622 V5623)
  (shen/let W5624
	    (shen/if (shen/shen.unlocked? V5621)
		     (shen/do (shen/shen.incinfs)
			      (shen/shen.t*-rule-h V5617 V5618 V5619
						   V5620 V5621 V5622
						   V5623))
		     'false)
	    (shen/if (shen/= W5624 'false)
		     (shen/let W5625
			       (shen/if (shen/shen.unlocked? V5621)
					(shen/do (shen/shen.incinfs)
						 (shen/when
						  (shen/shen.watch-again)
						  V5620 V5621 V5622
						  (shen/freeze
						   (shen/shen.t*-rule-h
						    V5617 V5618 V5619
						    V5620 V5621 V5622
						    V5623))))
					'false)
			       (shen/if (shen/= W5625 'false)
					(shen/if
					 (shen/shen.unlocked? V5621)
					 (shen/let W5626
						   (shen/shen.newpv
						    V5620)
						   (shen/shen.gc V5620
								 (shen/do
								  (shen/shen.incinfs)
								  (shen/bind
								   W5626
								   (shen/shen.rule-failed
								    V5615
								    V5616)
								   V5620
								   V5621
								   V5622
								   V5623))))
					 'false)
					W5625))
		     W5624)))

(defun shen/shen.watch-again nil
  (shen/if
   (shen/or (shen/value 'shen.*spy*)
	    (shen/= (shen/value 'shen.*type-failure-hook*) 'false))
   'false
   (shen/do (shen/set 'shen.*failure-inferences* (shen/inferences))
	    (shen/do (shen/set 'shen.*infs* 0)
		     (shen/do (shen/set 'shen.*watching* 'true) 'true)))))

(defun shen/shen.report-failure (V5627)
  (ignore V5627)
  (shen/if
   (shen/and (shen/value 'shen.*watching*)
	     (shen/not (shen/value 'shen.*spy*)))
   (shen/do (shen/set 'shen.*watching* 'false)
	    (shen/do
	     (shen/set 'shen.*infs*
		       (shen/value 'shen.*failure-inferences*))
	     (shen/internal/apply-function-expression
	      (shen/value 'shen.*type-failure-hook*) (list V5627))))
   'shen.skip))

(defun shen/shen.rule-failed (V5628 V5629)
  (ignore V5628 V5629) (shen/do
			(shen/shen.report-failure
			 (list 'shen.rule-failed V5628 V5629))
			(shen/simple-error (shen/cn
					    "type error in rule "
					    (shen/shen.app V5629
							   (shen/cn
							    " of "
							    (shen/shen.app
							     V5628 "
"
							     'shen.a))
							   'shen.a)))))

(defun shen/shen.t*-rule-h (V5630 V5631 V5632 V5633 V5634 V5635 V5636)
  (ignore V5630 V5631 V5632 V5633 V5634 V5635 V5636)
  (shen/let W5637 (1+ V5635)
	    (shen/let W5638
		      (shen/if (shen/shen.unlocked? V5634)
			       (shen/let W5639
					 (shen/shen.lazyderef V5630
							      V5633)
					 (shen/if
					  (shen/internal/predicate->shen
					   (null W5639))
					  (shen/let W5640
						    (shen/shen.lazyderef
						     V5632 V5633)
						    (shen/if
						     (shen/cons? W5640)
						     (shen/let W5641
							       (shen/shen.lazyderef
								(shen/hd
								 W5640)
								V5633)
							       (shen/if
								(shen/=
								 W5641
								 '-->)
								(shen/let
								 W5642
								 (shen/shen.lazyderef
								  (nthcdr
								   1
								   W5640)
								  V5633)
								 (shen/if
								  (shen/cons?
								   W5642)
								  (shen/let
								   W5643
								   (shen/hd
								    W5642)
								   (shen/let
								    W5644
								    (shen/shen.lazyderef
								     (nthcdr
								      1
								      W5642)
								     V5633)
								    (shen/if
								     (shen/internal/predicate->shen
								      (null
								       W5644))
								     (shen/do
								      (shen/shen.incinfs)
								      (shen/shen.cut
								       V5633
								       V5634
								       W5637
								       (shen/freeze
									(shen/shen.t*-correct
									 V5631
									 W5643
									 nil
									 V5633
									 V5634
									 W5637
									 V5636))))
								     'false)))
								  'false))
								'false))
						     'false))
					  'false))
			       'false)
		      (shen/if (shen/= W5638 'false)
			       (shen/let W5645
					 (shen/if
					  (shen/shen.unlocked? V5634)
					  (shen/let W5646
						    (shen/shen.newpv
						     V5633)
						    (shen/shen.gc
						     V5633
						     (shen/let W5647
							       (shen/shen.newpv
								V5633)
							       (shen/shen.gc
								V5633
								(shen/let
								 W5648
								 (shen/shen.newpv
								  V5633)
								 (shen/shen.gc
								  V5633
								  (shen/do
								   (shen/shen.incinfs)
								   (shen/shen.p-hyps
								    (shen/shen.freshterms
								     V5630)
								    W5646
								    V5633
								    V5634
								    W5637
								    (shen/freeze
								     (shen/shen.t*-integrity
								      V5630
								      V5632
								      W5646
								      W5647
								      V5633
								      V5634
								      W5637
								      (shen/freeze
								       (shen/shen.cut
									V5633
									V5634
									W5637
									(shen/freeze
									 (shen/shen.myassume
									  V5630
									  V5632
									  W5648
									  V5633
									  V5634
									  W5637
									  (shen/freeze
									   (shen/shen.t*-correct
									    V5631
									    W5647
									    W5648
									    V5633
									    V5634
									    W5637
									    V5636))))))))))))))))
					  'false)
					 (shen/if
					  (shen/= W5645 'false)
					  (shen/shen.unlock V5634
							    W5637)
					  W5645))
			       W5638))))

(defun shen/shen.myassume (V5649 V5650 V5651 V5652 V5653 V5654 V5655)
  (ignore V5649 V5650 V5651 V5652 V5653 V5654 V5655)
  (shen/let W5656
	    (shen/if (shen/shen.unlocked? V5653)
		     (shen/let W5657 (shen/shen.lazyderef V5649 V5652)
			       (shen/if
				(shen/internal/predicate->shen
				 (null W5657))
				(shen/let W5658
					  (shen/shen.lazyderef V5651
							       V5652)
					  (shen/let W5659
						    (shen/freeze
						     (shen/do
						      (shen/shen.incinfs)
						      (shen/thaw V5655)))
						    (shen/if
						     (shen/internal/predicate->shen
						      (null W5658))
						     (shen/thaw W5659)
						     (shen/if
						      (shen/shen.pvar?
						       W5658)
						      (shen/shen.bind!
						       W5658 nil V5652
						       W5659)
						      'false))))
				'false))
		     'false)
	    (shen/if (shen/= W5656 'false)
		     (shen/if (shen/shen.unlocked? V5653)
			      (shen/let W5660
					(shen/shen.lazyderef V5649
							     V5652)
					(shen/if (shen/cons? W5660)
						 (shen/let W5661
							   (shen/hd
							    W5660)
							   (shen/let
							    W5662
							    (nthcdr 1
								    W5660)
							    (shen/let
							     W5663
							     (shen/shen.lazyderef
							      V5650
							      V5652)
							     (shen/if
							      (shen/cons?
							       W5663)
							      (shen/let
							       W5664
							       (shen/hd
								W5663)
							       (shen/let
								W5665
								(shen/shen.lazyderef
								 (nthcdr
								  1
								  W5663)
								 V5652)
								(shen/if
								 (shen/cons?
								  W5665)
								 (shen/let
								  W5666
								  (shen/shen.lazyderef
								   (shen/hd
								    W5665)
								   V5652)
								  (shen/if
								   (shen/=
								    W5666
								    '-->)
								   (shen/let
								    W5667
								    (shen/shen.lazyderef
								     (nthcdr
								      1
								      W5665)
								     V5652)
								    (shen/if
								     (shen/cons?
								      W5667)
								     (shen/let
								      W5668
								      (shen/hd
								       W5667)
								      (shen/let
								       W5669
								       (shen/shen.lazyderef
									(nthcdr
									 1
									 W5667)
									V5652)
								       (shen/if
									(shen/internal/predicate->shen
									 (null
									  W5669))
									(shen/let
									 W5670
									 (shen/shen.lazyderef
									  V5651
									  V5652)
									 (shen/let
									  W5671
									  (shen/lambda
									   Z5672
									   (shen/lambda
									    Z5673
									    (shen/lambda
									     Z5674
									     (shen/lambda
									      Z5675
									      (shen/do
									       (shen/shen.incinfs)
									       (shen/is!
										W5664
										Z5674
										V5652
										V5653
										V5654
										(shen/freeze
										 (shen/is!
										  W5661
										  Z5672
										  V5652
										  V5653
										  V5654
										  (shen/freeze
										   (shen/bind
										    Z5673
										    (shen/intern
										     ":")
										    V5652
										    V5653
										    V5654
										    (shen/freeze
										     (shen/shen.myassume
										      W5662
										      W5668
										      Z5675
										      V5652
										      V5653
										      V5654
										      V5655))))))))))))
									  (shen/if
									   (shen/cons?
									    W5670)
									   (shen/let
									    W5676
									    (shen/shen.lazyderef
									     (shen/hd
									      W5670)
									     V5652)
									    (shen/let
									     W5677
									     (shen/lambda
									      Z5678
									      (shen/lambda
									       Z5679
									       (shen/lambda
										Z5680
										(shen/let
										 W5681
										 (nthcdr
										  1
										  W5670)
										 (shen/internal/apply-function-expression
										  (shen/internal/apply-function-expression
										   (shen/internal/apply-function-expression
										    (shen/internal/apply-higher-order-function
										     W5671
										     (list
										      Z5678))
										    (list
										     Z5679))
										   (list
										    Z5680))
										  (list
										   W5681))))))
									     (shen/if
									      (shen/cons?
									       W5676)
									      (shen/let
									       W5682
									       (shen/hd
										W5676)
									       (shen/let
										W5683
										(shen/shen.lazyderef
										 (nthcdr
										  1
										  W5676)
										 V5652)
										(shen/let
										 W5684
										 (shen/lambda
										  Z5685
										  (shen/lambda
										   Z5686
										   (shen/internal/apply-function-expression
										    (shen/internal/apply-function-expression
										     (shen/internal/apply-higher-order-function
										      W5677
										      (list
										       W5682))
										     (list
										      Z5685))
										    (list
										     Z5686))))
										 (shen/if
										  (shen/cons?
										   W5683)
										  (shen/let
										   W5687
										   (shen/hd
										    W5683)
										   (shen/let
										    W5688
										    (shen/shen.lazyderef
										     (nthcdr
										      1
										      W5683)
										     V5652)
										    (shen/let
										     W5689
										     (shen/lambda
										      Z5690
										      (shen/internal/apply-function-expression
										       (shen/internal/apply-higher-order-function
											W5684
											(list
											 W5687))
										       (list
											Z5690)))
										     (shen/if
										      (shen/cons?
										       W5688)
										      (shen/let
										       W5691
										       (shen/hd
											W5688)
										       (shen/let
											W5692
											(shen/shen.lazyderef
											 (nthcdr
											  1
											  W5688)
											 V5652)
											(shen/let
											 W5693
											 (shen/freeze
											  (shen/internal/apply-higher-order-function
											   W5689
											   (list
											    W5691)))
											 (shen/if
											  (shen/internal/predicate->shen
											   (null
											    W5692))
											  (shen/thaw
											   W5693)
											  (shen/if
											   (shen/shen.pvar?
											    W5692)
											   (shen/shen.bind!
											    W5692
											    nil
											    V5652
											    W5693)
											   'false)))))
										      (shen/if
										       (shen/shen.pvar?
											W5688)
										       (shen/let
											W5694
											(shen/shen.newpv
											 V5652)
											(shen/shen.gc
											 V5652
											 (shen/shen.bind!
											  W5688
											  (list
											   W5694)
											  V5652
											  (shen/freeze
											   (shen/internal/apply-higher-order-function
											    W5689
											    (list
											     W5694))))))
										       'false)))))
										  (shen/if
										   (shen/shen.pvar?
										    W5683)
										   (shen/let
										    W5695
										    (shen/shen.newpv
										     V5652)
										    (shen/shen.gc
										     V5652
										     (shen/let
										      W5696
										      (shen/shen.newpv
										       V5652)
										      (shen/shen.gc
										       V5652
										       (shen/shen.bind!
											W5683
											(list
											 W5695
											 W5696)
											V5652
											(shen/freeze
											 (shen/internal/apply-function-expression
											  (shen/internal/apply-higher-order-function
											   W5684
											   (list
											    W5695))
											  (list
											   W5696))))))))
										   'false)))))
									      (shen/if
									       (shen/shen.pvar?
										W5676)
									       (shen/let
										W5697
										(shen/shen.newpv
										 V5652)
										(shen/shen.gc
										 V5652
										 (shen/let
										  W5698
										  (shen/shen.newpv
										   V5652)
										  (shen/shen.gc
										   V5652
										   (shen/let
										    W5699
										    (shen/shen.newpv
										     V5652)
										    (shen/shen.gc
										     V5652
										     (shen/shen.bind!
										      W5676
										      (list
										       W5697
										       W5698
										       W5699)
										      V5652
										      (shen/freeze
										       (shen/internal/apply-function-expression
											(shen/internal/apply-function-expression
											 (shen/internal/apply-higher-order-function
											  W5677
											  (list
											   W5697))
											 (list
											  W5698))
											(list
											 W5699))))))))))
									       'false))))
									   (shen/if
									    (shen/shen.pvar?
									     W5670)
									    (shen/let
									     W5700
									     (shen/shen.newpv
									      V5652)
									     (shen/shen.gc
									      V5652
									      (shen/let
									       W5701
									       (shen/shen.newpv
										V5652)
									       (shen/shen.gc
										V5652
										(shen/let
										 W5702
										 (shen/shen.newpv
										  V5652)
										 (shen/shen.gc
										  V5652
										  (shen/let
										   W5703
										   (shen/shen.newpv
										    V5652)
										   (shen/shen.gc
										    V5652
										    (shen/shen.bind!
										     W5670
										     (append
										      (list
										       (list
											W5700
											W5701
											W5702))
										      W5703)
										     V5652
										     (shen/freeze
										      (shen/internal/apply-function-expression
										       (shen/internal/apply-function-expression
											(shen/internal/apply-function-expression
											 (shen/internal/apply-higher-order-function
											  W5671
											  (list
											   W5700))
											 (list
											  W5701))
											(list
											 W5702))
										       (list
											W5703))))))))))))
									    'false))))
									'false)))
								     'false))
								   'false))
								 'false)))
							      'false))))
						 'false))
			      'false)
		     W5656)))

(defun shen/shen.freshterms (V5706)
  (ignore V5706)
  (cl-flet
      ((tail-trampoline (V5706) (ignore V5706)
	 (shen/cond ((shen/internal/predicate->shen (null V5706)) nil)
		    ((shen/and (shen/cons? V5706)
			       (shen/cons? (shen/hd V5706)))
		     (vector
		      (list
		       (shen/append (shen/hd V5706) (nthcdr 1 V5706)))))
		    ((shen/and (shen/cons? V5706)
			       (shen/shen.freshterm? (shen/hd V5706)))
		     (shen/adjoin (shen/hd V5706)
				  (shen/shen.freshterms
				   (nthcdr 1 V5706))))
		    ((shen/cons? V5706)
		     (vector (list (nthcdr 1 V5706))))
		    (shen/true (shen/shen.f-error 'shen.freshterms)))))
    (let ((result (funcall #'tail-trampoline V5706)))
      (while (vectorp result)
	(setq result (apply #'tail-trampoline (aref result 0))))
      result)))

(defun shen/shen.p-hyps (V5707 V5708 V5709 V5710 V5711 V5712)
  (ignore V5707 V5708 V5709 V5710 V5711 V5712)
  (shen/let W5713
	    (shen/if (shen/shen.unlocked? V5710)
		     (shen/let W5714 (shen/shen.lazyderef V5707 V5709)
			       (shen/if
				(shen/internal/predicate->shen
				 (null W5714))
				(shen/let W5715
					  (shen/shen.lazyderef V5708
							       V5709)
					  (shen/let W5716
						    (shen/freeze
						     (shen/do
						      (shen/shen.incinfs)
						      (shen/thaw V5712)))
						    (shen/if
						     (shen/internal/predicate->shen
						      (null W5715))
						     (shen/thaw W5716)
						     (shen/if
						      (shen/shen.pvar?
						       W5715)
						      (shen/shen.bind!
						       W5715 nil V5709
						       W5716)
						      'false))))
				'false))
		     'false)
	    (shen/if (shen/= W5713 'false)
		     (shen/if (shen/shen.unlocked? V5710)
			      (shen/let W5717
					(shen/shen.lazyderef V5707
							     V5709)
					(shen/if (shen/cons? W5717)
						 (shen/let W5718
							   (shen/hd
							    W5717)
							   (shen/let
							    W5719
							    (nthcdr 1
								    W5717)
							    (shen/let
							     W5720
							     (shen/shen.lazyderef
							      V5708
							      V5709)
							     (shen/let
							      W5721
							      (shen/lambda
							       Z5722
							       (shen/lambda
								Z5723
								(shen/lambda
								 Z5724
								 (shen/lambda
								  Z5725
								  (shen/do
								   (shen/shen.incinfs)
								   (shen/bind
								    Z5722
								    W5718
								    V5709
								    V5710
								    V5711
								    (shen/freeze
								     (shen/bind
								      Z5723
								      (shen/intern
								       ":")
								      V5709
								      V5710
								      V5711
								      (shen/freeze
								       (shen/shen.p-hyps
									W5719
									Z5725
									V5709
									V5710
									V5711
									V5712))))))))))
							      (shen/if
							       (shen/cons?
								W5720)
							       (shen/let
								W5726
								(shen/shen.lazyderef
								 (shen/hd
								  W5720)
								 V5709)
								(shen/let
								 W5727
								 (shen/lambda
								  Z5728
								  (shen/lambda
								   Z5729
								   (shen/lambda
								    Z5730
								    (shen/let
								     W5731
								     (nthcdr
								      1
								      W5720)
								     (shen/internal/apply-function-expression
								      (shen/internal/apply-function-expression
								       (shen/internal/apply-function-expression
									(shen/internal/apply-higher-order-function
									 W5721
									 (list
									  Z5728))
									(list
									 Z5729))
								       (list
									Z5730))
								      (list
								       W5731))))))
								 (shen/if
								  (shen/cons?
								   W5726)
								  (shen/let
								   W5732
								   (shen/hd
								    W5726)
								   (shen/let
								    W5733
								    (shen/shen.lazyderef
								     (nthcdr
								      1
								      W5726)
								     V5709)
								    (shen/let
								     W5734
								     (shen/lambda
								      Z5735
								      (shen/lambda
								       Z5736
								       (shen/internal/apply-function-expression
									(shen/internal/apply-function-expression
									 (shen/internal/apply-higher-order-function
									  W5727
									  (list
									   W5732))
									 (list
									  Z5735))
									(list
									 Z5736))))
								     (shen/if
								      (shen/cons?
								       W5733)
								      (shen/let
								       W5737
								       (shen/hd
									W5733)
								       (shen/let
									W5738
									(shen/shen.lazyderef
									 (nthcdr
									  1
									  W5733)
									 V5709)
									(shen/let
									 W5739
									 (shen/lambda
									  Z5740
									  (shen/internal/apply-function-expression
									   (shen/internal/apply-higher-order-function
									    W5734
									    (list
									     W5737))
									   (list
									    Z5740)))
									 (shen/if
									  (shen/cons?
									   W5738)
									  (shen/let
									   W5741
									   (shen/hd
									    W5738)
									   (shen/let
									    W5742
									    (shen/shen.lazyderef
									     (nthcdr
									      1
									      W5738)
									     V5709)
									    (shen/let
									     W5743
									     (shen/freeze
									      (shen/internal/apply-higher-order-function
									       W5739
									       (list
										W5741)))
									     (shen/if
									      (shen/internal/predicate->shen
									       (null
										W5742))
									      (shen/thaw
									       W5743)
									      (shen/if
									       (shen/shen.pvar?
										W5742)
									       (shen/shen.bind!
										W5742
										nil
										V5709
										W5743)
									       'false)))))
									  (shen/if
									   (shen/shen.pvar?
									    W5738)
									   (shen/let
									    W5744
									    (shen/shen.newpv
									     V5709)
									    (shen/shen.gc
									     V5709
									     (shen/shen.bind!
									      W5738
									      (list
									       W5744)
									      V5709
									      (shen/freeze
									       (shen/internal/apply-higher-order-function
										W5739
										(list
										 W5744))))))
									   'false)))))
								      (shen/if
								       (shen/shen.pvar?
									W5733)
								       (shen/let
									W5745
									(shen/shen.newpv
									 V5709)
									(shen/shen.gc
									 V5709
									 (shen/let
									  W5746
									  (shen/shen.newpv
									   V5709)
									  (shen/shen.gc
									   V5709
									   (shen/shen.bind!
									    W5733
									    (list
									     W5745
									     W5746)
									    V5709
									    (shen/freeze
									     (shen/internal/apply-function-expression
									      (shen/internal/apply-higher-order-function
									       W5734
									       (list
										W5745))
									      (list
									       W5746))))))))
								       'false)))))
								  (shen/if
								   (shen/shen.pvar?
								    W5726)
								   (shen/let
								    W5747
								    (shen/shen.newpv
								     V5709)
								    (shen/shen.gc
								     V5709
								     (shen/let
								      W5748
								      (shen/shen.newpv
								       V5709)
								      (shen/shen.gc
								       V5709
								       (shen/let
									W5749
									(shen/shen.newpv
									 V5709)
									(shen/shen.gc
									 V5709
									 (shen/shen.bind!
									  W5726
									  (list
									   W5747
									   W5748
									   W5749)
									  V5709
									  (shen/freeze
									   (shen/internal/apply-function-expression
									    (shen/internal/apply-function-expression
									     (shen/internal/apply-higher-order-function
									      W5727
									      (list
									       W5747))
									     (list
									      W5748))
									    (list
									     W5749))))))))))
								   'false))))
							       (shen/if
								(shen/shen.pvar?
								 W5720)
								(shen/let
								 W5750
								 (shen/shen.newpv
								  V5709)
								 (shen/shen.gc
								  V5709
								  (shen/let
								   W5751
								   (shen/shen.newpv
								    V5709)
								   (shen/shen.gc
								    V5709
								    (shen/let
								     W5752
								     (shen/shen.newpv
								      V5709)
								     (shen/shen.gc
								      V5709
								      (shen/let
								       W5753
								       (shen/shen.newpv
									V5709)
								       (shen/shen.gc
									V5709
									(shen/shen.bind!
									 W5720
									 (append
									  (list
									   (list
									    W5750
									    W5751
									    W5752))
									  W5753)
									 V5709
									 (shen/freeze
									  (shen/internal/apply-function-expression
									   (shen/internal/apply-function-expression
									    (shen/internal/apply-function-expression
									     (shen/internal/apply-higher-order-function
									      W5721
									      (list
									       W5750))
									     (list
									      W5751))
									    (list
									     W5752))
									   (list
									    W5753))))))))))))
								'false))))))
						 'false))
			      'false)
		     W5713)))

(defun shen/shen.t*-correct
    (V5754 V5755 V5756 V5757 V5758 V5759 V5760)
  (ignore V5754 V5755 V5756 V5757 V5758 V5759 V5760)
  (shen/let W5761 (1+ V5759)
	    (shen/let W5762
		      (shen/if (shen/shen.unlocked? V5758)
			       (shen/let W5763
					 (shen/shen.lazyderef V5754
							      V5757)
					 (shen/if (shen/cons? W5763)
						  (shen/let W5764
							    (shen/shen.lazyderef
							     (shen/hd
							      W5763)
							     V5757)
							    (shen/if
							     (shen/=
							      W5764
							      'where)
							     (shen/let
							      W5765
							      (shen/shen.lazyderef
							       (nthcdr
								1
								W5763)
							       V5757)
							      (shen/if
							       (shen/cons?
								W5765)
							       (shen/let
								W5766
								(shen/hd
								 W5765)
								(shen/let
								 W5767
								 (shen/shen.lazyderef
								  (nthcdr
								   1
								   W5765)
								  V5757)
								 (shen/if
								  (shen/cons?
								   W5767)
								  (shen/let
								   W5768
								   (shen/hd
								    W5767)
								   (shen/let
								    W5769
								    (shen/shen.lazyderef
								     (nthcdr
								      1
								      W5767)
								     V5757)
								    (shen/if
								     (shen/internal/predicate->shen
								      (null
								       W5769))
								     (shen/let
								      W5770
								      (shen/shen.newpv
								       V5757)
								      (shen/shen.gc
								       V5757
								       (shen/do
									(shen/shen.incinfs)
									(shen/shen.cut
									 V5757
									 V5758
									 W5761
									 (shen/freeze
									  (shen/bind
									   W5770
									   (shen/shen.curry
									    W5766)
									   V5757
									   V5758
									   W5761
									   (shen/freeze
									    (shen/shen.system-S-h
									     W5770
									     'boolean
									     V5756
									     V5757
									     V5758
									     W5761
									     (shen/freeze
									      (shen/shen.cut
									       V5757
									       V5758
									       W5761
									       (shen/freeze
										(shen/shen.t*-correct
										 W5768
										 V5755
										 (append
										  (list
										   (list
										    W5770
										    (shen/intern
										     ":")
										    'verified))
										  V5756)
										 V5757
										 V5758
										 W5761
										 V5760))))))))))))
								     'false)))
								  'false)))
							       'false))
							     'false))
						  'false))
			       'false)
		      (shen/if (shen/= W5762 'false)
			       (shen/let W5771
					 (shen/if
					  (shen/shen.unlocked? V5758)
					  (shen/do (shen/shen.incinfs)
						   (shen/shen.system-S-h
						    (shen/shen.curry
						     V5754)
						    V5755 V5756 V5757
						    V5758 W5761 V5760))
					  'false)
					 (shen/if
					  (shen/= W5771 'false)
					  (shen/shen.unlock V5758
							    W5761)
					  W5771))
			       W5762))))

(defun shen/shen.t*-integrity
    (V5772 V5773 V5774 V5775 V5776 V5777 V5778 V5779)
  (ignore V5772 V5773 V5774 V5775 V5776 V5777 V5778 V5779)
  (shen/let W5780
	    (shen/if (shen/shen.unlocked? V5777)
		     (shen/let W5781 (shen/shen.lazyderef V5772 V5776)
			       (shen/if
				(shen/internal/predicate->shen
				 (null W5781))
				(shen/do (shen/shen.incinfs)
					 (shen/is! V5773 V5775 V5776
						   V5777 V5778 V5779))
				'false))
		     'false)
	    (shen/if (shen/= W5780 'false)
		     (shen/if (shen/shen.unlocked? V5777)
			      (shen/let W5782
					(shen/shen.lazyderef V5772
							     V5776)
					(shen/if (shen/cons? W5782)
						 (shen/let W5783
							   (shen/hd
							    W5782)
							   (shen/let
							    W5784
							    (nthcdr 1
								    W5782)
							    (shen/let
							     W5785
							     (shen/shen.lazyderef
							      V5773
							      V5776)
							     (shen/if
							      (shen/cons?
							       W5785)
							      (shen/let
							       W5786
							       (shen/hd
								W5785)
							       (shen/let
								W5787
								(shen/shen.lazyderef
								 (nthcdr
								  1
								  W5785)
								 V5776)
								(shen/if
								 (shen/cons?
								  W5787)
								 (shen/let
								  W5788
								  (shen/shen.lazyderef
								   (shen/hd
								    W5787)
								   V5776)
								  (shen/if
								   (shen/=
								    W5788
								    '-->)
								   (shen/let
								    W5789
								    (shen/shen.lazyderef
								     (nthcdr
								      1
								      W5787)
								     V5776)
								    (shen/if
								     (shen/cons?
								      W5789)
								     (shen/let
								      W5790
								      (shen/hd
								       W5789)
								      (shen/let
								       W5791
								       (shen/shen.lazyderef
									(nthcdr
									 1
									 W5789)
									V5776)
								       (shen/if
									(shen/internal/predicate->shen
									 (null
									  W5791))
									(shen/do
									 (shen/shen.incinfs)
									 (shen/shen.system-S-h
									  W5783
									  W5786
									  V5774
									  V5776
									  V5777
									  V5778
									  (shen/freeze
									   (shen/shen.t*-integrity
									    W5784
									    W5790
									    V5774
									    V5775
									    V5776
									    V5777
									    V5778
									    V5779))))
									'false)))
								     'false))
								   'false))
								 'false)))
							      'false))))
						 'false))
			      'false)
		     W5780)))

(defun shen/shen.freshterm? (V5792)
  (ignore V5792)
  (shen/and (shen/absvector? V5792)
	    (shen/and (shen/not (shen/string? V5792))
		      (shen/= (shen/<-address V5792 0)
			      'shen.print-freshterm))))

(defun shen/declare (V6080 V6081)
  (ignore V6080 V6081)
  (shen/shen.declare-with-signature V6080 V6081
				    (shen/freeze
				     (shen/eval-kl
				      (shen/shen.prolog-abstraction
				       V6081)))))

(defun shen/shen.declare-with-signature (V6082 V6083 V6084)
  (ignore V6082 V6083 V6084)
  (shen/let W6085 (shen/shen.rectify-type V6083)
	    (shen/let W6086
		      (shen/internal/apply-function-expression
		       (shen/internal/apply-function-expression
			(shen/internal/apply-function-expression
			 (shen/internal/apply-function-expression
			  (shen/lambda Z6087
				       (shen/lambda Z6088
						    (shen/lambda Z6089
								 (shen/lambda
								  Z6090
								  (shen/do
								   (shen/shen.incinfs)
								   (shen/shen.variancy
								    (shen/receive
								     (shen/shen.deref
								      V6082
								      Z6087))
								    (shen/receive
								     (shen/shen.deref
								      W6085
								      Z6087))
								    Z6087
								    Z6088
								    Z6089
								    Z6090))))))
			  (list (shen/shen.prolog-vector)))
			 (list
			  (shen/@v 'true (shen/@v 0 (shen/vector 0)))))
			(list 0))
		       (list (shen/freeze 'true)))
		      (shen/let W6091 (shen/thaw V6084)
				(shen/let W6092
					  (shen/set 'shen.*sigf*
						    (shen/shen.assoc->
						     V6082 W6091
						     (shen/value
						      'shen.*sigf*)))
					  V6082)))))

(defun shen/shen.variancy (V6093 V6094 V6095 V6096 V6097 V6098)
  (ignore V6093 V6094 V6095 V6096 V6097 V6098)
  (shen/if (shen/shen.unlocked? V6096)
	   (shen/let W6099 (shen/shen.newpv V6095)
		     (shen/shen.gc V6095
				   (shen/let W6100
					     (shen/shen.newpv V6095)
					     (shen/shen.gc V6095
							   (shen/do
							    (shen/shen.incinfs)
							    (shen/shen.system-S-h
							     (list 'fn
								   V6093)
							     W6099 nil
							     V6095
							     V6096
							     V6097
							     (shen/freeze
							      (shen/shen.variancy-signature
							       V6093
							       W6099
							       W6100
							       V6095
							       V6096
							       V6097
							       (shen/freeze
								(shen/shen.variants?
								 V6093
								 W6100
								 V6094
								 V6095
								 V6096
								 V6097
								 V6098))))))))))
	   'false))

(defun shen/shen.variancy-signature
    (V6101 V6102 V6103 V6104 V6105 V6106 V6107)
  (ignore V6101 V6102 V6103 V6104 V6105 V6106 V6107)
  (shen/let W6108 (1+ V6106)
	    (shen/let W6109
		      (shen/if (shen/shen.unlocked? V6105)
			       (shen/let W6110
					 (shen/shen.lazyderef V6103
							      V6104)
					 (shen/let W6111
						   (shen/lambda Z6112
								(shen/do
								 (shen/shen.incinfs)
								 (shen/is!
								  V6102
								  Z6112
								  V6104
								  V6105
								  W6108
								  (shen/freeze
								   (shen/when
								    (shen/=
								     (shen/arity
								      (shen/shen.deref
								       V6101
								       V6104))
								     0)
								    V6104
								    V6105
								    W6108
								    (shen/freeze
								     (shen/shen.cut
								      V6104
								      V6105
								      W6108
								      V6107)))))))
						   (shen/if
						    (shen/cons? W6110)
						    (shen/let W6113
							      (shen/shen.lazyderef
							       (shen/hd
								W6110)
							       V6104)
							      (shen/let
							       W6114
							       (shen/freeze
								(shen/let
								 W6115
								 (shen/shen.lazyderef
								  (nthcdr
								   1
								   W6110)
								  V6104)
								 (shen/let
								  W6116
								  (shen/lambda
								   Z6117
								   (shen/internal/apply-higher-order-function
								    W6111
								    (list
								     Z6117)))
								  (shen/if
								   (shen/cons?
								    W6115)
								   (shen/let
								    W6118
								    (shen/hd
								     W6115)
								    (shen/let
								     W6119
								     (shen/shen.lazyderef
								      (nthcdr
								       1
								       W6115)
								      V6104)
								     (shen/let
								      W6120
								      (shen/freeze
								       (shen/internal/apply-higher-order-function
									W6116
									(list
									 W6118)))
								      (shen/if
								       (shen/internal/predicate->shen
									(null
									 W6119))
								       (shen/thaw
									W6120)
								       (shen/if
									(shen/shen.pvar?
									 W6119)
									(shen/shen.bind!
									 W6119
									 nil
									 V6104
									 W6120)
									'false)))))
								   (shen/if
								    (shen/shen.pvar?
								     W6115)
								    (shen/let
								     W6121
								     (shen/shen.newpv
								      V6104)
								     (shen/shen.gc
								      V6104
								      (shen/shen.bind!
								       W6115
								       (list
									W6121)
								       V6104
								       (shen/freeze
									(shen/internal/apply-higher-order-function
									 W6116
									 (list
									  W6121))))))
								    'false)))))
							       (shen/if
								(shen/=
								 W6113
								 '-->)
								(shen/thaw
								 W6114)
								(shen/if
								 (shen/shen.pvar?
								  W6113)
								 (shen/shen.bind!
								  W6113
								  '-->
								  V6104
								  W6114)
								 'false))))
						    (shen/if
						     (shen/shen.pvar?
						      W6110)
						     (shen/let W6122
							       (shen/shen.newpv
								V6104)
							       (shen/shen.gc
								V6104
								(shen/shen.bind!
								 W6110
								 (list
								  '-->
								  W6122)
								 V6104
								 (shen/freeze
								  (shen/internal/apply-higher-order-function
								   W6111
								   (list
								    W6122))))))
						     'false))))
			       'false)
		      (shen/if (shen/= W6109 'false)
			       (shen/let W6123
					 (shen/if
					  (shen/shen.unlocked? V6105)
					  (shen/do (shen/shen.incinfs)
						   (shen/is! V6102
							     V6103
							     V6104
							     V6105
							     W6108
							     V6107))
					  'false)
					 (shen/if
					  (shen/= W6123 'false)
					  (shen/shen.unlock V6105
							    W6108)
					  W6123))
			       W6109))))

(defun shen/shen.variants? (V6124 V6125 V6126 V6127 V6128 V6129 V6130)
  (ignore V6124 V6125 V6126 V6127 V6128 V6129 V6130) (shen/let W6131
							       (shen/if
								(shen/shen.unlocked?
								 V6128)
								(shen/do
								 (shen/shen.incinfs)
								 (shen/is!
								  V6125
								  V6126
								  V6127
								  V6128
								  V6129
								  V6130))
								'false)
							       (shen/if
								(shen/=
								 W6131
								 'false)
								(shen/if
								 (shen/shen.unlocked?
								  V6128)
								 (shen/let
								  W6132
								  (shen/shen.newpv
								   V6127)
								  (shen/shen.gc
								   V6127
								   (shen/do
								    (shen/shen.incinfs)
								    (shen/is
								     W6132
								     (shen/pr
								      (shen/cn
								       "warning: changing the type of "
								       (shen/shen.app
									(shen/shen.deref
									 V6124
									 V6127)
									" may create errors
"
									'shen.a))
								      (shen/stoutput))
								     V6127
								     V6128
								     V6129
								     V6130))))
								 'false)
								W6131)))

(defun shen/shen.prolog-abstraction (V6133)
  (ignore V6133)
  (shen/let W6134 (shen/gensym 'B)
	    (shen/let W6135 (shen/gensym 'L)
		      (shen/let W6136 (shen/gensym 'Key)
				(shen/let W6137 (shen/gensym 'C)
					  (shen/let W6138
						    (shen/gensym 'V)
						    (shen/let W6139
							      (shen/shen.extract-vars
							       V6133)
							      (list
							       'lambda
							       W6138
							       (list
								'lambda
								W6134
								(list
								 'lambda
								 W6135
								 (list
								  'lambda
								  W6136
								  (list
								   'lambda
								   W6137
								   (shen/shen.stpart
								    W6139
								    (list
								     'is!
								     W6138
								     (shen/shen.rcons_form
								      V6133)
								     W6134
								     W6135
								     W6136
								     W6137)
								    W6134)))))))))))))

(defun shen/shen.demod (V6140)
  (ignore V6140)
  (shen/let W6141 (shen/value 'shen.*demodulation-function*)
	    (shen/internal/apply-higher-order-function W6141
						       (list V6140))))

(defun shen/shen.initialise-environment nil
  (shen/do (shen/set 'shen.*history* nil)
	   (shen/do (shen/set 'shen.*tc* 'false)
		    (shen/do
		     (shen/set '*property-vector*
			       (shen/shen.dict 20000))
		     (shen/do
		      (shen/set '*macros*
				(list
				 (append (list 'shen.macros)
					 (shen/lambda X
						      (shen/shen.macros
						       X)))))
		      (shen/do
		       (shen/set 'shen.*source-form-handlers* nil)
		       (shen/do (shen/set 'shen.*gensym* 0)
				(shen/do
				 (shen/set 'shen.*tracking* nil)
				 (shen/do
				  (shen/set 'shen.*profiled* nil)
				  (shen/do
				   (shen/set 'shen.*special*
					     (list '@p '@s '@v 'cons
						   'lambda 'let 'where
						   'set 'open
						   'shen.input-h+
						   'type))
				   (shen/do
				    (shen/set 'shen.*extraspecial* nil)
				    (shen/do
				     (shen/set 'shen.*spy* 'false)
				     (shen/do
				      (shen/set 'shen.*watching*
						'false)
				      (shen/do
				       (shen/set
					'shen.*type-failure-hook*
					'false)
				       (shen/do
					(shen/set
					 'shen.*failure-inferences* 0)
					(shen/do
					 (shen/set 'shen.*datatypes*
						   nil)
					 (shen/do
					  (shen/set
					   'shen.*alldatatypes* nil)
					  (shen/do
					   (shen/set
					    'shen.*shen-type-theory-enabled?*
					    'true)
					   (shen/do
					    (shen/set 'shen.*package*
						      'null)
					    (shen/do
					     (shen/set
					      'shen.*synonyms* nil)
					     (shen/do
					      (shen/set 'shen.*occurs*
							'true)
					      (shen/do
					       (shen/set
						'shen.*factorise?*
						'false)
					       (shen/do
						(shen/set
						 'shen.*maxinferences*
						 1000000)
						(shen/do
						 (shen/set
						  '*maximum-print-sequence-size*
						  20)
						 (shen/do
						  (shen/set
						   'shen.*call* 0)
						  (shen/do
						   (shen/set
						    'shen.*infs* 0)
						   (shen/do
						    (shen/set '*hush*
							      'false)
						    (shen/do
						     (shen/set
						      'shen.*optimise*
						      'false)
						     (shen/do
						      (shen/set
						       '*version*
						       "43.9")
						      (shen/do
						       (shen/set
							'shen.*names*
							nil)
						       (shen/do
							(shen/set
							 'shen.*step*
							 'false)
							(shen/do
							 (shen/set
							  'shen.*it*
							  "")
							 (shen/do
							  (shen/set
							   'shen.*residue*
							   nil)
							  (shen/do
							   (shen/set
							    '*absolute*
							    nil)
							   (shen/do
							    (shen/set
							     'shen.*prolog-memory*
							     1000)
							    (shen/do
							     (shen/set
							      'shen.*loading?*
							      'false)
							     (shen/do
							      (shen/set
							       'shen.*userdefs*
							       nil)
							      (shen/do
							       (shen/set
								'shen.*demodulation-function*
								(shen/lambda
								 X X))
							       (shen/do
								(shen/set
								 'shen.*custom-pattern-compiler*
								 'false)
								(shen/do
								 (shen/set
								  'shen.*custom-pattern-reducer*
								  'false)
								 (shen/do
								  (shen/if
								   (shen/not
								    (shen/bound?
								     '*home-directory*))
								   (shen/set
								    '*home-directory*
								    "")
								   'shen.skip)
								  (shen/do
								   (shen/if
								    (shen/not
								     (shen/bound?
								      '*sterror*))
								    (shen/set
								     '*sterror*
								     (shen/value
								      '*stoutput*))
								    'shen.skip)
								   (shen/do
								    (shen/prolog-memory
								     10000)
								    (shen/do
								     (shen/set
								      'shen.*loading?*
								      'false)
								     (shen/do
								      (shen/shen.initialise-arity-table
								       (list
									'abort
									0
									'absolute
									1
									'absvector?
									1
									'absvector
									1
									'address->
									3
									'adjoin
									2
									'and
									2
									'append
									2
									'arity
									1
									'assoc
									2
									'atom?
									1
									'boolean?
									1
									'bootstrap
									1
									'bound?
									1
									'bind
									6
									'call
									5
									'cd
									1
									'char-stream?
									1
									'compile
									2
									'concat
									2
									'cons
									2
									'cons?
									1
									'cn
									2
									'close
									1
									'datatypes
									0
									'declare
									2
									'destroy
									1
									'difference
									2
									'do
									2
									'element?
									2
									'empty?
									1
									'enable-type-theory
									1
									'external
									1
									'error-to-string
									1
									'eval
									1
									'eval-kl
									1
									'explode
									1
									'external
									1
									'factorise
									1
									'factorise?
									0
									'fail-if
									2
									'fail
									0
									'fix
									2
									'findall
									7
									'foreign
									1
									'fork
									5
									'freeze
									1
									'fresh
									0
									'fst
									1
									'fn
									1
									'function
									1
									'gensym
									1
									'get
									3
									'get-time
									1
									'address->
									3
									'<-address
									2
									'<-vector
									2
									'>
									2
									'>=
									2
									'=
									2
									'hash
									2
									'hd
									1
									'hdv
									1
									'hdstr
									1
									'head
									1
									'hush?
									0
									'hush
									1
									'if
									3
									'include
									1
									'included
									0
									'in-package
									1
									'integer?
									1
									'internal
									1
									'intern
									1
									'inferences
									0
									'input
									1
									'input+
									2
									'implementation
									0
									'include-all-but
									1
									'intersection
									2
									'internal
									1
									'it
									0
									'is
									6
									'is!
									6
									'language
									0
									'length
									1
									'limit
									1
									'lineread
									1
									'list
									1
									'load
									1
									'<
									2
									'<=
									2
									'vector
									1
									'macroexpand
									1
									'map
									2
									'mapcan
									2
									'maxinferences
									1
									'nl
									1
									'not
									1
									'nth
									2
									'n->string
									1
									'number?
									1
									'occurs-check
									1
									'occurrences
									2
									'occurs?
									0
									'occurs-check
									1
									'open
									2
									'optimise
									1
									'optimise?
									0
									'or
									2
									'os
									0
									'package
									3
									'package?
									1
									'port
									0
									'porters
									0
									'pos
									2
									'preclude-all-but
									1
									'print
									1
									'profile
									1
									'shen.print-prolog-vector
									1
									'shen.print-freshterm
									1
									'shen.printF
									1
									'prolog-memory
									1
									'profile-results
									1
									'pr
									2
									'ps
									1
									'preclude
									1
									'preclude-all-but
									1
									'protect
									1
									'put
									4
									'read-file-as-string
									1
									'read-file-as-bytelist
									1
									'read-file
									1
									'read
									1
									'read-byte
									1
									'read-from-string
									1
									'read-from-string-unprocessed
									1
									'read-unit-string
									1
									'receive
									1
									'release
									0
									'shen.register-source-form
									2
									'shen.unregister-source-form
									1
									'remove
									2
									'reverse
									1
									'set
									2
									'simple-error
									1
									'snd
									1
									'specialise
									2
									'spy
									1
									'spy?
									0
									'step
									1
									'step?
									0
									'stinput
									0
									'stoutput
									0
									'str
									1
									'string->n
									1
									'string->symbol
									1
									'string?
									1
									'subst
									3
									'sum
									1
									'symbol?
									1
									'systemf
									1
									'tail
									1
									'tl
									1
									'tc
									1
									'tc?
									0
									'thaw
									1
									'tlstr
									1
									'track
									1
									'tracked
									0
									'trap-error
									2
									'tuple?
									1
									'type
									2
									'return
									5
									'unabsolute
									1
									'undefmacro
									1
									'unput
									3
									'unprofile
									1
									'union
									2
									'untrack
									1
									'undefmacro
									1
									'update-lambda-table
									2
									'userdefs
									0
									'vector
									1
									'vector?
									1
									'vector->
									3
									'value
									1
									'variable?
									1
									'var?
									5
									'version
									0
									'when
									5
									'write-byte
									2
									'write-string
									2
									'write-to-file
									2
									'y-or-n?
									1
									'+
									2
									'*
									2
									'/
									2
									'-
									2
									'==
									2
									'<e>
									1
									'<end>
									1
									'<!>
									1
									'@p
									2
									'@v
									2
									'@s
									2))
								      (shen/do
								       (shen/put
									'shen
									'shen.external-symbols
									(list
									 '!
									 '}
									 '{
									 '-->
									 '<--
									 '&&
									 (shen/intern
									  ":")
									 (shen/intern
									  ";")
									 (shen/intern
									  ":=")
									 (shen/intern
									  ",")
									 '_
									 '*language*
									 '*implementation*
									 '*stinput*
									 '*sterror*
									 '*stoutput*
									 '*home-directory*
									 '*version*
									 '*maximum-print-sequence-size*
									 '*macros*
									 '*os*
									 '*release*
									 '*property-vector*
									 '@v
									 '@p
									 '@s
									 '*port*
									 '*porters*
									 '*hush*
									 '<-
									 '->
									 '<e>
									 '==
									 '=
									 '>=
									 '>
									 '==>
									 '/.
									 '<!>
									 '<end>
									 '$
									 '-
									 '/
									 '*
									 '+
									 '<=
									 '<
									 '>>
									 (shen/vector
									  0)
									 'y-or-n?
									 'write-string
									 'write-to-file
									 'write-byte
									 'where
									 'when
									 'warn
									 'version
									 'verified
									 'variable?
									 'var?
									 'value
									 'vector->
									 '<-vector
									 'vector
									 'vector?
									 'userdefs
									 'u!
									 'update-lambda-table
									 'unspecialise
									 'untrack
									 'unit
									 'unix
									 'union
									 'unput
									 'unprofile
									 'undefmacro
									 'unabsolute
									 'return
									 'type
									 'tuple?
									 'true
									 'trap-error
									 'tracked
									 'track
									 'time
									 'thaw
									 'tc?
									 'tc
									 'tl
									 'tlstr
									 'tlv
									 'tail
									 'systemf
									 'synonyms
									 'system-S?
									 'symbol
									 'symbol?
									 'string->symbol
									 'sum
									 'subst
									 'string?
									 'string->n
									 'stream
									 'string
									 'stinput
									 'sterror
									 'stoutput
									 'step
									 'sqts
									 'spy
									 'specialise
									 'snd
									 'simple-error
									 'set
									 'save
									 'str
									 'run
									 'reverse
									 'retract
									 'remove
									 'release
									 'read
									 'receive
									 'read-file
									 'read-file-as-bytelist
									 'read-file-as-string
									 'read-byte
									 'read-from-string
									 'read-from-string-unprocessed
									 'read-unit-string
									 'package?
									 'put
									 'preclude
									 'preclude-all-but
									 'ps
									 'prolog?
									 'protect
									 'profile-results
									 'profile
									 'prolog-memory
									 'print
									 'pr
									 'pos
									 'porters
									 'port
									 'package
									 'output
									 'out
									 'os
									 'or
									 'optimise
									 'optimise?
									 'open
									 'occurrences
									 'occurs-check
									 'occurs?
									 'n->string
									 'number?
									 'number
									 'null
									 'nth
									 'not
									 'nl
									 'mode
									 'macroexpand
									 'maxinferences
									 'mapcan
									 'map
									 'make-string
									 'load
									 'loaded
									 'list
									 'lineread
									 'limit
									 'length
									 'let
									 'lazy
									 'lambda
									 'language
									 'is
									 'intersection
									 'inferences
									 'intern
									 'integer?
									 'input
									 'input+
									 'inline
									 'included
									 'include
									 'include-all-but
									 'it
									 'is
									 'is!
									 'in
									 'in-package
									 'internal
									 'implementation
									 'if
									 'hush?
									 'hush
									 'head
									 'hd
									 'hdv
									 'hdstr
									 'hash
									 'get
									 'get-time
									 'gensym
									 'fn
									 'function
									 'fst
									 'freeze
									 'fresh
									 'fork
									 'foreign
									 'fix
									 'file
									 'fail
									 'fail-if
									 'factorise
									 'factorise?
									 'findall
									 'false
									 'enable-type-theory
									 'explode
									 'external
									 'exception
									 'eval-kl
									 'eval
									 'error-to-string
									 'error
									 'empty?
									 'element?
									 'do
									 'difference
									 'destroy
									 'defun
									 'define
									 'defmacro
									 'defcc
									 'defprolog
									 'declare
									 'datatype
									 'datatypes
									 'ctxt
									 'cn
									 'cons?
									 'cons
									 'cond
									 'concat
									 'compile
									 'cd
									 'cases
									 'call
									 'char-stream?
									 'close
									 'bind
									 'bound?
									 'boolean?
									 'boolean
									 'bootstrap
									 (shen/intern
									  "bar!")
									 'spy?
									 'step?
									 'atom?
									 'asserta
									 'assertz
									 'assoc
									 'arity
									 'append
									 'and
									 'adjoin
									 '<-address
									 'address->
									 'absvector?
									 'absvector
									 'absolute
									 'abort)
									(shen/value
									 '*property-vector*))
								       (shen/set
									'shen.*empty-absvector*
									(shen/absvector
									 0))))))))))))))))))))))))))))))))))))))))))))))))

(defun shen/shen.initialise-signedfuncs nil
  (shen/do (shen/set 'shen.*sigf* nil)
	   (shen/do
	    (shen/set 'shen.*sigf*
		      (shen/shen.assoc-> 'shen.register-source-form
					 (shen/lambda V6146
						      (shen/lambda
						       B6142
						       (shen/lambda
							L6143
							(shen/lambda
							 Key6144
							 (shen/lambda
							  C6145
							  (shen/let A
								    (shen/shen.newpv
								     B6142)
								    (shen/shen.gc
								     B6142
								     (shen/let
								      B
								      (shen/shen.newpv
								       B6142)
								      (shen/shen.gc
								       B6142
								       (shen/is!
									V6146
									(list
									 'symbol
									 '-->
									 (list
									  (list
									   A
									   '-->
									   (list
									    'list
									    B))
									  '-->
									  'symbol))
									B6142
									L6143
									Key6144
									C6145))))))))))
					 (shen/value 'shen.*sigf*)))
	    (shen/do
	     (shen/set 'shen.*sigf*
		       (shen/shen.assoc-> 'shen.unregister-source-form
					  (shen/lambda V6151
						       (shen/lambda
							B6147
							(shen/lambda
							 L6148
							 (shen/lambda
							  Key6149
							  (shen/lambda
							   C6150
							   (shen/is!
							    V6151
							    (list
							     'symbol
							     '-->
							     'symbol)
							    B6147
							    L6148
							    Key6149
							    C6150))))))
					  (shen/value 'shen.*sigf*)))
	     (shen/do
	      (shen/set 'shen.*sigf*
			(shen/shen.assoc-> 'abort
					   (shen/lambda V6156
							(shen/lambda
							 B6152
							 (shen/lambda
							  L6153
							  (shen/lambda
							   Key6154
							   (shen/lambda
							    C6155
							    (shen/let
							     A
							     (shen/shen.newpv
							      B6152)
							     (shen/shen.gc
							      B6152
							      (shen/is!
							       V6156
							       (list
								'--> A)
							       B6152
							       L6153
							       Key6154
							       C6155))))))))
					   (shen/value 'shen.*sigf*)))
	      (shen/do
	       (shen/set 'shen.*sigf*
			 (shen/shen.assoc-> 'absolute
					    (shen/lambda V6161
							 (shen/lambda
							  B6157
							  (shen/lambda
							   L6158
							   (shen/lambda
							    Key6159
							    (shen/lambda
							     C6160
							     (shen/is!
							      V6161
							      (list
							       'string
							       '-->
							       (list
								'list
								'string))
							      B6157
							      L6158
							      Key6159
							      C6160))))))
					    (shen/value 'shen.*sigf*)))
	       (shen/do
		(shen/set 'shen.*sigf*
			  (shen/shen.assoc-> 'absvector?
					     (shen/lambda V6166
							  (shen/lambda
							   B6162
							   (shen/lambda
							    L6163
							    (shen/lambda
							     Key6164
							     (shen/lambda
							      C6165
							      (shen/let
							       A
							       (shen/shen.newpv
								B6162)
							       (shen/shen.gc
								B6162
								(shen/is!
								 V6166
								 (list
								  A
								  '-->
								  'boolean)
								 B6162
								 L6163
								 Key6164
								 C6165))))))))
					     (shen/value 'shen.*sigf*)))
		(shen/do
		 (shen/set 'shen.*sigf*
			   (shen/shen.assoc-> 'adjoin
					      (shen/lambda V6172
							   (shen/lambda
							    B6168
							    (shen/lambda
							     L6169
							     (shen/lambda
							      Key6170
							      (shen/lambda
							       C6171
							       (shen/let
								A
								(shen/shen.newpv
								 B6168)
								(shen/shen.gc
								 B6168
								 (shen/is!
								  V6172
								  (list
								   A
								   '-->
								   (list
								    (list
								     'list
								     A)
								    '-->
								    (list
								     'list
								     A)))
								  B6168
								  L6169
								  Key6170
								  C6171))))))))
					      (shen/value 'shen.*sigf*)))
		 (shen/do
		  (shen/set 'shen.*sigf*
			    (shen/shen.assoc-> 'and
					       (shen/lambda V6177
							    (shen/lambda
							     B6173
							     (shen/lambda
							      L6174
							      (shen/lambda
							       Key6175
							       (shen/lambda
								C6176
								(shen/is!
								 V6177
								 (list
								  'boolean
								  '-->
								  (list
								   'boolean
								   '-->
								   'boolean))
								 B6173
								 L6174
								 Key6175
								 C6176))))))
					       (shen/value
						'shen.*sigf*)))
		  (shen/do
		   (shen/set 'shen.*sigf*
			     (shen/shen.assoc-> 'shen.app
						(shen/lambda V6182
							     (shen/lambda
							      B6178
							      (shen/lambda
							       L6179
							       (shen/lambda
								Key6180
								(shen/lambda
								 C6181
								 (shen/let
								  A
								  (shen/shen.newpv
								   B6178)
								  (shen/shen.gc
								   B6178
								   (shen/is!
								    V6182
								    (list
								     A
								     '-->
								     (list
								      'string
								      '-->
								      (list
								       'symbol
								       '-->
								       'string)))
								    B6178
								    L6179
								    Key6180
								    C6181))))))))
						(shen/value
						 'shen.*sigf*)))
		   (shen/do
		    (shen/set 'shen.*sigf*
			      (shen/shen.assoc-> 'append
						 (shen/lambda V6189
							      (shen/lambda
							       B6185
							       (shen/lambda
								L6186
								(shen/lambda
								 Key6187
								 (shen/lambda
								  C6188
								  (shen/let
								   A
								   (shen/shen.newpv
								    B6185)
								   (shen/shen.gc
								    B6185
								    (shen/is!
								     V6189
								     (list
								      (list
								       'list
								       A)
								      '-->
								      (list
								       (list
									'list
									A)
								       '-->
								       (list
									'list
									A)))
								     B6185
								     L6186
								     Key6187
								     C6188))))))))
						 (shen/value
						  'shen.*sigf*)))
		    (shen/do
		     (shen/set 'shen.*sigf*
			       (shen/shen.assoc-> 'arity
						  (shen/lambda V6194
							       (shen/lambda
								B6190
								(shen/lambda
								 L6191
								 (shen/lambda
								  Key6192
								  (shen/lambda
								   C6193
								   (shen/let
								    A
								    (shen/shen.newpv
								     B6190)
								    (shen/shen.gc
								     B6190
								     (shen/is!
								      V6194
								      (list
								       A
								       '-->
								       'number)
								      B6190
								      L6191
								      Key6192
								      C6193))))))))
						  (shen/value
						   'shen.*sigf*)))
		     (shen/do
		      (shen/set 'shen.*sigf*
				(shen/shen.assoc-> 'assoc
						   (shen/lambda V6200
								(shen/lambda
								 B6196
								 (shen/lambda
								  L6197
								  (shen/lambda
								   Key6198
								   (shen/lambda
								    C6199
								    (shen/let
								     A
								     (shen/shen.newpv
								      B6196)
								     (shen/shen.gc
								      B6196
								      (shen/is!
								       V6200
								       (list
									A
									'-->
									(list
									 (list
									  'list
									  (list
									   'list
									   A))
									 '-->
									 (list
									  'list
									  A)))
								       B6196
								       L6197
								       Key6198
								       C6199))))))))
						   (shen/value
						    'shen.*sigf*)))
		      (shen/do
		       (shen/set 'shen.*sigf*
				 (shen/shen.assoc-> 'atom?
						    (shen/lambda V6205
								 (shen/lambda
								  B6201
								  (shen/lambda
								   L6202
								   (shen/lambda
								    Key6203
								    (shen/lambda
								     C6204
								     (shen/let
								      A
								      (shen/shen.newpv
								       B6201)
								      (shen/shen.gc
								       B6201
								       (shen/is!
									V6205
									(list
									 A
									 '-->
									 'boolean)
									B6201
									L6202
									Key6203
									C6204))))))))
						    (shen/value
						     'shen.*sigf*)))
		       (shen/do
			(shen/set 'shen.*sigf*
				  (shen/shen.assoc-> 'boolean?
						     (shen/lambda
						      V6210
						      (shen/lambda
						       B6206
						       (shen/lambda
							L6207
							(shen/lambda
							 Key6208
							 (shen/lambda
							  C6209
							  (shen/let A
								    (shen/shen.newpv
								     B6206)
								    (shen/shen.gc
								     B6206
								     (shen/is!
								      V6210
								      (list
								       A
								       '-->
								       'boolean)
								      B6206
								      L6207
								      Key6208
								      C6209))))))))
						     (shen/value
						      'shen.*sigf*)))
			(shen/do
			 (shen/set 'shen.*sigf*
				   (shen/shen.assoc-> 'bootstrap
						      (shen/lambda
						       V6215
						       (shen/lambda
							B6211
							(shen/lambda
							 L6212
							 (shen/lambda
							  Key6213
							  (shen/lambda
							   C6214
							   (shen/is!
							    V6215
							    (list
							     'string
							     '-->
							     'string)
							    B6211
							    L6212
							    Key6213
							    C6214))))))
						      (shen/value
						       'shen.*sigf*)))
			 (shen/do
			  (shen/set 'shen.*sigf*
				    (shen/shen.assoc-> 'bound?
						       (shen/lambda
							V6220
							(shen/lambda
							 B6216
							 (shen/lambda
							  L6217
							  (shen/lambda
							   Key6218
							   (shen/lambda
							    C6219
							    (shen/is!
							     V6220
							     (list
							      'symbol
							      '-->
							      'boolean)
							     B6216
							     L6217
							     Key6218
							     C6219))))))
						       (shen/value
							'shen.*sigf*)))
			  (shen/do
			   (shen/set 'shen.*sigf*
				     (shen/shen.assoc-> 'shen.ccons?
							(shen/lambda
							 V6225
							 (shen/lambda
							  B6221
							  (shen/lambda
							   L6222
							   (shen/lambda
							    Key6223
							    (shen/lambda
							     C6224
							     (shen/let
							      A
							      (shen/shen.newpv
							       B6221)
							      (shen/shen.gc
							       B6221
							       (shen/is!
								V6225
								(list
								 (list
								  'list
								  A)
								 '-->
								 'boolean)
								B6221
								L6222
								Key6223
								C6224))))))))
							(shen/value
							 'shen.*sigf*)))
			   (shen/do
			    (shen/set 'shen.*sigf*
				      (shen/shen.assoc-> 'cd
							 (shen/lambda
							  V6230
							  (shen/lambda
							   B6226
							   (shen/lambda
							    L6227
							    (shen/lambda
							     Key6228
							     (shen/lambda
							      C6229
							      (shen/is!
							       V6230
							       (list
								'string
								'-->
								'string)
							       B6226
							       L6227
							       Key6228
							       C6229))))))
							 (shen/value
							  'shen.*sigf*)))
			    (shen/do
			     (shen/set 'shen.*sigf*
				       (shen/shen.assoc-> 'close
							  (shen/lambda
							   V6236
							   (shen/lambda
							    B6232
							    (shen/lambda
							     L6233
							     (shen/lambda
							      Key6234
							      (shen/lambda
							       C6235
							       (shen/let
								A
								(shen/shen.newpv
								 B6232)
								(shen/shen.gc
								 B6232
								 (shen/let
								  B
								  (shen/shen.newpv
								   B6232)
								  (shen/shen.gc
								   B6232
								   (shen/is!
								    V6236
								    (list
								     (list
								      'stream
								      A)
								     '-->
								     (list
								      'list
								      B))
								    B6232
								    L6233
								    Key6234
								    C6235))))))))))
							  (shen/value
							   'shen.*sigf*)))
			     (shen/do
			      (shen/set 'shen.*sigf*
					(shen/shen.assoc-> 'cn
							   (shen/lambda
							    V6241
							    (shen/lambda
							     B6237
							     (shen/lambda
							      L6238
							      (shen/lambda
							       Key6239
							       (shen/lambda
								C6240
								(shen/is!
								 V6241
								 (list
								  'string
								  '-->
								  (list
								   'string
								   '-->
								   'string))
								 B6237
								 L6238
								 Key6239
								 C6240))))))
							   (shen/value
							    'shen.*sigf*)))
			      (shen/do
			       (shen/set 'shen.*sigf*
					 (shen/shen.assoc->
					  'char-stream?
					  (shen/lambda V6246
						       (shen/lambda
							B6242
							(shen/lambda
							 L6243
							 (shen/lambda
							  Key6244
							  (shen/lambda
							   C6245
							   (shen/let A
								     (shen/shen.newpv
								      B6242)
								     (shen/shen.gc
								      B6242
								      (shen/is!
								       V6246
								       (list
									(list
									 'stream
									 A)
									'-->
									'boolean)
								       B6242
								       L6243
								       Key6244
								       C6245))))))))
					  (shen/value 'shen.*sigf*)))
			       (shen/do
				(shen/set 'shen.*sigf*
					  (shen/shen.assoc-> 'compile
							     (shen/lambda
							      V6253
							      (shen/lambda
							       B6249
							       (shen/lambda
								L6250
								(shen/lambda
								 Key6251
								 (shen/lambda
								  C6252
								  (shen/let
								   A
								   (shen/shen.newpv
								    B6249)
								   (shen/shen.gc
								    B6249
								    (shen/let
								     B
								     (shen/shen.newpv
								      B6249)
								     (shen/shen.gc
								      B6249
								      (shen/is!
								       V6253
								       (list
									(list
									 (list
									  'list
									  A)
									 '-->
									 (list
									  'str
									  (list
									   'list
									   A)
									  B))
									'-->
									(list
									 (list
									  'list
									  A)
									 '-->
									 B))
								       B6249
								       L6250
								       Key6251
								       C6252))))))))))
							     (shen/value
							      'shen.*sigf*)))
				(shen/do
				 (shen/set 'shen.*sigf*
					   (shen/shen.assoc-> 'cons?
							      (shen/lambda
							       V6258
							       (shen/lambda
								B6254
								(shen/lambda
								 L6255
								 (shen/lambda
								  Key6256
								  (shen/lambda
								   C6257
								   (shen/let
								    A
								    (shen/shen.newpv
								     B6254)
								    (shen/shen.gc
								     B6254
								     (shen/is!
								      V6258
								      (list
								       A
								       '-->
								       'boolean)
								      B6254
								      L6255
								      Key6256
								      C6257))))))))
							      (shen/value
							       'shen.*sigf*)))
				 (shen/do
				  (shen/set 'shen.*sigf*
					    (shen/shen.assoc->
					     'datatypes
					     (shen/lambda V6263
							  (shen/lambda
							   B6259
							   (shen/lambda
							    L6260
							    (shen/lambda
							     Key6261
							     (shen/lambda
							      C6262
							      (shen/is!
							       V6263
							       (list
								'-->
								(list
								 'list
								 'symbol))
							       B6259
							       L6260
							       Key6261
							       C6262))))))
					     (shen/value 'shen.*sigf*)))
				  (shen/do
				   (shen/set 'shen.*sigf*
					     (shen/shen.assoc->
					      'destroy
					      (shen/lambda V6268
							   (shen/lambda
							    B6264
							    (shen/lambda
							     L6265
							     (shen/lambda
							      Key6266
							      (shen/lambda
							       C6267
							       (shen/is!
								V6268
								(list
								 'symbol
								 '-->
								 'symbol)
								B6264
								L6265
								Key6266
								C6267))))))
					      (shen/value 'shen.*sigf*)))
				   (shen/do
				    (shen/set 'shen.*sigf*
					      (shen/shen.assoc->
					       'difference
					       (shen/lambda V6275
							    (shen/lambda
							     B6271
							     (shen/lambda
							      L6272
							      (shen/lambda
							       Key6273
							       (shen/lambda
								C6274
								(shen/let
								 A
								 (shen/shen.newpv
								  B6271)
								 (shen/shen.gc
								  B6271
								  (shen/is!
								   V6275
								   (list
								    (list
								     'list
								     A)
								    '-->
								    (list
								     (list
								      'list
								      A)
								     '-->
								     (list
								      'list
								      A)))
								   B6271
								   L6272
								   Key6273
								   C6274))))))))
					       (shen/value
						'shen.*sigf*)))
				    (shen/do
				     (shen/set 'shen.*sigf*
					       (shen/shen.assoc-> 'do
								  (shen/lambda
								   V6280
								   (shen/lambda
								    B6276
								    (shen/lambda
								     L6277
								     (shen/lambda
								      Key6278
								      (shen/lambda
								       C6279
								       (shen/let
									A
									(shen/shen.newpv
									 B6276)
									(shen/shen.gc
									 B6276
									 (shen/let
									  B
									  (shen/shen.newpv
									   B6276)
									  (shen/shen.gc
									   B6276
									   (shen/is!
									    V6280
									    (list
									     A
									     '-->
									     (list
									      B
									      '-->
									      B))
									    B6276
									    L6277
									    Key6278
									    C6279))))))))))
								  (shen/value
								   'shen.*sigf*)))
				     (shen/do
				      (shen/set 'shen.*sigf*
						(shen/shen.assoc->
						 '<e>
						 (shen/lambda V6287
							      (shen/lambda
							       B6283
							       (shen/lambda
								L6284
								(shen/lambda
								 Key6285
								 (shen/lambda
								  C6286
								  (shen/let
								   A
								   (shen/shen.newpv
								    B6283)
								   (shen/shen.gc
								    B6283
								    (shen/let
								     B
								     (shen/shen.newpv
								      B6283)
								     (shen/shen.gc
								      B6283
								      (shen/is!
								       V6287
								       (list
									(list
									 'list
									 A)
									'-->
									(list
									 'str
									 (list
									  'list
									  A)
									 (list
									  'list
									  B)))
								       B6283
								       L6284
								       Key6285
								       C6286))))))))))
						 (shen/value
						  'shen.*sigf*)))
				      (shen/do
				       (shen/set 'shen.*sigf*
						 (shen/shen.assoc->
						  '<!>
						  (shen/lambda V6294
							       (shen/lambda
								B6290
								(shen/lambda
								 L6291
								 (shen/lambda
								  Key6292
								  (shen/lambda
								   C6293
								   (shen/let
								    B
								    (shen/shen.newpv
								     B6290)
								    (shen/shen.gc
								     B6290
								     (shen/let
								      A
								      (shen/shen.newpv
								       B6290)
								      (shen/shen.gc
								       B6290
								       (shen/is!
									V6294
									(list
									 (list
									  'list
									  A)
									 '-->
									 (list
									  'str
									  (list
									   'list
									   B)
									  (list
									   'list
									   A)))
									B6290
									L6291
									Key6292
									C6293))))))))))
						  (shen/value
						   'shen.*sigf*)))
				       (shen/do
					(shen/set 'shen.*sigf*
						  (shen/shen.assoc->
						   '<end>
						   (shen/lambda V6301
								(shen/lambda
								 B6297
								 (shen/lambda
								  L6298
								  (shen/lambda
								   Key6299
								   (shen/lambda
								    C6300
								    (shen/let
								     A
								     (shen/shen.newpv
								      B6297)
								     (shen/shen.gc
								      B6297
								      (shen/let
								       B
								       (shen/shen.newpv
									B6297)
								       (shen/shen.gc
									B6297
									(shen/is!
									 V6301
									 (list
									  (list
									   'list
									   A)
									  '-->
									  (list
									   'str
									   (list
									    'list
									    A)
									   (list
									    'list
									    B)))
									 B6297
									 L6298
									 Key6299
									 C6300))))))))))
						   (shen/value
						    'shen.*sigf*)))
					(shen/do
					 (shen/set 'shen.*sigf*
						   (shen/shen.assoc->
						    'shen.parse-failure?
						    (shen/lambda V6306
								 (shen/lambda
								  B6302
								  (shen/lambda
								   L6303
								   (shen/lambda
								    Key6304
								    (shen/lambda
								     C6305
								     (shen/let
								      A
								      (shen/shen.newpv
								       B6302)
								      (shen/shen.gc
								       B6302
								       (shen/let
									B
									(shen/shen.newpv
									 B6302)
									(shen/shen.gc
									 B6302
									 (shen/is!
									  V6306
									  (list
									   (list
									    'str
									    (list
									     'list
									     A)
									    B)
									   '-->
									   'boolean)
									  B6302
									  L6303
									  Key6304
									  C6305))))))))))
						    (shen/value
						     'shen.*sigf*)))
					 (shen/do
					  (shen/set 'shen.*sigf*
						    (shen/shen.assoc->
						     'shen.parse-failure
						     (shen/lambda
						      V6311
						      (shen/lambda
						       B6307
						       (shen/lambda
							L6308
							(shen/lambda
							 Key6309
							 (shen/lambda
							  C6310
							  (shen/let A
								    (shen/shen.newpv
								     B6307)
								    (shen/shen.gc
								     B6307
								     (shen/let
								      B
								      (shen/shen.newpv
								       B6307)
								      (shen/shen.gc
								       B6307
								       (shen/is!
									V6311
									(list
									 '-->
									 (list
									  'str
									  (list
									   'list
									   A)
									  B))
									B6307
									L6308
									Key6309
									C6310))))))))))
						     (shen/value
						      'shen.*sigf*)))
					  (shen/do
					   (shen/set 'shen.*sigf*
						     (shen/shen.assoc->
						      'shen.<-out
						      (shen/lambda
						       V6316
						       (shen/lambda
							B6312
							(shen/lambda
							 L6313
							 (shen/lambda
							  Key6314
							  (shen/lambda
							   C6315
							   (shen/let A
								     (shen/shen.newpv
								      B6312)
								     (shen/shen.gc
								      B6312
								      (shen/let
								       B
								       (shen/shen.newpv
									B6312)
								       (shen/shen.gc
									B6312
									(shen/is!
									 V6316
									 (list
									  (list
									   'str
									   (list
									    'list
									    A)
									   B)
									  '-->
									  B)
									 B6312
									 L6313
									 Key6314
									 C6315))))))))))
						      (shen/value
						       'shen.*sigf*)))
					   (shen/do
					    (shen/set 'shen.*sigf*
						      (shen/shen.assoc->
						       'shen.in->
						       (shen/lambda
							V6322
							(shen/lambda
							 B6318
							 (shen/lambda
							  L6319
							  (shen/lambda
							   Key6320
							   (shen/lambda
							    C6321
							    (shen/let
							     B
							     (shen/shen.newpv
							      B6318)
							     (shen/shen.gc
							      B6318
							      (shen/let
							       A
							       (shen/shen.newpv
								B6318)
							       (shen/shen.gc
								B6318
								(shen/is!
								 V6322
								 (list
								  (list
								   'str
								   (list
								    'list
								    A)
								   B)
								  '-->
								  (list
								   'list
								   A))
								 B6318
								 L6319
								 Key6320
								 C6321))))))))))
						       (shen/value
							'shen.*sigf*)))
					    (shen/do
					     (shen/set 'shen.*sigf*
						       (shen/shen.assoc->
							'shen.comb
							(shen/lambda
							 V6328
							 (shen/lambda
							  B6324
							  (shen/lambda
							   L6325
							   (shen/lambda
							    Key6326
							    (shen/lambda
							     C6327
							     (shen/let
							      A
							      (shen/shen.newpv
							       B6324)
							      (shen/shen.gc
							       B6324
							       (shen/let
								B
								(shen/shen.newpv
								 B6324)
								(shen/shen.gc
								 B6324
								 (shen/is!
								  V6328
								  (list
								   (list
								    'list
								    A)
								   '-->
								   (list
								    B
								    '-->
								    (list
								     'str
								     (list
								      'list
								      A)
								     B)))
								  B6324
								  L6325
								  Key6326
								  C6327))))))))))
							(shen/value
							 'shen.*sigf*)))
					     (shen/do
					      (shen/set 'shen.*sigf*
							(shen/shen.assoc->
							 'element?
							 (shen/lambda
							  V6333
							  (shen/lambda
							   B6329
							   (shen/lambda
							    L6330
							    (shen/lambda
							     Key6331
							     (shen/lambda
							      C6332
							      (shen/let
							       A
							       (shen/shen.newpv
								B6329)
							       (shen/shen.gc
								B6329
								(shen/is!
								 V6333
								 (list
								  A
								  '-->
								  (list
								   (list
								    'list
								    A)
								   '-->
								   'boolean))
								 B6329
								 L6330
								 Key6331
								 C6332))))))))
							 (shen/value
							  'shen.*sigf*)))
					      (shen/do
					       (shen/set 'shen.*sigf*
							 (shen/shen.assoc->
							  'empty?
							  (shen/lambda
							   V6338
							   (shen/lambda
							    B6334
							    (shen/lambda
							     L6335
							     (shen/lambda
							      Key6336
							      (shen/lambda
							       C6337
							       (shen/let
								A
								(shen/shen.newpv
								 B6334)
								(shen/shen.gc
								 B6334
								 (shen/is!
								  V6338
								  (list
								   A
								   '-->
								   'boolean)
								  B6334
								  L6335
								  Key6336
								  C6337))))))))
							  (shen/value
							   'shen.*sigf*)))
					       (shen/do
						(shen/set 'shen.*sigf*
							  (shen/shen.assoc->
							   'enable-type-theory
							   (shen/lambda
							    V6343
							    (shen/lambda
							     B6339
							     (shen/lambda
							      L6340
							      (shen/lambda
							       Key6341
							       (shen/lambda
								C6342
								(shen/is!
								 V6343
								 (list
								  'symbol
								  '-->
								  'boolean)
								 B6339
								 L6340
								 Key6341
								 C6342))))))
							   (shen/value
							    'shen.*sigf*)))
						(shen/do
						 (shen/set
						  'shen.*sigf*
						  (shen/shen.assoc->
						   'external
						   (shen/lambda V6348
								(shen/lambda
								 B6344
								 (shen/lambda
								  L6345
								  (shen/lambda
								   Key6346
								   (shen/lambda
								    C6347
								    (shen/is!
								     V6348
								     (list
								      'symbol
								      '-->
								      (list
								       'list
								       'symbol))
								     B6344
								     L6345
								     Key6346
								     C6347))))))
						   (shen/value
						    'shen.*sigf*)))
						 (shen/do
						  (shen/set
						   'shen.*sigf*
						   (shen/shen.assoc->
						    'error-to-string
						    (shen/lambda V6353
								 (shen/lambda
								  B6349
								  (shen/lambda
								   L6350
								   (shen/lambda
								    Key6351
								    (shen/lambda
								     C6352
								     (shen/is!
								      V6353
								      (list
								       'exception
								       '-->
								       'string)
								      B6349
								      L6350
								      Key6351
								      C6352))))))
						    (shen/value
						     'shen.*sigf*)))
						  (shen/do
						   (shen/set
						    'shen.*sigf*
						    (shen/shen.assoc->
						     'explode
						     (shen/lambda
						      V6358
						      (shen/lambda
						       B6354
						       (shen/lambda
							L6355
							(shen/lambda
							 Key6356
							 (shen/lambda
							  C6357
							  (shen/let A
								    (shen/shen.newpv
								     B6354)
								    (shen/shen.gc
								     B6354
								     (shen/is!
								      V6358
								      (list
								       A
								       '-->
								       (list
									'list
									'string))
								      B6354
								      L6355
								      Key6356
								      C6357))))))))
						     (shen/value
						      'shen.*sigf*)))
						   (shen/do
						    (shen/set
						     'shen.*sigf*
						     (shen/shen.assoc->
						      'factorise
						      (shen/lambda
						       V6363
						       (shen/lambda
							B6359
							(shen/lambda
							 L6360
							 (shen/lambda
							  Key6361
							  (shen/lambda
							   C6362
							   (shen/is!
							    V6363
							    (list
							     'symbol
							     '-->
							     'symbol)
							    B6359
							    L6360
							    Key6361
							    C6362))))))
						      (shen/value
						       'shen.*sigf*)))
						    (shen/do
						     (shen/set
						      'shen.*sigf*
						      (shen/shen.assoc->
						       'factorise?
						       (shen/lambda
							V6368
							(shen/lambda
							 B6364
							 (shen/lambda
							  L6365
							  (shen/lambda
							   Key6366
							   (shen/lambda
							    C6367
							    (shen/is!
							     V6368
							     (list
							      '-->
							      'boolean)
							     B6364
							     L6365
							     Key6366
							     C6367))))))
						       (shen/value
							'shen.*sigf*)))
						     (shen/do
						      (shen/set
						       'shen.*sigf*
						       (shen/shen.assoc->
							'fail
							(shen/lambda
							 V6373
							 (shen/lambda
							  B6369
							  (shen/lambda
							   L6370
							   (shen/lambda
							    Key6371
							    (shen/lambda
							     C6372
							     (shen/is!
							      V6373
							      (list
							       '-->
							       'symbol)
							      B6369
							      L6370
							      Key6371
							      C6372))))))
							(shen/value
							 'shen.*sigf*)))
						      (shen/do
						       (shen/set
							'shen.*sigf*
							(shen/shen.assoc->
							 'fix
							 (shen/lambda
							  V6379
							  (shen/lambda
							   B6375
							   (shen/lambda
							    L6376
							    (shen/lambda
							     Key6377
							     (shen/lambda
							      C6378
							      (shen/let
							       A
							       (shen/shen.newpv
								B6375)
							       (shen/shen.gc
								B6375
								(shen/is!
								 V6379
								 (list
								  (list
								   A
								   '-->
								   A)
								  '-->
								  (list
								   A
								   '-->
								   A))
								 B6375
								 L6376
								 Key6377
								 C6378))))))))
							 (shen/value
							  'shen.*sigf*)))
						       (shen/do
							(shen/set
							 'shen.*sigf*
							 (shen/shen.assoc->
							  'freeze
							  (shen/lambda
							   V6384
							   (shen/lambda
							    B6380
							    (shen/lambda
							     L6381
							     (shen/lambda
							      Key6382
							      (shen/lambda
							       C6383
							       (shen/let
								A
								(shen/shen.newpv
								 B6380)
								(shen/shen.gc
								 B6380
								 (shen/is!
								  V6384
								  (list
								   A
								   '-->
								   (list
								    'lazy
								    A))
								  B6380
								  L6381
								  Key6382
								  C6383))))))))
							  (shen/value
							   'shen.*sigf*)))
							(shen/do
							 (shen/set
							  'shen.*sigf*
							  (shen/shen.assoc->
							   'fst
							   (shen/lambda
							    V6389
							    (shen/lambda
							     B6385
							     (shen/lambda
							      L6386
							      (shen/lambda
							       Key6387
							       (shen/lambda
								C6388
								(shen/let
								 B
								 (shen/shen.newpv
								  B6385)
								 (shen/shen.gc
								  B6385
								  (shen/let
								   A
								   (shen/shen.newpv
								    B6385)
								   (shen/shen.gc
								    B6385
								    (shen/is!
								     V6389
								     (list
								      (list
								       A
								       '*
								       B)
								      '-->
								      A)
								     B6385
								     L6386
								     Key6387
								     C6388))))))))))
							   (shen/value
							    'shen.*sigf*)))
							 (shen/do
							  (shen/set
							   'shen.*sigf*
							   (shen/shen.assoc->
							    'gensym
							    (shen/lambda
							     V6394
							     (shen/lambda
							      B6390
							      (shen/lambda
							       L6391
							       (shen/lambda
								Key6392
								(shen/lambda
								 C6393
								 (shen/is!
								  V6394
								  (list
								   'symbol
								   '-->
								   'symbol)
								  B6390
								  L6391
								  Key6392
								  C6393))))))
							    (shen/value
							     'shen.*sigf*)))
							  (shen/do
							   (shen/set
							    'shen.*sigf*
							    (shen/shen.assoc->
							     'shen.hds=?
							     (shen/lambda
							      V6400
							      (shen/lambda
							       B6396
							       (shen/lambda
								L6397
								(shen/lambda
								 Key6398
								 (shen/lambda
								  C6399
								  (shen/let
								   A
								   (shen/shen.newpv
								    B6396)
								   (shen/shen.gc
								    B6396
								    (shen/is!
								     V6400
								     (list
								      (list
								       'list
								       A)
								      '-->
								      (list
								       A
								       '-->
								       'boolean))
								     B6396
								     L6397
								     Key6398
								     C6399))))))))
							     (shen/value
							      'shen.*sigf*)))
							   (shen/do
							    (shen/set
							     'shen.*sigf*
							     (shen/shen.assoc->
							      'hush
							      (shen/lambda
							       V6405
							       (shen/lambda
								B6401
								(shen/lambda
								 L6402
								 (shen/lambda
								  Key6403
								  (shen/lambda
								   C6404
								   (shen/is!
								    V6405
								    (list
								     'symbol
								     '-->
								     'boolean)
								    B6401
								    L6402
								    Key6403
								    C6404))))))
							      (shen/value
							       'shen.*sigf*)))
							    (shen/do
							     (shen/set
							      'shen.*sigf*
							      (shen/shen.assoc->
							       'hush?
							       (shen/lambda
								V6410
								(shen/lambda
								 B6406
								 (shen/lambda
								  L6407
								  (shen/lambda
								   Key6408
								   (shen/lambda
								    C6409
								    (shen/is!
								     V6410
								     (list
								      '-->
								      'boolean)
								     B6406
								     L6407
								     Key6408
								     C6409))))))
							       (shen/value
								'shen.*sigf*)))
							     (shen/do
							      (shen/set
							       'shen.*sigf*
							       (shen/shen.assoc->
								'<-vector
								(shen/lambda
								 V6416
								 (shen/lambda
								  B6412
								  (shen/lambda
								   L6413
								   (shen/lambda
								    Key6414
								    (shen/lambda
								     C6415
								     (shen/let
								      A
								      (shen/shen.newpv
								       B6412)
								      (shen/shen.gc
								       B6412
								       (shen/is!
									V6416
									(list
									 (list
									  'vector
									  A)
									 '-->
									 (list
									  'number
									  '-->
									  A))
									B6412
									L6413
									Key6414
									C6415))))))))
								(shen/value
								 'shen.*sigf*)))
							      (shen/do
							       (shen/set
								'shen.*sigf*
								(shen/shen.assoc->
								 'vector->
								 (shen/lambda
								  V6422
								  (shen/lambda
								   B6418
								   (shen/lambda
								    L6419
								    (shen/lambda
								     Key6420
								     (shen/lambda
								      C6421
								      (shen/let
								       A
								       (shen/shen.newpv
									B6418)
								       (shen/shen.gc
									B6418
									(shen/is!
									 V6422
									 (list
									  (list
									   'vector
									   A)
									  '-->
									  (list
									   'number
									   '-->
									   (list
									    A
									    '-->
									    (list
									     'vector
									     A))))
									 B6418
									 L6419
									 Key6420
									 C6421))))))))
								 (shen/value
								  'shen.*sigf*)))
							       (shen/do
								(shen/set
								 'shen.*sigf*
								 (shen/shen.assoc->
								  'vector
								  (shen/lambda
								   V6427
								   (shen/lambda
								    B6423
								    (shen/lambda
								     L6424
								     (shen/lambda
								      Key6425
								      (shen/lambda
								       C6426
								       (shen/let
									A
									(shen/shen.newpv
									 B6423)
									(shen/shen.gc
									 B6423
									 (shen/is!
									  V6427
									  (list
									   'number
									   '-->
									   (list
									    'vector
									    A))
									  B6423
									  L6424
									  Key6425
									  C6426))))))))
								  (shen/value
								   'shen.*sigf*)))
								(shen/do
								 (shen/set
								  'shen.*sigf*
								  (shen/shen.assoc->
								   'get-time
								   (shen/lambda
								    V6432
								    (shen/lambda
								     B6428
								     (shen/lambda
								      L6429
								      (shen/lambda
								       Key6430
								       (shen/lambda
									C6431
									(shen/is!
									 V6432
									 (list
									  'symbol
									  '-->
									  'number)
									 B6428
									 L6429
									 Key6430
									 C6431))))))
								   (shen/value
								    'shen.*sigf*)))
								 (shen/do
								  (shen/set
								   'shen.*sigf*
								   (shen/shen.assoc->
								    'hash
								    (shen/lambda
								     V6437
								     (shen/lambda
								      B6433
								      (shen/lambda
								       L6434
								       (shen/lambda
									Key6435
									(shen/lambda
									 C6436
									 (shen/let
									  A
									  (shen/shen.newpv
									   B6433)
									  (shen/shen.gc
									   B6433
									   (shen/is!
									    V6437
									    (list
									     A
									     '-->
									     (list
									      'number
									      '-->
									      'number))
									    B6433
									    L6434
									    Key6435
									    C6436))))))))
								    (shen/value
								     'shen.*sigf*)))
								  (shen/do
								   (shen/set
								    'shen.*sigf*
								    (shen/shen.assoc->
								     'head
								     (shen/lambda
								      V6442
								      (shen/lambda
								       B6438
								       (shen/lambda
									L6439
									(shen/lambda
									 Key6440
									 (shen/lambda
									  C6441
									  (shen/let
									   A
									   (shen/shen.newpv
									    B6438)
									   (shen/shen.gc
									    B6438
									    (shen/is!
									     V6442
									     (list
									      (list
									       'list
									       A)
									      '-->
									      A)
									     B6438
									     L6439
									     Key6440
									     C6441))))))))
								     (shen/value
								      'shen.*sigf*)))
								   (shen/do
								    (shen/set
								     'shen.*sigf*
								     (shen/shen.assoc->
								      'hdv
								      (shen/lambda
								       V6447
								       (shen/lambda
									B6443
									(shen/lambda
									 L6444
									 (shen/lambda
									  Key6445
									  (shen/lambda
									   C6446
									   (shen/let
									    A
									    (shen/shen.newpv
									     B6443)
									    (shen/shen.gc
									     B6443
									     (shen/is!
									      V6447
									      (list
									       (list
										'vector
										A)
									       '-->
									       A)
									      B6443
									      L6444
									      Key6445
									      C6446))))))))
								      (shen/value
								       'shen.*sigf*)))
								    (shen/do
								     (shen/set
								      'shen.*sigf*
								      (shen/shen.assoc->
								       'hdstr
								       (shen/lambda
									V6452
									(shen/lambda
									 B6448
									 (shen/lambda
									  L6449
									  (shen/lambda
									   Key6450
									   (shen/lambda
									    C6451
									    (shen/is!
									     V6452
									     (list
									      'string
									      '-->
									      'string)
									     B6448
									     L6449
									     Key6450
									     C6451))))))
								       (shen/value
									'shen.*sigf*)))
								     (shen/do
								      (shen/set
								       'shen.*sigf*
								       (shen/shen.assoc->
									'if
									(shen/lambda
									 V6457
									 (shen/lambda
									  B6453
									  (shen/lambda
									   L6454
									   (shen/lambda
									    Key6455
									    (shen/lambda
									     C6456
									     (shen/let
									      A
									      (shen/shen.newpv
									       B6453)
									      (shen/shen.gc
									       B6453
									       (shen/is!
										V6457
										(list
										 'boolean
										 '-->
										 (list
										  A
										  '-->
										  (list
										   A
										   '-->
										   A)))
										B6453
										L6454
										Key6455
										C6456))))))))
									(shen/value
									 'shen.*sigf*)))
								      (shen/do
								       (shen/set
									'shen.*sigf*
									(shen/shen.assoc->
									 'in-package
									 (shen/lambda
									  V6462
									  (shen/lambda
									   B6458
									   (shen/lambda
									    L6459
									    (shen/lambda
									     Key6460
									     (shen/lambda
									      C6461
									      (shen/is!
									       V6462
									       (list
										'symbol
										'-->
										'symbol)
									       B6458
									       L6459
									       Key6460
									       C6461))))))
									 (shen/value
									  'shen.*sigf*)))
								       (shen/do
									(shen/set
									 'shen.*sigf*
									 (shen/shen.assoc->
									  'it
									  (shen/lambda
									   V6467
									   (shen/lambda
									    B6463
									    (shen/lambda
									     L6464
									     (shen/lambda
									      Key6465
									      (shen/lambda
									       C6466
									       (shen/is!
										V6467
										(list
										 '-->
										 'string)
										B6463
										L6464
										Key6465
										C6466))))))
									  (shen/value
									   'shen.*sigf*)))
									(shen/do
									 (shen/set
									  'shen.*sigf*
									  (shen/shen.assoc->
									   'implementation
									   (shen/lambda
									    V6472
									    (shen/lambda
									     B6468
									     (shen/lambda
									      L6469
									      (shen/lambda
									       Key6470
									       (shen/lambda
										C6471
										(shen/is!
										 V6472
										 (list
										  '-->
										  'string)
										 B6468
										 L6469
										 Key6470
										 C6471))))))
									   (shen/value
									    'shen.*sigf*)))
									 (shen/do
									  (shen/set
									   'shen.*sigf*
									   (shen/shen.assoc->
									    'include
									    (shen/lambda
									     V6478
									     (shen/lambda
									      B6474
									      (shen/lambda
									       L6475
									       (shen/lambda
										Key6476
										(shen/lambda
										 C6477
										 (shen/is!
										  V6478
										  (list
										   (list
										    'list
										    'symbol)
										   '-->
										   (list
										    'list
										    'symbol))
										  B6474
										  L6475
										  Key6476
										  C6477))))))
									    (shen/value
									     'shen.*sigf*)))
									  (shen/do
									   (shen/set
									    'shen.*sigf*
									    (shen/shen.assoc->
									     'include-all-but
									     (shen/lambda
									      V6484
									      (shen/lambda
									       B6480
									       (shen/lambda
										L6481
										(shen/lambda
										 Key6482
										 (shen/lambda
										  C6483
										  (shen/is!
										   V6484
										   (list
										    (list
										     'list
										     'symbol)
										    '-->
										    (list
										     'list
										     'symbol))
										   B6480
										   L6481
										   Key6482
										   C6483))))))
									     (shen/value
									      'shen.*sigf*)))
									   (shen/do
									    (shen/set
									     'shen.*sigf*
									     (shen/shen.assoc->
									      'included
									      (shen/lambda
									       V6489
									       (shen/lambda
										B6485
										(shen/lambda
										 L6486
										 (shen/lambda
										  Key6487
										  (shen/lambda
										   C6488
										   (shen/is!
										    V6489
										    (list
										     '-->
										     (list
										      'list
										      'symbol))
										    B6485
										    L6486
										    Key6487
										    C6488))))))
									      (shen/value
									       'shen.*sigf*)))
									    (shen/do
									     (shen/set
									      'shen.*sigf*
									      (shen/shen.assoc->
									       'inferences
									       (shen/lambda
										V6494
										(shen/lambda
										 B6490
										 (shen/lambda
										  L6491
										  (shen/lambda
										   Key6492
										   (shen/lambda
										    C6493
										    (shen/is!
										     V6494
										     (list
										      '-->
										      'number)
										     B6490
										     L6491
										     Key6492
										     C6493))))))
									       (shen/value
										'shen.*sigf*)))
									     (shen/do
									      (shen/set
									       'shen.*sigf*
									       (shen/shen.assoc->
										'shen.insert
										(shen/lambda
										 V6499
										 (shen/lambda
										  B6495
										  (shen/lambda
										   L6496
										   (shen/lambda
										    Key6497
										    (shen/lambda
										     C6498
										     (shen/let
										      A
										      (shen/shen.newpv
										       B6495)
										      (shen/shen.gc
										       B6495
										       (shen/is!
											V6499
											(list
											 A
											 '-->
											 (list
											  'string
											  '-->
											  'string))
											B6495
											L6496
											Key6497
											C6498))))))))
										(shen/value
										 'shen.*sigf*)))
									      (shen/do
									       (shen/set
										'shen.*sigf*
										(shen/shen.assoc->
										 'integer?
										 (shen/lambda
										  V6504
										  (shen/lambda
										   B6500
										   (shen/lambda
										    L6501
										    (shen/lambda
										     Key6502
										     (shen/lambda
										      C6503
										      (shen/let
										       A
										       (shen/shen.newpv
											B6500)
										       (shen/shen.gc
											B6500
											(shen/is!
											 V6504
											 (list
											  A
											  '-->
											  'boolean)
											 B6500
											 L6501
											 Key6502
											 C6503))))))))
										 (shen/value
										  'shen.*sigf*)))
									       (shen/do
										(shen/set
										 'shen.*sigf*
										 (shen/shen.assoc->
										  'internal
										  (shen/lambda
										   V6509
										   (shen/lambda
										    B6505
										    (shen/lambda
										     L6506
										     (shen/lambda
										      Key6507
										      (shen/lambda
										       C6508
										       (shen/is!
											V6509
											(list
											 'symbol
											 '-->
											 (list
											  'list
											  'symbol))
											B6505
											L6506
											Key6507
											C6508))))))
										  (shen/value
										   'shen.*sigf*)))
										(shen/do
										 (shen/set
										  'shen.*sigf*
										  (shen/shen.assoc->
										   'intersection
										   (shen/lambda
										    V6516
										    (shen/lambda
										     B6512
										     (shen/lambda
										      L6513
										      (shen/lambda
										       Key6514
										       (shen/lambda
											C6515
											(shen/let
											 A
											 (shen/shen.newpv
											  B6512)
											 (shen/shen.gc
											  B6512
											  (shen/is!
											   V6516
											   (list
											    (list
											     'list
											     A)
											    '-->
											    (list
											     (list
											      'list
											      A)
											     '-->
											     (list
											      'list
											      A)))
											   B6512
											   L6513
											   Key6514
											   C6515))))))))
										   (shen/value
										    'shen.*sigf*)))
										 (shen/do
										  (shen/set
										   'shen.*sigf*
										   (shen/shen.assoc->
										    'language
										    (shen/lambda
										     V6521
										     (shen/lambda
										      B6517
										      (shen/lambda
										       L6518
										       (shen/lambda
											Key6519
											(shen/lambda
											 C6520
											 (shen/is!
											  V6521
											  (list
											   '-->
											   'string)
											  B6517
											  L6518
											  Key6519
											  C6520))))))
										    (shen/value
										     'shen.*sigf*)))
										  (shen/do
										   (shen/set
										    'shen.*sigf*
										    (shen/shen.assoc->
										     'length
										     (shen/lambda
										      V6526
										      (shen/lambda
										       B6522
										       (shen/lambda
											L6523
											(shen/lambda
											 Key6524
											 (shen/lambda
											  C6525
											  (shen/let
											   A
											   (shen/shen.newpv
											    B6522)
											   (shen/shen.gc
											    B6522
											    (shen/is!
											     V6526
											     (list
											      (list
											       'list
											       A)
											      '-->
											      'number)
											     B6522
											     L6523
											     Key6524
											     C6525))))))))
										     (shen/value
										      'shen.*sigf*)))
										   (shen/do
										    (shen/set
										     'shen.*sigf*
										     (shen/shen.assoc->
										      'limit
										      (shen/lambda
										       V6531
										       (shen/lambda
											B6527
											(shen/lambda
											 L6528
											 (shen/lambda
											  Key6529
											  (shen/lambda
											   C6530
											   (shen/let
											    A
											    (shen/shen.newpv
											     B6527)
											    (shen/shen.gc
											     B6527
											     (shen/is!
											      V6531
											      (list
											       (list
												'vector
												A)
											       '-->
											       'number)
											      B6527
											      L6528
											      Key6529
											      C6530))))))))
										      (shen/value
										       'shen.*sigf*)))
										    (shen/do
										     (shen/set
										      'shen.*sigf*
										      (shen/shen.assoc->
										       'lineread
										       (shen/lambda
											V6537
											(shen/lambda
											 B6533
											 (shen/lambda
											  L6534
											  (shen/lambda
											   Key6535
											   (shen/lambda
											    C6536
											    (shen/is!
											     V6537
											     (list
											      (list
											       'stream
											       'in)
											      '-->
											      (list
											       'list
											       'unit))
											     B6533
											     L6534
											     Key6535
											     C6536))))))
										       (shen/value
											'shen.*sigf*)))
										     (shen/do
										      (shen/set
										       'shen.*sigf*
										       (shen/shen.assoc->
											'load
											(shen/lambda
											 V6542
											 (shen/lambda
											  B6538
											  (shen/lambda
											   L6539
											   (shen/lambda
											    Key6540
											    (shen/lambda
											     C6541
											     (shen/is!
											      V6542
											      (list
											       'string
											       '-->
											       'symbol)
											      B6538
											      L6539
											      Key6540
											      C6541))))))
											(shen/value
											 'shen.*sigf*)))
										      (shen/do
										       (shen/set
											'shen.*sigf*
											(shen/shen.assoc->
											 'map
											 (shen/lambda
											  V6549
											  (shen/lambda
											   B6545
											   (shen/lambda
											    L6546
											    (shen/lambda
											     Key6547
											     (shen/lambda
											      C6548
											      (shen/let
											       A
											       (shen/shen.newpv
												B6545)
											       (shen/shen.gc
												B6545
												(shen/let
												 B
												 (shen/shen.newpv
												  B6545)
												 (shen/shen.gc
												  B6545
												  (shen/is!
												   V6549
												   (list
												    (list
												     A
												     '-->
												     B)
												    '-->
												    (list
												     (list
												      'list
												      A)
												     '-->
												     (list
												      'list
												      B)))
												   B6545
												   L6546
												   Key6547
												   C6548))))))))))
											 (shen/value
											  'shen.*sigf*)))
										       (shen/do
											(shen/set
											 'shen.*sigf*
											 (shen/shen.assoc->
											  'mapcan
											  (shen/lambda
											   V6556
											   (shen/lambda
											    B6552
											    (shen/lambda
											     L6553
											     (shen/lambda
											      Key6554
											      (shen/lambda
											       C6555
											       (shen/let
												A
												(shen/shen.newpv
												 B6552)
												(shen/shen.gc
												 B6552
												 (shen/let
												  B
												  (shen/shen.newpv
												   B6552)
												  (shen/shen.gc
												   B6552
												   (shen/is!
												    V6556
												    (list
												     (list
												      A
												      '-->
												      (list
												       'list
												       B))
												     '-->
												     (list
												      (list
												       'list
												       A)
												      '-->
												      (list
												       'list
												       B)))
												    B6552
												    L6553
												    Key6554
												    C6555))))))))))
											  (shen/value
											   'shen.*sigf*)))
											(shen/do
											 (shen/set
											  'shen.*sigf*
											  (shen/shen.assoc->
											   'maxinferences
											   (shen/lambda
											    V6561
											    (shen/lambda
											     B6557
											     (shen/lambda
											      L6558
											      (shen/lambda
											       Key6559
											       (shen/lambda
												C6560
												(shen/is!
												 V6561
												 (list
												  'number
												  '-->
												  'number)
												 B6557
												 L6558
												 Key6559
												 C6560))))))
											   (shen/value
											    'shen.*sigf*)))
											 (shen/do
											  (shen/set
											   'shen.*sigf*
											   (shen/shen.assoc->
											    'n->string
											    (shen/lambda
											     V6566
											     (shen/lambda
											      B6562
											      (shen/lambda
											       L6563
											       (shen/lambda
												Key6564
												(shen/lambda
												 C6565
												 (shen/is!
												  V6566
												  (list
												   'number
												   '-->
												   'string)
												  B6562
												  L6563
												  Key6564
												  C6565))))))
											    (shen/value
											     'shen.*sigf*)))
											  (shen/do
											   (shen/set
											    'shen.*sigf*
											    (shen/shen.assoc->
											     'nl
											     (shen/lambda
											      V6571
											      (shen/lambda
											       B6567
											       (shen/lambda
												L6568
												(shen/lambda
												 Key6569
												 (shen/lambda
												  C6570
												  (shen/is!
												   V6571
												   (list
												    'number
												    '-->
												    'number)
												   B6567
												   L6568
												   Key6569
												   C6570))))))
											     (shen/value
											      'shen.*sigf*)))
											   (shen/do
											    (shen/set
											     'shen.*sigf*
											     (shen/shen.assoc->
											      'not
											      (shen/lambda
											       V6576
											       (shen/lambda
												B6572
												(shen/lambda
												 L6573
												 (shen/lambda
												  Key6574
												  (shen/lambda
												   C6575
												   (shen/is!
												    V6576
												    (list
												     'boolean
												     '-->
												     'boolean)
												    B6572
												    L6573
												    Key6574
												    C6575))))))
											      (shen/value
											       'shen.*sigf*)))
											    (shen/do
											     (shen/set
											      'shen.*sigf*
											      (shen/shen.assoc->
											       'nth
											       (shen/lambda
												V6581
												(shen/lambda
												 B6577
												 (shen/lambda
												  L6578
												  (shen/lambda
												   Key6579
												   (shen/lambda
												    C6580
												    (shen/let
												     A
												     (shen/shen.newpv
												      B6577)
												     (shen/shen.gc
												      B6577
												      (shen/is!
												       V6581
												       (list
													'number
													'-->
													(list
													 (list
													  'list
													  A)
													 '-->
													 A))
												       B6577
												       L6578
												       Key6579
												       C6580))))))))
											       (shen/value
												'shen.*sigf*)))
											     (shen/do
											      (shen/set
											       'shen.*sigf*
											       (shen/shen.assoc->
												'number?
												(shen/lambda
												 V6586
												 (shen/lambda
												  B6582
												  (shen/lambda
												   L6583
												   (shen/lambda
												    Key6584
												    (shen/lambda
												     C6585
												     (shen/let
												      A
												      (shen/shen.newpv
												       B6582)
												      (shen/shen.gc
												       B6582
												       (shen/is!
													V6586
													(list
													 A
													 '-->
													 'boolean)
													B6582
													L6583
													Key6584
													C6585))))))))
												(shen/value
												 'shen.*sigf*)))
											      (shen/do
											       (shen/set
												'shen.*sigf*
												(shen/shen.assoc->
												 'occurrences
												 (shen/lambda
												  V6591
												  (shen/lambda
												   B6587
												   (shen/lambda
												    L6588
												    (shen/lambda
												     Key6589
												     (shen/lambda
												      C6590
												      (shen/let
												       A
												       (shen/shen.newpv
													B6587)
												       (shen/shen.gc
													B6587
													(shen/let
													 B
													 (shen/shen.newpv
													  B6587)
													 (shen/shen.gc
													  B6587
													  (shen/is!
													   V6591
													   (list
													    A
													    '-->
													    (list
													    B
													    '-->
													    'number))
													   B6587
													   L6588
													   Key6589
													   C6590))))))))))
												 (shen/value
												  'shen.*sigf*)))
											       (shen/do
												(shen/set
												 'shen.*sigf*
												 (shen/shen.assoc->
												  'occurs-check
												  (shen/lambda
												   V6596
												   (shen/lambda
												    B6592
												    (shen/lambda
												     L6593
												     (shen/lambda
												      Key6594
												      (shen/lambda
												       C6595
												       (shen/is!
													V6596
													(list
													 'symbol
													 '-->
													 'boolean)
													B6592
													L6593
													Key6594
													C6595))))))
												  (shen/value
												   'shen.*sigf*)))
												(shen/do
												 (shen/set
												  'shen.*sigf*
												  (shen/shen.assoc->
												   'occurs?
												   (shen/lambda
												    V6601
												    (shen/lambda
												     B6597
												     (shen/lambda
												      L6598
												      (shen/lambda
												       Key6599
												       (shen/lambda
													C6600
													(shen/is!
													 V6601
													 (list
													  '-->
													  'boolean)
													 B6597
													 L6598
													 Key6599
													 C6600))))))
												   (shen/value
												    'shen.*sigf*)))
												 (shen/do
												  (shen/set
												   'shen.*sigf*
												   (shen/shen.assoc->
												    'optimise
												    (shen/lambda
												     V6606
												     (shen/lambda
												      B6602
												      (shen/lambda
												       L6603
												       (shen/lambda
													Key6604
													(shen/lambda
													 C6605
													 (shen/is!
													  V6606
													  (list
													   'symbol
													   '-->
													   'boolean)
													  B6602
													  L6603
													  Key6604
													  C6605))))))
												    (shen/value
												     'shen.*sigf*)))
												  (shen/do
												   (shen/set
												    'shen.*sigf*
												    (shen/shen.assoc->
												     'optimise?
												     (shen/lambda
												      V6611
												      (shen/lambda
												       B6607
												       (shen/lambda
													L6608
													(shen/lambda
													 Key6609
													 (shen/lambda
													  C6610
													  (shen/is!
													   V6611
													   (list
													    '-->
													    'boolean)
													   B6607
													   L6608
													   Key6609
													   C6610))))))
												     (shen/value
												      'shen.*sigf*)))
												   (shen/do
												    (shen/set
												     'shen.*sigf*
												     (shen/shen.assoc->
												      'or
												      (shen/lambda
												       V6616
												       (shen/lambda
													B6612
													(shen/lambda
													 L6613
													 (shen/lambda
													  Key6614
													  (shen/lambda
													   C6615
													   (shen/is!
													    V6616
													    (list
													     'boolean
													     '-->
													     (list
													     'boolean
													     '-->
													     'boolean))
													    B6612
													    L6613
													    Key6614
													    C6615))))))
												      (shen/value
												       'shen.*sigf*)))
												    (shen/do
												     (shen/set
												      'shen.*sigf*
												      (shen/shen.assoc->
												       'os
												       (shen/lambda
													V6621
													(shen/lambda
													 B6617
													 (shen/lambda
													  L6618
													  (shen/lambda
													   Key6619
													   (shen/lambda
													    C6620
													    (shen/is!
													     V6621
													     (list
													      '-->
													      'string)
													     B6617
													     L6618
													     Key6619
													     C6620))))))
												       (shen/value
													'shen.*sigf*)))
												     (shen/do
												      (shen/set
												       'shen.*sigf*
												       (shen/shen.assoc->
													'package?
													(shen/lambda
													 V6626
													 (shen/lambda
													  B6622
													  (shen/lambda
													   L6623
													   (shen/lambda
													    Key6624
													    (shen/lambda
													     C6625
													     (shen/is!
													      V6626
													      (list
													      'symbol
													      '-->
													      'boolean)
													      B6622
													      L6623
													      Key6624
													      C6625))))))
													(shen/value
													 'shen.*sigf*)))
												      (shen/do
												       (shen/set
													'shen.*sigf*
													(shen/shen.assoc->
													 'port
													 (shen/lambda
													  V6631
													  (shen/lambda
													   B6627
													   (shen/lambda
													    L6628
													    (shen/lambda
													     Key6629
													     (shen/lambda
													      C6630
													      (shen/is!
													       V6631
													       (list
													       '-->
													       'string)
													       B6627
													       L6628
													       Key6629
													       C6630))))))
													 (shen/value
													  'shen.*sigf*)))
												       (shen/do
													(shen/set
													 'shen.*sigf*
													 (shen/shen.assoc->
													  'porters
													  (shen/lambda
													   V6636
													   (shen/lambda
													    B6632
													    (shen/lambda
													     L6633
													     (shen/lambda
													      Key6634
													      (shen/lambda
													       C6635
													       (shen/is!
														V6636
														(list
														'-->
														'string)
														B6632
														L6633
														Key6634
														C6635))))))
													  (shen/value
													   'shen.*sigf*)))
													(shen/do
													 (shen/set
													  'shen.*sigf*
													  (shen/shen.assoc->
													   'pos
													   (shen/lambda
													    V6641
													    (shen/lambda
													     B6637
													     (shen/lambda
													      L6638
													      (shen/lambda
													       Key6639
													       (shen/lambda
														C6640
														(shen/is!
														 V6641
														 (list
														 'string
														 '-->
														 (list
														 'number
														 '-->
														 'string))
														 B6637
														 L6638
														 Key6639
														 C6640))))))
													   (shen/value
													    'shen.*sigf*)))
													 (shen/do
													  (shen/set
													   'shen.*sigf*
													   (shen/shen.assoc->
													    'pr
													    (shen/lambda
													     V6646
													     (shen/lambda
													      B6642
													      (shen/lambda
													       L6643
													       (shen/lambda
														Key6644
														(shen/lambda
														 C6645
														 (shen/is!
														  V6646
														  (list
														   'string
														   '-->
														   (list
														   (list
														   'stream
														   'out)
														   '-->
														   'string))
														  B6642
														  L6643
														  Key6644
														  C6645))))))
													    (shen/value
													     'shen.*sigf*)))
													  (shen/do
													   (shen/set
													    'shen.*sigf*
													    (shen/shen.assoc->
													     'print
													     (shen/lambda
													      V6651
													      (shen/lambda
													       B6647
													       (shen/lambda
														L6648
														(shen/lambda
														 Key6649
														 (shen/lambda
														  C6650
														  (shen/let
														   A
														   (shen/shen.newpv
														    B6647)
														   (shen/shen.gc
														    B6647
														    (shen/is!
														     V6651
														     (list
														     A
														     '-->
														     A)
														     B6647
														     L6648
														     Key6649
														     C6650))))))))
													     (shen/value
													      'shen.*sigf*)))
													   (shen/do
													    (shen/set
													     'shen.*sigf*
													     (shen/shen.assoc->
													      'profile
													      (shen/lambda
													       V6656
													       (shen/lambda
														B6652
														(shen/lambda
														 L6653
														 (shen/lambda
														  Key6654
														  (shen/lambda
														   C6655
														   (shen/is!
														    V6656
														    (list
														     'symbol
														     '-->
														     'symbol)
														    B6652
														    L6653
														    Key6654
														    C6655))))))
													      (shen/value
													       'shen.*sigf*)))
													    (shen/do
													     (shen/set
													      'shen.*sigf*
													      (shen/shen.assoc->
													       'preclude
													       (shen/lambda
														V6662
														(shen/lambda
														 B6658
														 (shen/lambda
														  L6659
														  (shen/lambda
														   Key6660
														   (shen/lambda
														    C6661
														    (shen/is!
														     V6662
														     (list
														      (list
														      'list
														      'symbol)
														      '-->
														      (list
														       'list
														       'symbol))
														     B6658
														     L6659
														     Key6660
														     C6661))))))
													       (shen/value
														'shen.*sigf*)))
													     (shen/do
													      (shen/set
													       'shen.*sigf*
													       (shen/shen.assoc->
														'shen.proc-nl
														(shen/lambda
														 V6667
														 (shen/lambda
														  B6663
														  (shen/lambda
														   L6664
														   (shen/lambda
														    Key6665
														    (shen/lambda
														     C6666
														     (shen/is!
														      V6667
														      (list
														       'string
														       '-->
														       'string)
														      B6663
														      L6664
														      Key6665
														      C6666))))))
														(shen/value
														 'shen.*sigf*)))
													      (shen/do
													       (shen/set
														'shen.*sigf*
														(shen/shen.assoc->
														 'profile-results
														 (shen/lambda
														  V6672
														  (shen/lambda
														   B6668
														   (shen/lambda
														    L6669
														    (shen/lambda
														     Key6670
														     (shen/lambda
														      C6671
														      (shen/is!
														       V6672
														       (list
														       'symbol
														       '-->
														       (list
														       'symbol
														       '*
														       'number))
														       B6668
														       L6669
														       Key6670
														       C6671))))))
														 (shen/value
														  'shen.*sigf*)))
													       (shen/do
														(shen/set
														 'shen.*sigf*
														 (shen/shen.assoc->
														  'protect
														  (shen/lambda
														   V6677
														   (shen/lambda
														    B6673
														    (shen/lambda
														     L6674
														     (shen/lambda
														      Key6675
														      (shen/lambda
														       C6676
														       (shen/let
															A
															(shen/shen.newpv
															 B6673)
															(shen/shen.gc
															 B6673
															 (shen/is!
															 V6677
															 (list
															 A
															 '-->
															 A)
															 B6673
															 L6674
															 Key6675
															 C6676))))))))
														  (shen/value
														   'shen.*sigf*)))
														(shen/do
														 (shen/set
														  'shen.*sigf*
														  (shen/shen.assoc->
														   'preclude-all-but
														   (shen/lambda
														    V6683
														    (shen/lambda
														     B6679
														     (shen/lambda
														      L6680
														      (shen/lambda
														       Key6681
														       (shen/lambda
															C6682
															(shen/is!
															 V6683
															 (list
															  (list
															   'list
															   'symbol)
															  '-->
															  (list
															   'list
															   'symbol))
															 B6679
															 L6680
															 Key6681
															 C6682))))))
														   (shen/value
														    'shen.*sigf*)))
														 (shen/do
														  (shen/set
														   'shen.*sigf*
														   (shen/shen.assoc->
														    'shen.prhush
														    (shen/lambda
														     V6688
														     (shen/lambda
														      B6684
														      (shen/lambda
														       L6685
														       (shen/lambda
															Key6686
															(shen/lambda
															 C6687
															 (shen/is!
															  V6688
															  (list
															   'string
															   '-->
															   (list
															   (list
															   'stream
															   'out)
															   '-->
															   'string))
															  B6684
															  L6685
															  Key6686
															  C6687))))))
														    (shen/value
														     'shen.*sigf*)))
														  (shen/do
														   (shen/set
														    'shen.*sigf*
														    (shen/shen.assoc->
														     'prolog-memory
														     (shen/lambda
														      V6693
														      (shen/lambda
														       B6689
														       (shen/lambda
															L6690
															(shen/lambda
															 Key6691
															 (shen/lambda
															  C6692
															  (shen/is!
															   V6693
															   (list
															    'number
															    '-->
															    'number)
															   B6689
															   L6690
															   Key6691
															   C6692))))))
														     (shen/value
														      'shen.*sigf*)))
														   (shen/do
														    (shen/set
														     'shen.*sigf*
														     (shen/shen.assoc->
														      'ps
														      (shen/lambda
														       V6698
														       (shen/lambda
															B6694
															(shen/lambda
															 L6695
															 (shen/lambda
															  Key6696
															  (shen/lambda
															   C6697
															   (shen/is!
															    V6698
															    (list
															     'symbol
															     '-->
															     (list
															     'list
															     'unit))
															    B6694
															    L6695
															    Key6696
															    C6697))))))
														      (shen/value
														       'shen.*sigf*)))
														    (shen/do
														     (shen/set
														      'shen.*sigf*
														      (shen/shen.assoc->
														       'read
														       (shen/lambda
															V6703
															(shen/lambda
															 B6699
															 (shen/lambda
															  L6700
															  (shen/lambda
															   Key6701
															   (shen/lambda
															    C6702
															    (shen/is!
															     V6703
															     (list
															      (list
															      'stream
															      'in)
															      '-->
															      'unit)
															     B6699
															     L6700
															     Key6701
															     C6702))))))
														       (shen/value
															'shen.*sigf*)))
														     (shen/do
														      (shen/set
														       'shen.*sigf*
														       (shen/shen.assoc->
															'read-unit-string
															(shen/lambda
															 V6708
															 (shen/lambda
															  B6704
															  (shen/lambda
															   L6705
															   (shen/lambda
															    Key6706
															    (shen/lambda
															     C6707
															     (shen/is!
															      V6708
															      (list
															       (list
															       'stream
															       'in)
															       '-->
															       'string)
															      B6704
															      L6705
															      Key6706
															      C6707))))))
															(shen/value
															 'shen.*sigf*)))
														      (shen/do
														       (shen/set
															'shen.*sigf*
															(shen/shen.assoc->
															 'read-byte
															 (shen/lambda
															  V6713
															  (shen/lambda
															   B6709
															   (shen/lambda
															    L6710
															    (shen/lambda
															     Key6711
															     (shen/lambda
															      C6712
															      (shen/is!
															       V6713
															       (list
																(list
																'stream
																'in)
																'-->
																'number)
															       B6709
															       L6710
															       Key6711
															       C6712))))))
															 (shen/value
															  'shen.*sigf*)))
														       (shen/do
															(shen/set
															 'shen.*sigf*
															 (shen/shen.assoc->
															  'read-file-as-bytelist
															  (shen/lambda
															   V6718
															   (shen/lambda
															    B6714
															    (shen/lambda
															     L6715
															     (shen/lambda
															      Key6716
															      (shen/lambda
															       C6717
															       (shen/is!
																V6718
																(list
																 'string
																 '-->
																 (list
																 'list
																 'number))
																B6714
																L6715
																Key6716
																C6717))))))
															  (shen/value
															   'shen.*sigf*)))
															(shen/do
															 (shen/set
															  'shen.*sigf*
															  (shen/shen.assoc->
															   'read-file-as-string
															   (shen/lambda
															    V6723
															    (shen/lambda
															     B6719
															     (shen/lambda
															      L6720
															      (shen/lambda
															       Key6721
															       (shen/lambda
																C6722
																(shen/is!
																 V6723
																 (list
																  'string
																  '-->
																  'string)
																 B6719
																 L6720
																 Key6721
																 C6722))))))
															   (shen/value
															    'shen.*sigf*)))
															 (shen/do
															  (shen/set
															   'shen.*sigf*
															   (shen/shen.assoc->
															    'read-file
															    (shen/lambda
															     V6728
															     (shen/lambda
															      B6724
															      (shen/lambda
															       L6725
															       (shen/lambda
																Key6726
																(shen/lambda
																 C6727
																 (shen/is!
																  V6728
																  (list
																  'string
																  '-->
																  (list
																  'list
																  'unit))
																  B6724
																  L6725
																  Key6726
																  C6727))))))
															    (shen/value
															     'shen.*sigf*)))
															  (shen/do
															   (shen/set
															    'shen.*sigf*
															    (shen/shen.assoc->
															     'read-from-string
															     (shen/lambda
															      V6733
															      (shen/lambda
															       B6729
															       (shen/lambda
																L6730
																(shen/lambda
																 Key6731
																 (shen/lambda
																  C6732
																  (shen/is!
																   V6733
																   (list
																    'string
																    '-->
																    (list
																    'list
																    'unit))
																   B6729
																   L6730
																   Key6731
																   C6732))))))
															     (shen/value
															      'shen.*sigf*)))
															   (shen/do
															    (shen/set
															     'shen.*sigf*
															     (shen/shen.assoc->
															      'read-from-string-unprocessed
															      (shen/lambda
															       V6738
															       (shen/lambda
																B6734
																(shen/lambda
																 L6735
																 (shen/lambda
																  Key6736
																  (shen/lambda
																   C6737
																   (shen/is!
																    V6738
																    (list
																     'string
																     '-->
																     (list
																     'list
																     'unit))
																    B6734
																    L6735
																    Key6736
																    C6737))))))
															      (shen/value
															       'shen.*sigf*)))
															    (shen/do
															     (shen/set
															      'shen.*sigf*
															      (shen/shen.assoc->
															       'release
															       (shen/lambda
																V6743
																(shen/lambda
																 B6739
																 (shen/lambda
																  L6740
																  (shen/lambda
																   Key6741
																   (shen/lambda
																    C6742
																    (shen/is!
																     V6743
																     (list
																      '-->
																      'string)
																     B6739
																     L6740
																     Key6741
																     C6742))))))
															       (shen/value
																'shen.*sigf*)))
															     (shen/do
															      (shen/set
															       'shen.*sigf*
															       (shen/shen.assoc->
																'remove
																(shen/lambda
																 V6749
																 (shen/lambda
																  B6745
																  (shen/lambda
																   L6746
																   (shen/lambda
																    Key6747
																    (shen/lambda
																     C6748
																     (shen/let
																      A
																      (shen/shen.newpv
																      B6745)
																      (shen/shen.gc
																       B6745
																       (shen/is!
																       V6749
																       (list
																       A
																       '-->
																       (list
																       (list
																       'list
																       A)
																       '-->
																       (list
																	'list
																	A)))
																       B6745
																       L6746
																       Key6747
																       C6748))))))))
																(shen/value
																 'shen.*sigf*)))
															      (shen/do
															       (shen/set
																'shen.*sigf*
																(shen/shen.assoc->
																 'reverse
																 (shen/lambda
																  V6755
																  (shen/lambda
																   B6751
																   (shen/lambda
																    L6752
																    (shen/lambda
																     Key6753
																     (shen/lambda
																      C6754
																      (shen/let
																       A
																       (shen/shen.newpv
																	B6751)
																       (shen/shen.gc
																	B6751
																	(shen/is!
																	 V6755
																	 (list
																	  (list
																	   'list
																	   A)
																	  '-->
																	  (list
																	   'list
																	   A))
																	 B6751
																	 L6752
																	 Key6753
																	 C6754))))))))
																 (shen/value
																  'shen.*sigf*)))
															       (shen/do
																(shen/set
																 'shen.*sigf*
																 (shen/shen.assoc->
																  'simple-error
																  (shen/lambda
																   V6760
																   (shen/lambda
																    B6756
																    (shen/lambda
																     L6757
																     (shen/lambda
																      Key6758
																      (shen/lambda
																       C6759
																       (shen/let
																	A
																	(shen/shen.newpv
																	 B6756)
																	(shen/shen.gc
																	 B6756
																	 (shen/is!
																	  V6760
																	  (list
																	   'string
																	   '-->
																	   A)
																	  B6756
																	  L6757
																	  Key6758
																	  C6759))))))))
																  (shen/value
																   'shen.*sigf*)))
																(shen/do
																 (shen/set
																  'shen.*sigf*
																  (shen/shen.assoc->
																   'snd
																   (shen/lambda
																    V6765
																    (shen/lambda
																     B6761
																     (shen/lambda
																      L6762
																      (shen/lambda
																       Key6763
																       (shen/lambda
																	C6764
																	(shen/let
																	 A
																	 (shen/shen.newpv
																	  B6761)
																	 (shen/shen.gc
																	  B6761
																	  (shen/let
																	   B
																	   (shen/shen.newpv
																	   B6761)
																	   (shen/shen.gc
																	    B6761
																	    (shen/is!
																	    V6765
																	    (list
																	    (list
																	    A
																	    '*
																	    B)
																	    '-->
																	    B)
																	    B6761
																	    L6762
																	    Key6763
																	    C6764))))))))))
																   (shen/value
																    'shen.*sigf*)))
																 (shen/do
																  (shen/set
																   'shen.*sigf*
																   (shen/shen.assoc->
																    'specialise
																    (shen/lambda
																     V6770
																     (shen/lambda
																      B6766
																      (shen/lambda
																       L6767
																       (shen/lambda
																	Key6768
																	(shen/lambda
																	 C6769
																	 (shen/is!
																	  V6770
																	  (list
																	   'symbol
																	   '-->
																	   (list
																	    'number
																	    '-->
																	    'symbol))
																	  B6766
																	  L6767
																	  Key6768
																	  C6769))))))
																    (shen/value
																     'shen.*sigf*)))
																  (shen/do
																   (shen/set
																    'shen.*sigf*
																    (shen/shen.assoc->
																     'spy
																     (shen/lambda
																      V6775
																      (shen/lambda
																       B6771
																       (shen/lambda
																	L6772
																	(shen/lambda
																	 Key6773
																	 (shen/lambda
																	  C6774
																	  (shen/is!
																	   V6775
																	   (list
																	    'symbol
																	    '-->
																	    'boolean)
																	   B6771
																	   L6772
																	   Key6773
																	   C6774))))))
																     (shen/value
																      'shen.*sigf*)))
																   (shen/do
																    (shen/set
																     'shen.*sigf*
																     (shen/shen.assoc->
																      'spy?
																      (shen/lambda
																       V6780
																       (shen/lambda
																	B6776
																	(shen/lambda
																	 L6777
																	 (shen/lambda
																	  Key6778
																	  (shen/lambda
																	   C6779
																	   (shen/is!
																	    V6780
																	    (list
																	     '-->
																	     'boolean)
																	    B6776
																	    L6777
																	    Key6778
																	    C6779))))))
																      (shen/value
																       'shen.*sigf*)))
																    (shen/do
																     (shen/set
																      'shen.*sigf*
																      (shen/shen.assoc->
																       'step
																       (shen/lambda
																	V6785
																	(shen/lambda
																	 B6781
																	 (shen/lambda
																	  L6782
																	  (shen/lambda
																	   Key6783
																	   (shen/lambda
																	    C6784
																	    (shen/is!
																	     V6785
																	     (list
																	      'symbol
																	      '-->
																	      'boolean)
																	     B6781
																	     L6782
																	     Key6783
																	     C6784))))))
																       (shen/value
																	'shen.*sigf*)))
																     (shen/do
																      (shen/set
																       'shen.*sigf*
																       (shen/shen.assoc->
																	'step?
																	(shen/lambda
																	 V6790
																	 (shen/lambda
																	  B6786
																	  (shen/lambda
																	   L6787
																	   (shen/lambda
																	    Key6788
																	    (shen/lambda
																	     C6789
																	     (shen/is!
																	      V6790
																	      (list
																	       '-->
																	       'boolean)
																	      B6786
																	      L6787
																	      Key6788
																	      C6789))))))
																	(shen/value
																	 'shen.*sigf*)))
																      (shen/do
																       (shen/set
																	'shen.*sigf*
																	(shen/shen.assoc->
																	 'stinput
																	 (shen/lambda
																	  V6795
																	  (shen/lambda
																	   B6791
																	   (shen/lambda
																	    L6792
																	    (shen/lambda
																	     Key6793
																	     (shen/lambda
																	      C6794
																	      (shen/is!
																	       V6795
																	       (list
																	       '-->
																	       (list
																	       'stream
																	       'in))
																	       B6791
																	       L6792
																	       Key6793
																	       C6794))))))
																	 (shen/value
																	  'shen.*sigf*)))
																       (shen/do
																	(shen/set
																	 'shen.*sigf*
																	 (shen/shen.assoc->
																	  'sterror
																	  (shen/lambda
																	   V6800
																	   (shen/lambda
																	    B6796
																	    (shen/lambda
																	     L6797
																	     (shen/lambda
																	      Key6798
																	      (shen/lambda
																	       C6799
																	       (shen/is!
																		V6800
																		(list
																		 '-->
																		 (list
																		 'stream
																		 'out))
																		B6796
																		L6797
																		Key6798
																		C6799))))))
																	  (shen/value
																	   'shen.*sigf*)))
																	(shen/do
																	 (shen/set
																	  'shen.*sigf*
																	  (shen/shen.assoc->
																	   'stoutput
																	   (shen/lambda
																	    V6805
																	    (shen/lambda
																	     B6801
																	     (shen/lambda
																	      L6802
																	      (shen/lambda
																	       Key6803
																	       (shen/lambda
																		C6804
																		(shen/is!
																		 V6805
																		 (list
																		  '-->
																		  (list
																		  'stream
																		  'out))
																		 B6801
																		 L6802
																		 Key6803
																		 C6804))))))
																	   (shen/value
																	    'shen.*sigf*)))
																	 (shen/do
																	  (shen/set
																	   'shen.*sigf*
																	   (shen/shen.assoc->
																	    'string?
																	    (shen/lambda
																	     V6810
																	     (shen/lambda
																	      B6806
																	      (shen/lambda
																	       L6807
																	       (shen/lambda
																		Key6808
																		(shen/lambda
																		 C6809
																		 (shen/let
																		  A
																		  (shen/shen.newpv
																		   B6806)
																		  (shen/shen.gc
																		   B6806
																		   (shen/is!
																		   V6810
																		   (list
																		   A
																		   '-->
																		   'boolean)
																		   B6806
																		   L6807
																		   Key6808
																		   C6809))))))))
																	    (shen/value
																	     'shen.*sigf*)))
																	  (shen/do
																	   (shen/set
																	    'shen.*sigf*
																	    (shen/shen.assoc->
																	     'str
																	     (shen/lambda
																	      V6815
																	      (shen/lambda
																	       B6811
																	       (shen/lambda
																		L6812
																		(shen/lambda
																		 Key6813
																		 (shen/lambda
																		  C6814
																		  (shen/let
																		   A
																		   (shen/shen.newpv
																		    B6811)
																		   (shen/shen.gc
																		    B6811
																		    (shen/is!
																		     V6815
																		     (list
																		     A
																		     '-->
																		     'string)
																		     B6811
																		     L6812
																		     Key6813
																		     C6814))))))))
																	     (shen/value
																	      'shen.*sigf*)))
																	   (shen/do
																	    (shen/set
																	     'shen.*sigf*
																	     (shen/shen.assoc->
																	      'string->n
																	      (shen/lambda
																	       V6820
																	       (shen/lambda
																		B6816
																		(shen/lambda
																		 L6817
																		 (shen/lambda
																		  Key6818
																		  (shen/lambda
																		   C6819
																		   (shen/is!
																		    V6820
																		    (list
																		     'string
																		     '-->
																		     'number)
																		    B6816
																		    L6817
																		    Key6818
																		    C6819))))))
																	      (shen/value
																	       'shen.*sigf*)))
																	    (shen/do
																	     (shen/set
																	      'shen.*sigf*
																	      (shen/shen.assoc->
																	       'string->symbol
																	       (shen/lambda
																		V6825
																		(shen/lambda
																		 B6821
																		 (shen/lambda
																		  L6822
																		  (shen/lambda
																		   Key6823
																		   (shen/lambda
																		    C6824
																		    (shen/is!
																		     V6825
																		     (list
																		      'string
																		      '-->
																		      'symbol)
																		     B6821
																		     L6822
																		     Key6823
																		     C6824))))))
																	       (shen/value
																		'shen.*sigf*)))
																	     (shen/do
																	      (shen/set
																	       'shen.*sigf*
																	       (shen/shen.assoc->
																		'sum
																		(shen/lambda
																		 V6830
																		 (shen/lambda
																		  B6826
																		  (shen/lambda
																		   L6827
																		   (shen/lambda
																		    Key6828
																		    (shen/lambda
																		     C6829
																		     (shen/is!
																		      V6830
																		      (list
																		      (list
																		      'list
																		      'number)
																		      '-->
																		      'number)
																		      B6826
																		      L6827
																		      Key6828
																		      C6829))))))
																		(shen/value
																		 'shen.*sigf*)))
																	      (shen/do
																	       (shen/set
																		'shen.*sigf*
																		(shen/shen.assoc->
																		 'symbol?
																		 (shen/lambda
																		  V6835
																		  (shen/lambda
																		   B6831
																		   (shen/lambda
																		    L6832
																		    (shen/lambda
																		     Key6833
																		     (shen/lambda
																		      C6834
																		      (shen/let
																		       A
																		       (shen/shen.newpv
																			B6831)
																		       (shen/shen.gc
																			B6831
																			(shen/is!
																			V6835
																			(list
																			A
																			'-->
																			'boolean)
																			B6831
																			L6832
																			Key6833
																			C6834))))))))
																		 (shen/value
																		  'shen.*sigf*)))
																	       (shen/do
																		(shen/set
																		 'shen.*sigf*
																		 (shen/shen.assoc->
																		  'systemf
																		  (shen/lambda
																		   V6840
																		   (shen/lambda
																		    B6836
																		    (shen/lambda
																		     L6837
																		     (shen/lambda
																		      Key6838
																		      (shen/lambda
																		       C6839
																		       (shen/is!
																			V6840
																			(list
																			 'symbol
																			 '-->
																			 'symbol)
																			B6836
																			L6837
																			Key6838
																			C6839))))))
																		  (shen/value
																		   'shen.*sigf*)))
																		(shen/do
																		 (shen/set
																		  'shen.*sigf*
																		  (shen/shen.assoc->
																		   'system-S?
																		   (shen/lambda
																		    V6845
																		    (shen/lambda
																		     B6841
																		     (shen/lambda
																		      L6842
																		      (shen/lambda
																		       Key6843
																		       (shen/lambda
																			C6844
																			(shen/is!
																			 V6845
																			 (list
																			  '-->
																			  'boolean)
																			 B6841
																			 L6842
																			 Key6843
																			 C6844))))))
																		   (shen/value
																		    'shen.*sigf*)))
																		 (shen/do
																		  (shen/set
																		   'shen.*sigf*
																		   (shen/shen.assoc->
																		    'tail
																		    (shen/lambda
																		     V6851
																		     (shen/lambda
																		      B6847
																		      (shen/lambda
																		       L6848
																		       (shen/lambda
																			Key6849
																			(shen/lambda
																			 C6850
																			 (shen/let
																			  A
																			  (shen/shen.newpv
																			  B6847)
																			  (shen/shen.gc
																			   B6847
																			   (shen/is!
																			   V6851
																			   (list
																			   (list
																			   'list
																			   A)
																			   '-->
																			   (list
																			    'list
																			    A))
																			   B6847
																			   L6848
																			   Key6849
																			   C6850))))))))
																		    (shen/value
																		     'shen.*sigf*)))
																		  (shen/do
																		   (shen/set
																		    'shen.*sigf*
																		    (shen/shen.assoc->
																		     'tlstr
																		     (shen/lambda
																		      V6856
																		      (shen/lambda
																		       B6852
																		       (shen/lambda
																			L6853
																			(shen/lambda
																			 Key6854
																			 (shen/lambda
																			  C6855
																			  (shen/is!
																			   V6856
																			   (list
																			    'string
																			    '-->
																			    'string)
																			   B6852
																			   L6853
																			   Key6854
																			   C6855))))))
																		     (shen/value
																		      'shen.*sigf*)))
																		   (shen/do
																		    (shen/set
																		     'shen.*sigf*
																		     (shen/shen.assoc->
																		      'tlv
																		      (shen/lambda
																		       V6862
																		       (shen/lambda
																			B6858
																			(shen/lambda
																			 L6859
																			 (shen/lambda
																			  Key6860
																			  (shen/lambda
																			   C6861
																			   (shen/let
																			    A
																			    (shen/shen.newpv
																			     B6858)
																			    (shen/shen.gc
																			     B6858
																			     (shen/is!
																			      V6862
																			      (list
																			      (list
																			      'vector
																			      A)
																			      '-->
																			      (list
																			       'vector
																			       A))
																			      B6858
																			      L6859
																			      Key6860
																			      C6861))))))))
																		      (shen/value
																		       'shen.*sigf*)))
																		    (shen/do
																		     (shen/set
																		      'shen.*sigf*
																		      (shen/shen.assoc->
																		       'tc
																		       (shen/lambda
																			V6867
																			(shen/lambda
																			 B6863
																			 (shen/lambda
																			  L6864
																			  (shen/lambda
																			   Key6865
																			   (shen/lambda
																			    C6866
																			    (shen/is!
																			     V6867
																			     (list
																			      'symbol
																			      '-->
																			      'boolean)
																			     B6863
																			     L6864
																			     Key6865
																			     C6866))))))
																		       (shen/value
																			'shen.*sigf*)))
																		     (shen/do
																		      (shen/set
																		       'shen.*sigf*
																		       (shen/shen.assoc->
																			'tc?
																			(shen/lambda
																			 V6872
																			 (shen/lambda
																			  B6868
																			  (shen/lambda
																			   L6869
																			   (shen/lambda
																			    Key6870
																			    (shen/lambda
																			     C6871
																			     (shen/is!
																			      V6872
																			      (list
																			       '-->
																			       'boolean)
																			      B6868
																			      L6869
																			      Key6870
																			      C6871))))))
																			(shen/value
																			 'shen.*sigf*)))
																		      (shen/do
																		       (shen/set
																			'shen.*sigf*
																			(shen/shen.assoc->
																			 'thaw
																			 (shen/lambda
																			  V6877
																			  (shen/lambda
																			   B6873
																			   (shen/lambda
																			    L6874
																			    (shen/lambda
																			     Key6875
																			     (shen/lambda
																			      C6876
																			      (shen/let
																			       A
																			       (shen/shen.newpv
																				B6873)
																			       (shen/shen.gc
																				B6873
																				(shen/is!
																				V6877
																				(list
																				(list
																				'lazy
																				A)
																				'-->
																				A)
																				B6873
																				L6874
																				Key6875
																				C6876))))))))
																			 (shen/value
																			  'shen.*sigf*)))
																		       (shen/do
																			(shen/set
																			 'shen.*sigf*
																			 (shen/shen.assoc->
																			  'track
																			  (shen/lambda
																			   V6882
																			   (shen/lambda
																			    B6878
																			    (shen/lambda
																			     L6879
																			     (shen/lambda
																			      Key6880
																			      (shen/lambda
																			       C6881
																			       (shen/is!
																				V6882
																				(list
																				 'symbol
																				 '-->
																				 'symbol)
																				B6878
																				L6879
																				Key6880
																				C6881))))))
																			  (shen/value
																			   'shen.*sigf*)))
																			(shen/do
																			 (shen/set
																			  'shen.*sigf*
																			  (shen/shen.assoc->
																			   'tracked
																			   (shen/lambda
																			    V6887
																			    (shen/lambda
																			     B6883
																			     (shen/lambda
																			      L6884
																			      (shen/lambda
																			       Key6885
																			       (shen/lambda
																				C6886
																				(shen/is!
																				 V6887
																				 (list
																				  '-->
																				  (list
																				   'list
																				   'symbol))
																				 B6883
																				 L6884
																				 Key6885
																				 C6886))))))
																			   (shen/value
																			    'shen.*sigf*)))
																			 (shen/do
																			  (shen/set
																			   'shen.*sigf*
																			   (shen/shen.assoc->
																			    'trap-error
																			    (shen/lambda
																			     V6892
																			     (shen/lambda
																			      B6888
																			      (shen/lambda
																			       L6889
																			       (shen/lambda
																				Key6890
																				(shen/lambda
																				 C6891
																				 (shen/let
																				  A
																				  (shen/shen.newpv
																				   B6888)
																				  (shen/shen.gc
																				   B6888
																				   (shen/is!
																				   V6892
																				   (list
																				   A
																				   '-->
																				   (list
																				   (list
																				   'exception
																				   '-->
																				   A)
																				   '-->
																				   A))
																				   B6888
																				   L6889
																				   Key6890
																				   C6891))))))))
																			    (shen/value
																			     'shen.*sigf*)))
																			  (shen/do
																			   (shen/set
																			    'shen.*sigf*
																			    (shen/shen.assoc->
																			     'tuple?
																			     (shen/lambda
																			      V6897
																			      (shen/lambda
																			       B6893
																			       (shen/lambda
																				L6894
																				(shen/lambda
																				 Key6895
																				 (shen/lambda
																				  C6896
																				  (shen/let
																				   A
																				   (shen/shen.newpv
																				    B6893)
																				   (shen/shen.gc
																				    B6893
																				    (shen/is!
																				     V6897
																				     (list
																				      A
																				      '-->
																				      'boolean)
																				     B6893
																				     L6894
																				     Key6895
																				     C6896))))))))
																			     (shen/value
																			      'shen.*sigf*)))
																			   (shen/do
																			    (shen/set
																			     'shen.*sigf*
																			     (shen/shen.assoc->
																			      'unabsolute
																			      (shen/lambda
																			       V6902
																			       (shen/lambda
																				B6898
																				(shen/lambda
																				 L6899
																				 (shen/lambda
																				  Key6900
																				  (shen/lambda
																				   C6901
																				   (shen/is!
																				    V6902
																				    (list
																				     'string
																				     '-->
																				     (list
																				      'list
																				      'string))
																				    B6898
																				    L6899
																				    Key6900
																				    C6901))))))
																			      (shen/value
																			       'shen.*sigf*)))
																			    (shen/do
																			     (shen/set
																			      'shen.*sigf*
																			      (shen/shen.assoc->
																			       'undefmacro
																			       (shen/lambda
																				V6907
																				(shen/lambda
																				 B6903
																				 (shen/lambda
																				  L6904
																				  (shen/lambda
																				   Key6905
																				   (shen/lambda
																				    C6906
																				    (shen/is!
																				     V6907
																				     (list
																				      'symbol
																				      '-->
																				      'symbol)
																				     B6903
																				     L6904
																				     Key6905
																				     C6906))))))
																			       (shen/value
																				'shen.*sigf*)))
																			     (shen/do
																			      (shen/set
																			       'shen.*sigf*
																			       (shen/shen.assoc->
																				'union
																				(shen/lambda
																				 V6914
																				 (shen/lambda
																				  B6910
																				  (shen/lambda
																				   L6911
																				   (shen/lambda
																				    Key6912
																				    (shen/lambda
																				     C6913
																				     (shen/let
																				      A
																				      (shen/shen.newpv
																				       B6910)
																				      (shen/shen.gc
																				       B6910
																				       (shen/is!
																				       V6914
																				       (list
																				       (list
																				       'list
																				       A)
																				       '-->
																				       (list
																					(list
																					'list
																					A)
																					'-->
																					(list
																					 'list
																					 A)))
																				       B6910
																				       L6911
																				       Key6912
																				       C6913))))))))
																				(shen/value
																				 'shen.*sigf*)))
																			      (shen/do
																			       (shen/set
																				'shen.*sigf*
																				(shen/shen.assoc->
																				 'unprofile
																				 (shen/lambda
																				  V6919
																				  (shen/lambda
																				   B6915
																				   (shen/lambda
																				    L6916
																				    (shen/lambda
																				     Key6917
																				     (shen/lambda
																				      C6918
																				      (shen/is!
																				       V6919
																				       (list
																					'symbol
																					'-->
																					'symbol)
																				       B6915
																				       L6916
																				       Key6917
																				       C6918))))))
																				 (shen/value
																				  'shen.*sigf*)))
																			       (shen/do
																				(shen/set
																				 'shen.*sigf*
																				 (shen/shen.assoc->
																				  'untrack
																				  (shen/lambda
																				   V6924
																				   (shen/lambda
																				    B6920
																				    (shen/lambda
																				     L6921
																				     (shen/lambda
																				      Key6922
																				      (shen/lambda
																				       C6923
																				       (shen/is!
																					V6924
																					(list
																					 'symbol
																					 '-->
																					 'symbol)
																					B6920
																					L6921
																					Key6922
																					C6923))))))
																				  (shen/value
																				   'shen.*sigf*)))
																				(shen/do
																				 (shen/set
																				  'shen.*sigf*
																				  (shen/shen.assoc->
																				   'userdefs
																				   (shen/lambda
																				    V6929
																				    (shen/lambda
																				     B6925
																				     (shen/lambda
																				      L6926
																				      (shen/lambda
																				       Key6927
																				       (shen/lambda
																					C6928
																					(shen/is!
																					 V6929
																					 (list
																					  '-->
																					  (list
																					   'list
																					   'symbol))
																					 B6925
																					 L6926
																					 Key6927
																					 C6928))))))
																				   (shen/value
																				    'shen.*sigf*)))
																				 (shen/do
																				  (shen/set
																				   'shen.*sigf*
																				   (shen/shen.assoc->
																				    'variable?
																				    (shen/lambda
																				     V6934
																				     (shen/lambda
																				      B6930
																				      (shen/lambda
																				       L6931
																				       (shen/lambda
																					Key6932
																					(shen/lambda
																					 C6933
																					 (shen/let
																					  A
																					  (shen/shen.newpv
																					   B6930)
																					  (shen/shen.gc
																					   B6930
																					   (shen/is!
																					   V6934
																					   (list
																					   A
																					   '-->
																					   'boolean)
																					   B6930
																					   L6931
																					   Key6932
																					   C6933))))))))
																				    (shen/value
																				     'shen.*sigf*)))
																				  (shen/do
																				   (shen/set
																				    'shen.*sigf*
																				    (shen/shen.assoc->
																				     'vector?
																				     (shen/lambda
																				      V6939
																				      (shen/lambda
																				       B6935
																				       (shen/lambda
																					L6936
																					(shen/lambda
																					 Key6937
																					 (shen/lambda
																					  C6938
																					  (shen/let
																					   A
																					   (shen/shen.newpv
																					    B6935)
																					   (shen/shen.gc
																					    B6935
																					    (shen/is!
																					     V6939
																					     (list
																					     A
																					     '-->
																					     'boolean)
																					     B6935
																					     L6936
																					     Key6937
																					     C6938))))))))
																				     (shen/value
																				      'shen.*sigf*)))
																				   (shen/do
																				    (shen/set
																				     'shen.*sigf*
																				     (shen/shen.assoc->
																				      'version
																				      (shen/lambda
																				       V6944
																				       (shen/lambda
																					B6940
																					(shen/lambda
																					 L6941
																					 (shen/lambda
																					  Key6942
																					  (shen/lambda
																					   C6943
																					   (shen/is!
																					    V6944
																					    (list
																					     '-->
																					     'string)
																					    B6940
																					    L6941
																					    Key6942
																					    C6943))))))
																				      (shen/value
																				       'shen.*sigf*)))
																				    (shen/do
																				     (shen/set
																				      'shen.*sigf*
																				      (shen/shen.assoc->
																				       'write-to-file
																				       (shen/lambda
																					V6949
																					(shen/lambda
																					 B6945
																					 (shen/lambda
																					  L6946
																					  (shen/lambda
																					   Key6947
																					   (shen/lambda
																					    C6948
																					    (shen/let
																					     A
																					     (shen/shen.newpv
																					      B6945)
																					     (shen/shen.gc
																					      B6945
																					      (shen/is!
																					      V6949
																					      (list
																					      'string
																					      '-->
																					      (list
																					      A
																					      '-->
																					      A))
																					      B6945
																					      L6946
																					      Key6947
																					      C6948))))))))
																				       (shen/value
																					'shen.*sigf*)))
																				     (shen/do
																				      (shen/set
																				       'shen.*sigf*
																				       (shen/shen.assoc->
																					'write-byte
																					(shen/lambda
																					 V6954
																					 (shen/lambda
																					  B6950
																					  (shen/lambda
																					   L6951
																					   (shen/lambda
																					    Key6952
																					    (shen/lambda
																					     C6953
																					     (shen/is!
																					      V6954
																					      (list
																					       'number
																					       '-->
																					       (list
																						(list
																						 'stream
																						 'out)
																						'-->
																						'number))
																					      B6950
																					      L6951
																					      Key6952
																					      C6953))))))
																					(shen/value
																					 'shen.*sigf*)))
																				      (shen/do
																				       (shen/set
																					'shen.*sigf*
																					(shen/shen.assoc->
																					 'write-string
																					 (shen/lambda
																					  V6959
																					  (shen/lambda
																					   B6955
																					   (shen/lambda
																					    L6956
																					    (shen/lambda
																					     Key6957
																					     (shen/lambda
																					      C6958
																					      (shen/is!
																					       V6959
																					       (list
																						'string
																						'-->
																						(list
																						 (list
																						 'stream
																						 'out)
																						 '-->
																						 'string))
																					       B6955
																					       L6956
																					       Key6957
																					       C6958))))))
																					 (shen/value
																					  'shen.*sigf*)))
																				       (shen/do
																					(shen/set
																					 'shen.*sigf*
																					 (shen/shen.assoc->
																					  'y-or-n?
																					  (shen/lambda
																					   V6964
																					   (shen/lambda
																					    B6960
																					    (shen/lambda
																					     L6961
																					     (shen/lambda
																					      Key6962
																					      (shen/lambda
																					       C6963
																					       (shen/is!
																						V6964
																						(list
																						 'string
																						 '-->
																						 'boolean)
																						B6960
																						L6961
																						Key6962
																						C6963))))))
																					  (shen/value
																					   'shen.*sigf*)))
																					(shen/do
																					 (shen/set
																					  'shen.*sigf*
																					  (shen/shen.assoc->
																					   '>
																					   (shen/lambda
																					    V6969
																					    (shen/lambda
																					     B6965
																					     (shen/lambda
																					      L6966
																					      (shen/lambda
																					       Key6967
																					       (shen/lambda
																						C6968
																						(shen/is!
																						 V6969
																						 (list
																						  'number
																						  '-->
																						  (list
																						  'number
																						  '-->
																						  'boolean))
																						 B6965
																						 L6966
																						 Key6967
																						 C6968))))))
																					   (shen/value
																					    'shen.*sigf*)))
																					 (shen/do
																					  (shen/set
																					   'shen.*sigf*
																					   (shen/shen.assoc->
																					    '<
																					    (shen/lambda
																					     V6974
																					     (shen/lambda
																					      B6970
																					      (shen/lambda
																					       L6971
																					       (shen/lambda
																						Key6972
																						(shen/lambda
																						 C6973
																						 (shen/is!
																						  V6974
																						  (list
																						   'number
																						   '-->
																						   (list
																						   'number
																						   '-->
																						   'boolean))
																						  B6970
																						  L6971
																						  Key6972
																						  C6973))))))
																					    (shen/value
																					     'shen.*sigf*)))
																					  (shen/do
																					   (shen/set
																					    'shen.*sigf*
																					    (shen/shen.assoc->
																					     '>=
																					     (shen/lambda
																					      V6979
																					      (shen/lambda
																					       B6975
																					       (shen/lambda
																						L6976
																						(shen/lambda
																						 Key6977
																						 (shen/lambda
																						  C6978
																						  (shen/is!
																						   V6979
																						   (list
																						    'number
																						    '-->
																						    (list
																						    'number
																						    '-->
																						    'boolean))
																						   B6975
																						   L6976
																						   Key6977
																						   C6978))))))
																					     (shen/value
																					      'shen.*sigf*)))
																					   (shen/do
																					    (shen/set
																					     'shen.*sigf*
																					     (shen/shen.assoc->
																					      '<=
																					      (shen/lambda
																					       V6984
																					       (shen/lambda
																						B6980
																						(shen/lambda
																						 L6981
																						 (shen/lambda
																						  Key6982
																						  (shen/lambda
																						   C6983
																						   (shen/is!
																						    V6984
																						    (list
																						     'number
																						     '-->
																						     (list
																						     'number
																						     '-->
																						     'boolean))
																						    B6980
																						    L6981
																						    Key6982
																						    C6983))))))
																					      (shen/value
																					       'shen.*sigf*)))
																					    (shen/do
																					     (shen/set
																					      'shen.*sigf*
																					      (shen/shen.assoc->
																					       '=
																					       (shen/lambda
																						V6989
																						(shen/lambda
																						 B6985
																						 (shen/lambda
																						  L6986
																						  (shen/lambda
																						   Key6987
																						   (shen/lambda
																						    C6988
																						    (shen/let
																						     A
																						     (shen/shen.newpv
																						      B6985)
																						     (shen/shen.gc
																						      B6985
																						      (shen/is!
																						      V6989
																						      (list
																						      A
																						      '-->
																						      (list
																						      A
																						      '-->
																						      'boolean))
																						      B6985
																						      L6986
																						      Key6987
																						      C6988))))))))
																					       (shen/value
																						'shen.*sigf*)))
																					     (shen/do
																					      (shen/set
																					       'shen.*sigf*
																					       (shen/shen.assoc->
																						'+
																						(shen/lambda
																						 V6994
																						 (shen/lambda
																						  B6990
																						  (shen/lambda
																						   L6991
																						   (shen/lambda
																						    Key6992
																						    (shen/lambda
																						     C6993
																						     (shen/is!
																						      V6994
																						      (list
																						       'number
																						       '-->
																						       (list
																							'number
																							'-->
																							'number))
																						      B6990
																						      L6991
																						      Key6992
																						      C6993))))))
																						(shen/value
																						 'shen.*sigf*)))
																					      (shen/do
																					       (shen/set
																						'shen.*sigf*
																						(shen/shen.assoc->
																						 '/
																						 (shen/lambda
																						  V6999
																						  (shen/lambda
																						   B6995
																						   (shen/lambda
																						    L6996
																						    (shen/lambda
																						     Key6997
																						     (shen/lambda
																						      C6998
																						      (shen/is!
																						       V6999
																						       (list
																							'number
																							'-->
																							(list
																							 'number
																							 '-->
																							 'number))
																						       B6995
																						       L6996
																						       Key6997
																						       C6998))))))
																						 (shen/value
																						  'shen.*sigf*)))
																					       (shen/do
																						(shen/set
																						 'shen.*sigf*
																						 (shen/shen.assoc->
																						  '-
																						  (shen/lambda
																						   V7004
																						   (shen/lambda
																						    B7000
																						    (shen/lambda
																						     L7001
																						     (shen/lambda
																						      Key7002
																						      (shen/lambda
																						       C7003
																						       (shen/is!
																							V7004
																							(list
																							 'number
																							 '-->
																							 (list
																							 'number
																							 '-->
																							 'number))
																							B7000
																							L7001
																							Key7002
																							C7003))))))
																						  (shen/value
																						   'shen.*sigf*)))
																						(shen/do
																						 (shen/set
																						  'shen.*sigf*
																						  (shen/shen.assoc->
																						   '*
																						   (shen/lambda
																						    V7009
																						    (shen/lambda
																						     B7005
																						     (shen/lambda
																						      L7006
																						      (shen/lambda
																						       Key7007
																						       (shen/lambda
																							C7008
																							(shen/is!
																							 V7009
																							 (list
																							  'number
																							  '-->
																							  (list
																							  'number
																							  '-->
																							  'number))
																							 B7005
																							 L7006
																							 Key7007
																							 C7008))))))
																						   (shen/value
																						    'shen.*sigf*)))
																						 (shen/set
																						  'shen.*sigf*
																						  (shen/shen.assoc->
																						   '==
																						   (shen/lambda
																						    V7014
																						    (shen/lambda
																						     B7010
																						     (shen/lambda
																						      L7011
																						      (shen/lambda
																						       Key7012
																						       (shen/lambda
																							C7013
																							(shen/let
																							 A
																							 (shen/shen.newpv
																							  B7010)
																							 (shen/shen.gc
																							  B7010
																							  (shen/let
																							   B
																							   (shen/shen.newpv
																							   B7010)
																							   (shen/shen.gc
																							    B7010
																							    (shen/is!
																							    V7014
																							    (list
																							    A
																							    '-->
																							    (list
																							    B
																							    '-->
																							    'boolean))
																							    B7010
																							    L7011
																							    Key7012
																							    C7013))))))))))
																						   (shen/value
																						    'shen.*sigf*)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(defun shen/shen.initialise-lambda-forms nil
  (shen/do
   (shen/shen.set-lambda-form-entry
    (append (list 'shen.tuple)
	    (shen/lambda Y954 (shen/shen.tuple Y954))))
   (shen/do
    (shen/shen.set-lambda-form-entry
     (append (list 'shen.pvar)
	     (shen/lambda Y955 (shen/shen.pvar Y955))))
    (shen/do
     (shen/shen.set-lambda-form-entry
      (append (list 'shen.dictionary)
	      (shen/lambda Y956 (shen/shen.dictionary Y956))))
     (shen/do
      (shen/shen.set-lambda-form-entry
       (append (list 'shen.print-prolog-vector)
	       (shen/lambda Y957 (shen/shen.print-prolog-vector Y957))))
      (shen/do
       (shen/shen.set-lambda-form-entry
	(append (list 'shen.print-freshterm)
		(shen/lambda Y958 (shen/shen.print-freshterm Y958))))
       (shen/do
	(shen/shen.set-lambda-form-entry
	 (append (list 'shen.printF)
		 (shen/lambda Y959 (shen/shen.printF Y959))))
	(shen/do
	 (shen/shen.set-lambda-form-entry
	  (append (list 'absolute)
		  (shen/lambda Y960 (shen/absolute Y960))))
	 (shen/do
	  (shen/shen.set-lambda-form-entry
	   (append (list 'absvector?)
		   (shen/lambda Y961 (shen/absvector? Y961))))
	  (shen/do
	   (shen/shen.set-lambda-form-entry
	    (append (list 'absvector)
		    (shen/lambda Y962 (shen/absvector Y962))))
	   (shen/do
	    (shen/shen.set-lambda-form-entry
	     (append (list 'address->)
		     (shen/lambda Y963
				  (shen/lambda Y964
					       (shen/lambda Y965
							    (shen/address->
							     Y963 Y964
							     Y965))))))
	    (shen/do
	     (shen/shen.set-lambda-form-entry
	      (append (list 'adjoin)
		      (shen/lambda Y966
				   (shen/lambda Y967
						(shen/adjoin Y966 Y967)))))
	     (shen/do
	      (shen/shen.set-lambda-form-entry
	       (append (list 'and)
		       (shen/lambda Y968
				    (shen/lambda Y969
						 (shen/and Y968 Y969)))))
	      (shen/do
	       (shen/shen.set-lambda-form-entry
		(append (list 'append)
			(shen/lambda Y970
				     (shen/lambda Y971
						  (shen/append Y970
							       Y971)))))
	       (shen/do
		(shen/shen.set-lambda-form-entry
		 (append (list 'arity)
			 (shen/lambda Y972 (shen/arity Y972))))
		(shen/do
		 (shen/shen.set-lambda-form-entry
		  (append (list 'assoc)
			  (shen/lambda Y973
				       (shen/lambda Y974
						    (shen/assoc Y973
								Y974)))))
		 (shen/do
		  (shen/shen.set-lambda-form-entry
		   (append (list 'atom?)
			   (shen/lambda Y975 (shen/atom? Y975))))
		  (shen/do
		   (shen/shen.set-lambda-form-entry
		    (append (list 'boolean?)
			    (shen/lambda Y976 (shen/boolean? Y976))))
		   (shen/do
		    (shen/shen.set-lambda-form-entry
		     (append (list 'bootstrap)
			     (shen/lambda Y977 (shen/bootstrap Y977))))
		    (shen/do
		     (shen/shen.set-lambda-form-entry
		      (append (list 'bound?)
			      (shen/lambda Y978 (shen/bound? Y978))))
		     (shen/do
		      (shen/shen.set-lambda-form-entry
		       (append (list 'bind)
			       (shen/lambda Y979
					    (shen/lambda Y980
							 (shen/lambda
							  Y981
							  (shen/lambda
							   Y982
							   (shen/lambda
							    Y983
							    (shen/lambda
							     Y984
							     (shen/bind
							      Y979
							      Y980
							      Y981
							      Y982
							      Y983
							      Y984)))))))))
		      (shen/do
		       (shen/shen.set-lambda-form-entry
			(append (list 'call)
				(shen/lambda Y985
					     (shen/lambda Y986
							  (shen/lambda
							   Y987
							   (shen/lambda
							    Y988
							    (shen/lambda
							     Y989
							     (shen/call
							      Y985
							      Y986
							      Y987
							      Y988
							      Y989))))))))
		       (shen/do
			(shen/shen.set-lambda-form-entry
			 (append (list 'cd)
				 (shen/lambda Y990 (shen/cd Y990))))
			(shen/do
			 (shen/shen.set-lambda-form-entry
			  (append (list 'char-stream?)
				  (shen/lambda Y991
					       (shen/char-stream? Y991))))
			 (shen/do
			  (shen/shen.set-lambda-form-entry
			   (append (list 'compile)
				   (shen/lambda Y992
						(shen/lambda Y993
							     (shen/compile
							      Y992
							      Y993)))))
			  (shen/do
			   (shen/shen.set-lambda-form-entry
			    (append (list 'concat)
				    (shen/lambda Y994
						 (shen/lambda Y995
							      (shen/concat
							       Y994
							       Y995)))))
			   (shen/do
			    (shen/shen.set-lambda-form-entry
			     (append (list 'cons)
				     (shen/lambda Y996
						  (shen/lambda Y997
							       (append
								(list
								 Y996)
								Y997)))))
			    (shen/do
			     (shen/shen.set-lambda-form-entry
			      (append (list 'cons?)
				      (shen/lambda Y998
						   (shen/cons? Y998))))
			     (shen/do
			      (shen/shen.set-lambda-form-entry
			       (append (list 'cn)
				       (shen/lambda Y999
						    (shen/lambda Y1000
								 (shen/cn
								  Y999
								  Y1000)))))
			      (shen/do
			       (shen/shen.set-lambda-form-entry
				(append (list 'close)
					(shen/lambda Y1001
						     (shen/close Y1001))))
			       (shen/do
				(shen/shen.set-lambda-form-entry
				 (append (list 'declare)
					 (shen/lambda Y1002
						      (shen/lambda
						       Y1003
						       (shen/declare
							Y1002 Y1003)))))
				(shen/do
				 (shen/shen.set-lambda-form-entry
				  (append (list 'destroy)
					  (shen/lambda Y1004
						       (shen/destroy
							Y1004))))
				 (shen/do
				  (shen/shen.set-lambda-form-entry
				   (append (list 'difference)
					   (shen/lambda Y1005
							(shen/lambda
							 Y1006
							 (shen/difference
							  Y1005 Y1006)))))
				  (shen/do
				   (shen/shen.set-lambda-form-entry
				    (append (list 'do)
					    (shen/lambda Y1007
							 (shen/lambda
							  Y1008
							  (shen/do
							   Y1007 Y1008)))))
				   (shen/do
				    (shen/shen.set-lambda-form-entry
				     (append (list 'element?)
					     (shen/lambda Y1009
							  (shen/lambda
							   Y1010
							   (shen/element?
							    Y1009
							    Y1010)))))
				    (shen/do
				     (shen/shen.set-lambda-form-entry
				      (append (list 'empty?)
					      (shen/lambda Y1011
							   (shen/empty?
							    Y1011))))
				     (shen/do
				      (shen/shen.set-lambda-form-entry
				       (append
					(list 'enable-type-theory)
					(shen/lambda Y1012
						     (shen/enable-type-theory
						      Y1012))))
				      (shen/do
				       (shen/shen.set-lambda-form-entry
					(append (list 'external)
						(shen/lambda Y1013
							     (shen/external
							      Y1013))))
				       (shen/do
					(shen/shen.set-lambda-form-entry
					 (append
					  (list 'error-to-string)
					  (shen/lambda Y1014
						       (shen/error-to-string
							Y1014))))
					(shen/do
					 (shen/shen.set-lambda-form-entry
					  (append (list 'eval)
						  (shen/lambda Y1015
							       (shen/eval
								Y1015))))
					 (shen/do
					  (shen/shen.set-lambda-form-entry
					   (append (list 'eval-kl)
						   (shen/lambda Y1016
								(shen/eval-kl
								 Y1016))))
					  (shen/do
					   (shen/shen.set-lambda-form-entry
					    (append (list 'explode)
						    (shen/lambda Y1017
								 (shen/explode
								  Y1017))))
					   (shen/do
					    (shen/shen.set-lambda-form-entry
					     (append (list 'external)
						     (shen/lambda
						      Y1018
						      (shen/external
						       Y1018))))
					    (shen/do
					     (shen/shen.set-lambda-form-entry
					      (append
					       (list 'factorise)
					       (shen/lambda Y1019
							    (shen/factorise
							     Y1019))))
					     (shen/do
					      (shen/shen.set-lambda-form-entry
					       (append (list 'fail-if)
						       (shen/lambda
							Y1020
							(shen/lambda
							 Y1021
							 (shen/fail-if
							  Y1020 Y1021)))))
					      (shen/do
					       (shen/shen.set-lambda-form-entry
						(append (list 'fix)
							(shen/lambda
							 Y1022
							 (shen/lambda
							  Y1023
							  (shen/fix
							   Y1022 Y1023)))))
					       (shen/do
						(shen/shen.set-lambda-form-entry
						 (append
						  (list 'findall)
						  (shen/lambda Y1024
							       (shen/lambda
								Y1025
								(shen/lambda
								 Y1026
								 (shen/lambda
								  Y1027
								  (shen/lambda
								   Y1028
								   (shen/lambda
								    Y1029
								    (shen/lambda
								     Y1030
								     (shen/findall
								      Y1024
								      Y1025
								      Y1026
								      Y1027
								      Y1028
								      Y1029
								      Y1030))))))))))
						(shen/do
						 (shen/shen.set-lambda-form-entry
						  (append (list 'fork)
							  (shen/lambda
							   Y1031
							   (shen/lambda
							    Y1032
							    (shen/lambda
							     Y1033
							     (shen/lambda
							      Y1034
							      (shen/lambda
							       Y1035
							       (shen/fork
								Y1031
								Y1032
								Y1033
								Y1034
								Y1035))))))))
						 (shen/do
						  (shen/shen.set-lambda-form-entry
						   (append
						    (list 'freeze)
						    (shen/lambda Y1036
								 (shen/freeze
								  Y1036))))
						  (shen/do
						   (shen/shen.set-lambda-form-entry
						    (append
						     (list 'fst)
						     (shen/lambda
						      Y1037
						      (shen/fst Y1037))))
						   (shen/do
						    (shen/shen.set-lambda-form-entry
						     (append
						      (list 'fn)
						      (shen/lambda
						       Y1038
						       (shen/fn Y1038))))
						    (shen/do
						     (shen/shen.set-lambda-form-entry
						      (append
						       (list 'function)
						       (shen/lambda
							Y1039
							(shen/function
							 Y1039))))
						     (shen/do
						      (shen/shen.set-lambda-form-entry
						       (append
							(list 'gensym)
							(shen/lambda
							 Y1040
							 (shen/gensym
							  Y1040))))
						      (shen/do
						       (shen/shen.set-lambda-form-entry
							(append
							 (list 'get)
							 (shen/lambda
							  Y1041
							  (shen/lambda
							   Y1042
							   (shen/lambda
							    Y1043
							    (shen/get
							     Y1041
							     Y1042
							     Y1043))))))
						       (shen/do
							(shen/shen.set-lambda-form-entry
							 (append
							  (list
							   'get-time)
							  (shen/lambda
							   Y1044
							   (shen/get-time
							    Y1044))))
							(shen/do
							 (shen/shen.set-lambda-form-entry
							  (append
							   (list
							    'address->)
							   (shen/lambda
							    Y1045
							    (shen/lambda
							     Y1046
							     (shen/lambda
							      Y1047
							      (shen/address->
							       Y1045
							       Y1046
							       Y1047))))))
							 (shen/do
							  (shen/shen.set-lambda-form-entry
							   (append
							    (list
							     '<-address)
							    (shen/lambda
							     Y1048
							     (shen/lambda
							      Y1049
							      (shen/<-address
							       Y1048
							       Y1049)))))
							  (shen/do
							   (shen/shen.set-lambda-form-entry
							    (append
							     (list
							      '<-vector)
							     (shen/lambda
							      Y1050
							      (shen/lambda
							       Y1051
							       (shen/<-vector
								Y1050
								Y1051)))))
							   (shen/do
							    (shen/shen.set-lambda-form-entry
							     (append
							      (list '>)
							      (shen/lambda
							       Y1052
							       (shen/lambda
								Y1053
								(shen/>
								 Y1052
								 Y1053)))))
							    (shen/do
							     (shen/shen.set-lambda-form-entry
							      (append
							       (list
								'>=)
							       (shen/lambda
								Y1054
								(shen/lambda
								 Y1055
								 (shen/>=
								  Y1054
								  Y1055)))))
							     (shen/do
							      (shen/shen.set-lambda-form-entry
							       (append
								(list
								 '=)
								(shen/lambda
								 Y1056
								 (shen/lambda
								  Y1057
								  (shen/=
								   Y1056
								   Y1057)))))
							      (shen/do
							       (shen/shen.set-lambda-form-entry
								(append
								 (list
								  'hash)
								 (shen/lambda
								  Y1058
								  (shen/lambda
								   Y1059
								   (shen/hash
								    Y1058
								    Y1059)))))
							       (shen/do
								(shen/shen.set-lambda-form-entry
								 (append
								  (list
								   'hd)
								  (shen/lambda
								   Y1060
								   (shen/hd
								    Y1060))))
								(shen/do
								 (shen/shen.set-lambda-form-entry
								  (append
								   (list
								    'hdv)
								   (shen/lambda
								    Y1061
								    (shen/hdv
								     Y1061))))
								 (shen/do
								  (shen/shen.set-lambda-form-entry
								   (append
								    (list
								     'hdstr)
								    (shen/lambda
								     Y1062
								     (shen/hdstr
								      Y1062))))
								  (shen/do
								   (shen/shen.set-lambda-form-entry
								    (append
								     (list
								      'head)
								     (shen/lambda
								      Y1063
								      (shen/head
								       Y1063))))
								   (shen/do
								    (shen/shen.set-lambda-form-entry
								     (append
								      (list
								       'hush)
								      (shen/lambda
								       Y1064
								       (shen/hush
									Y1064))))
								    (shen/do
								     (shen/shen.set-lambda-form-entry
								      (append
								       (list
									'if)
								       (shen/lambda
									Y1065
									(shen/lambda
									 Y1066
									 (shen/lambda
									  Y1067
									  (shen/if
									   Y1065
									   Y1066
									   Y1067))))))
								     (shen/do
								      (shen/shen.set-lambda-form-entry
								       (append
									(list
									 'include)
									(shen/lambda
									 Y1068
									 (shen/include
									  Y1068))))
								      (shen/do
								       (shen/shen.set-lambda-form-entry
									(append
									 (list
									  'in-package)
									 (shen/lambda
									  Y1069
									  (shen/in-package
									   Y1069))))
								       (shen/do
									(shen/shen.set-lambda-form-entry
									 (append
									  (list
									   'integer?)
									  (shen/lambda
									   Y1070
									   (shen/integer?
									    Y1070))))
									(shen/do
									 (shen/shen.set-lambda-form-entry
									  (append
									   (list
									    'internal)
									   (shen/lambda
									    Y1071
									    (shen/internal
									     Y1071))))
									 (shen/do
									  (shen/shen.set-lambda-form-entry
									   (append
									    (list
									     'intern)
									    (shen/lambda
									     Y1072
									     (shen/intern
									      Y1072))))
									  (shen/do
									   (shen/shen.set-lambda-form-entry
									    (append
									     (list
									      'input)
									     (shen/lambda
									      Y1073
									      (shen/input
									       Y1073))))
									   (shen/do
									    (shen/shen.set-lambda-form-entry
									     (append
									      (list
									       'input+)
									      (shen/lambda
									       Y1074
									       (shen/lambda
										Y1075
										(shen/input+
										 Y1074
										 Y1075)))))
									    (shen/do
									     (shen/shen.set-lambda-form-entry
									      (append
									       (list
										'include-all-but)
									       (shen/lambda
										Y1076
										(shen/include-all-but
										 Y1076))))
									     (shen/do
									      (shen/shen.set-lambda-form-entry
									       (append
										(list
										 'intersection)
										(shen/lambda
										 Y1077
										 (shen/lambda
										  Y1078
										  (shen/intersection
										   Y1077
										   Y1078)))))
									      (shen/do
									       (shen/shen.set-lambda-form-entry
										(append
										 (list
										  'internal)
										 (shen/lambda
										  Y1079
										  (shen/internal
										   Y1079))))
									       (shen/do
										(shen/shen.set-lambda-form-entry
										 (append
										  (list
										   'is)
										  (shen/lambda
										   Y1080
										   (shen/lambda
										    Y1081
										    (shen/lambda
										     Y1082
										     (shen/lambda
										      Y1083
										      (shen/lambda
										       Y1084
										       (shen/lambda
											Y1085
											(shen/is
											 Y1080
											 Y1081
											 Y1082
											 Y1083
											 Y1084
											 Y1085)))))))))
										(shen/do
										 (shen/shen.set-lambda-form-entry
										  (append
										   (list
										    'is!)
										   (shen/lambda
										    Y1086
										    (shen/lambda
										     Y1087
										     (shen/lambda
										      Y1088
										      (shen/lambda
										       Y1089
										       (shen/lambda
											Y1090
											(shen/lambda
											 Y1091
											 (shen/is!
											  Y1086
											  Y1087
											  Y1088
											  Y1089
											  Y1090
											  Y1091)))))))))
										 (shen/do
										  (shen/shen.set-lambda-form-entry
										   (append
										    (list
										     'length)
										    (shen/lambda
										     Y1092
										     (shen/length
										      Y1092))))
										  (shen/do
										   (shen/shen.set-lambda-form-entry
										    (append
										     (list
										      'limit)
										     (shen/lambda
										      Y1093
										      (shen/limit
										       Y1093))))
										   (shen/do
										    (shen/shen.set-lambda-form-entry
										     (append
										      (list
										       'lineread)
										      (shen/lambda
										       Y1094
										       (shen/lineread
											Y1094))))
										    (shen/do
										     (shen/shen.set-lambda-form-entry
										      (append
										       (list
											'load)
										       (shen/lambda
											Y1095
											(shen/load
											 Y1095))))
										     (shen/do
										      (shen/shen.set-lambda-form-entry
										       (append
											(list
											 '<)
											(shen/lambda
											 Y1096
											 (shen/lambda
											  Y1097
											  (shen/<
											   Y1096
											   Y1097)))))
										      (shen/do
										       (shen/shen.set-lambda-form-entry
											(append
											 (list
											  '<=)
											 (shen/lambda
											  Y1098
											  (shen/lambda
											   Y1099
											   (shen/<=
											    Y1098
											    Y1099)))))
										       (shen/do
											(shen/shen.set-lambda-form-entry
											 (append
											  (list
											   'vector)
											  (shen/lambda
											   Y1100
											   (shen/vector
											    Y1100))))
											(shen/do
											 (shen/shen.set-lambda-form-entry
											  (append
											   (list
											    'macroexpand)
											   (shen/lambda
											    Y1101
											    (shen/macroexpand
											     Y1101))))
											 (shen/do
											  (shen/shen.set-lambda-form-entry
											   (append
											    (list
											     'map)
											    (shen/lambda
											     Y1102
											     (shen/lambda
											      Y1103
											      (shen/map
											       Y1102
											       Y1103)))))
											  (shen/do
											   (shen/shen.set-lambda-form-entry
											    (append
											     (list
											      'mapcan)
											     (shen/lambda
											      Y1104
											      (shen/lambda
											       Y1105
											       (shen/mapcan
												Y1104
												Y1105)))))
											   (shen/do
											    (shen/shen.set-lambda-form-entry
											     (append
											      (list
											       'maxinferences)
											      (shen/lambda
											       Y1106
											       (shen/maxinferences
												Y1106))))
											    (shen/do
											     (shen/shen.set-lambda-form-entry
											      (append
											       (list
												'nl)
											       (shen/lambda
												Y1107
												(shen/nl
												 Y1107))))
											     (shen/do
											      (shen/shen.set-lambda-form-entry
											       (append
												(list
												 'not)
												(shen/lambda
												 Y1108
												 (shen/not
												  Y1108))))
											      (shen/do
											       (shen/shen.set-lambda-form-entry
												(append
												 (list
												  'nth)
												 (shen/lambda
												  Y1109
												  (shen/lambda
												   Y1110
												   (shen/nth
												    Y1109
												    Y1110)))))
											       (shen/do
												(shen/shen.set-lambda-form-entry
												 (append
												  (list
												   'n->string)
												  (shen/lambda
												   Y1111
												   (shen/n->string
												    Y1111))))
												(shen/do
												 (shen/shen.set-lambda-form-entry
												  (append
												   (list
												    'number?)
												   (shen/lambda
												    Y1112
												    (shen/number?
												    Y1112))))
												 (shen/do
												  (shen/shen.set-lambda-form-entry
												   (append
												    (list
												     'occurs-check)
												    (shen/lambda
												     Y1113
												     (shen/occurs-check
												     Y1113))))
												  (shen/do
												   (shen/shen.set-lambda-form-entry
												    (append
												     (list
												      'occurrences)
												     (shen/lambda
												      Y1114
												      (shen/lambda
												      Y1115
												      (shen/occurrences
												      Y1114
												      Y1115)))))
												   (shen/do
												    (shen/shen.set-lambda-form-entry
												     (append
												      (list
												       'occurs-check)
												      (shen/lambda
												       Y1116
												       (shen/occurs-check
													Y1116))))
												    (shen/do
												     (shen/shen.set-lambda-form-entry
												      (append
												       (list
													'open)
												       (shen/lambda
													Y1117
													(shen/lambda
													Y1118
													(shen/open
													Y1117
													Y1118)))))
												     (shen/do
												      (shen/shen.set-lambda-form-entry
												       (append
													(list
													 'optimise)
													(shen/lambda
													 Y1119
													 (shen/optimise
													  Y1119))))
												      (shen/do
												       (shen/shen.set-lambda-form-entry
													(append
													 (list
													  'or)
													 (shen/lambda
													  Y1120
													  (shen/lambda
													  Y1121
													  (shen/or
													  Y1120
													  Y1121)))))
												       (shen/do
													(shen/shen.set-lambda-form-entry
													 (append
													  (list
													   'package?)
													  (shen/lambda
													   Y1122
													   (shen/package?
													    Y1122))))
													(shen/do
													 (shen/shen.set-lambda-form-entry
													  (append
													   (list
													    'pos)
													   (shen/lambda
													    Y1123
													    (shen/lambda
													    Y1124
													    (shen/pos
													    Y1123
													    Y1124)))))
													 (shen/do
													  (shen/shen.set-lambda-form-entry
													   (append
													    (list
													     'preclude-all-but)
													    (shen/lambda
													     Y1125
													     (shen/preclude-all-but
													      Y1125))))
													  (shen/do
													   (shen/shen.set-lambda-form-entry
													    (append
													     (list
													      'print)
													     (shen/lambda
													      Y1126
													      (shen/print
													      Y1126))))
													   (shen/do
													    (shen/shen.set-lambda-form-entry
													     (append
													      (list
													       'profile)
													      (shen/lambda
													       Y1127
													       (shen/profile
													       Y1127))))
													    (shen/do
													     (shen/shen.set-lambda-form-entry
													      (append
													       (list
														'shen.print-prolog-vector)
													       (shen/lambda
														Y1128
														(shen/shen.print-prolog-vector
														Y1128))))
													     (shen/do
													      (shen/shen.set-lambda-form-entry
													       (append
														(list
														 'shen.print-freshterm)
														(shen/lambda
														 Y1129
														 (shen/shen.print-freshterm
														 Y1129))))
													      (shen/do
													       (shen/shen.set-lambda-form-entry
														(append
														 (list
														  'shen.printF)
														 (shen/lambda
														  Y1130
														  (shen/shen.printF
														  Y1130))))
													       (shen/do
														(shen/shen.set-lambda-form-entry
														 (append
														  (list
														   'prolog-memory)
														  (shen/lambda
														   Y1131
														   (shen/prolog-memory
														   Y1131))))
														(shen/do
														 (shen/shen.set-lambda-form-entry
														  (append
														   (list
														    'profile-results)
														   (shen/lambda
														    Y1132
														    (shen/profile-results
														    Y1132))))
														 (shen/do
														  (shen/shen.set-lambda-form-entry
														   (append
														    (list
														     'pr)
														    (shen/lambda
														     Y1133
														     (shen/lambda
														     Y1134
														     (shen/pr
														     Y1133
														     Y1134)))))
														  (shen/do
														   (shen/shen.set-lambda-form-entry
														    (append
														     (list
														      'ps)
														     (shen/lambda
														      Y1135
														      (shen/ps
														       Y1135))))
														   (shen/do
														    (shen/shen.set-lambda-form-entry
														     (append
														      (list
														       'preclude)
														      (shen/lambda
														       Y1136
														       (shen/preclude
														       Y1136))))
														    (shen/do
														     (shen/shen.set-lambda-form-entry
														      (append
														       (list
															'preclude-all-but)
														       (shen/lambda
															Y1137
															(shen/preclude-all-but
															Y1137))))
														     (shen/do
														      (shen/shen.set-lambda-form-entry
														       (append
															(list
															 'protect)
															(shen/lambda
															 Y1138
															 (shen/protect
															 Y1138))))
														      (shen/do
														       (shen/shen.set-lambda-form-entry
															(append
															 (list
															  'put)
															 (shen/lambda
															  Y1139
															  (shen/lambda
															  Y1140
															  (shen/lambda
															  Y1141
															  (shen/lambda
															  Y1142
															  (shen/put
															  Y1139
															  Y1140
															  Y1141
															  Y1142)))))))
														       (shen/do
															(shen/shen.set-lambda-form-entry
															 (append
															  (list
															   'read-file-as-string)
															  (shen/lambda
															   Y1143
															   (shen/read-file-as-string
															    Y1143))))
															(shen/do
															 (shen/shen.set-lambda-form-entry
															  (append
															   (list
															    'read-file-as-bytelist)
															   (shen/lambda
															    Y1144
															    (shen/read-file-as-bytelist
															     Y1144))))
															 (shen/do
															  (shen/shen.set-lambda-form-entry
															   (append
															    (list
															     'read-file)
															    (shen/lambda
															     Y1145
															     (shen/read-file
															      Y1145))))
															  (shen/do
															   (shen/shen.set-lambda-form-entry
															    (append
															     (list
															      'read)
															     (shen/lambda
															      Y1146
															      (shen/read
															      Y1146))))
															   (shen/do
															    (shen/shen.set-lambda-form-entry
															     (append
															      (list
															       'read-byte)
															      (shen/lambda
															       Y1147
															       (shen/read-byte
															       Y1147))))
															    (shen/do
															     (shen/shen.set-lambda-form-entry
															      (append
															       (list
																'read-from-string)
															       (shen/lambda
																Y1148
																(shen/read-from-string
																Y1148))))
															     (shen/do
															      (shen/shen.set-lambda-form-entry
															       (append
																(list
																 'read-from-string-unprocessed)
																(shen/lambda
																 Y1149
																 (shen/read-from-string-unprocessed
																 Y1149))))
															      (shen/do
															       (shen/shen.set-lambda-form-entry
																(append
																 (list
																  'read-unit-string)
																 (shen/lambda
																  Y1150
																  (shen/read-unit-string
																  Y1150))))
															       (shen/do
																(shen/shen.set-lambda-form-entry
																 (append
																  (list
																   'shen.register-source-form)
																  (shen/lambda
																   Y1151
																   (shen/lambda
																   Y1152
																   (shen/shen.register-source-form
																   Y1151
																   Y1152)))))
																(shen/do
																 (shen/shen.set-lambda-form-entry
																  (append
																   (list
																    'shen.unregister-source-form)
																   (shen/lambda
																    Y1153
																    (shen/shen.unregister-source-form
																     Y1153))))
																 (shen/do
																  (shen/shen.set-lambda-form-entry
																   (append
																    (list
																     'remove)
																    (shen/lambda
																     Y1154
																     (shen/lambda
																     Y1155
																     (shen/remove
																     Y1154
																     Y1155)))))
																  (shen/do
																   (shen/shen.set-lambda-form-entry
																    (append
																     (list
																      'reverse)
																     (shen/lambda
																      Y1156
																      (shen/reverse
																       Y1156))))
																   (shen/do
																    (shen/shen.set-lambda-form-entry
																     (append
																      (list
																       'set)
																      (shen/lambda
																       Y1157
																       (shen/lambda
																       Y1158
																       (shen/set
																       Y1157
																       Y1158)))))
																    (shen/do
																     (shen/shen.set-lambda-form-entry
																      (append
																       (list
																	'simple-error)
																       (shen/lambda
																	Y1159
																	(shen/simple-error
																	 Y1159))))
																     (shen/do
																      (shen/shen.set-lambda-form-entry
																       (append
																	(list
																	 'snd)
																	(shen/lambda
																	 Y1160
																	 (shen/snd
																	 Y1160))))
																      (shen/do
																       (shen/shen.set-lambda-form-entry
																	(append
																	 (list
																	  'specialise)
																	 (shen/lambda
																	  Y1161
																	  (shen/lambda
																	  Y1162
																	  (shen/specialise
																	  Y1161
																	  Y1162)))))
																       (shen/do
																	(shen/shen.set-lambda-form-entry
																	 (append
																	  (list
																	   'spy)
																	  (shen/lambda
																	   Y1163
																	   (shen/spy
																	    Y1163))))
																	(shen/do
																	 (shen/shen.set-lambda-form-entry
																	  (append
																	   (list
																	    'step)
																	   (shen/lambda
																	    Y1164
																	    (shen/step
																	    Y1164))))
																	 (shen/do
																	  (shen/shen.set-lambda-form-entry
																	   (append
																	    (list
																	     'str)
																	    (shen/lambda
																	     Y1165
																	     (shen/str
																	     Y1165))))
																	  (shen/do
																	   (shen/shen.set-lambda-form-entry
																	    (append
																	     (list
																	      'string->n)
																	     (shen/lambda
																	      Y1166
																	      (shen/string->n
																	      Y1166))))
																	   (shen/do
																	    (shen/shen.set-lambda-form-entry
																	     (append
																	      (list
																	       'string->symbol)
																	      (shen/lambda
																	       Y1167
																	       (shen/string->symbol
																	       Y1167))))
																	    (shen/do
																	     (shen/shen.set-lambda-form-entry
																	      (append
																	       (list
																		'string?)
																	       (shen/lambda
																		Y1168
																		(shen/string?
																		Y1168))))
																	     (shen/do
																	      (shen/shen.set-lambda-form-entry
																	       (append
																		(list
																		 'subst)
																		(shen/lambda
																		 Y1169
																		 (shen/lambda
																		 Y1170
																		 (shen/lambda
																		 Y1171
																		 (shen/subst
																		 Y1169
																		 Y1170
																		 Y1171))))))
																	      (shen/do
																	       (shen/shen.set-lambda-form-entry
																		(append
																		 (list
																		  'sum)
																		 (shen/lambda
																		  Y1172
																		  (shen/sum
																		   Y1172))))
																	       (shen/do
																		(shen/shen.set-lambda-form-entry
																		 (append
																		  (list
																		   'symbol?)
																		  (shen/lambda
																		   Y1173
																		   (shen/symbol?
																		    Y1173))))
																		(shen/do
																		 (shen/shen.set-lambda-form-entry
																		  (append
																		   (list
																		    'systemf)
																		   (shen/lambda
																		    Y1174
																		    (shen/systemf
																		    Y1174))))
																		 (shen/do
																		  (shen/shen.set-lambda-form-entry
																		   (append
																		    (list
																		     'tail)
																		    (shen/lambda
																		     Y1175
																		     (shen/tail
																		     Y1175))))
																		  (shen/do
																		   (shen/shen.set-lambda-form-entry
																		    (append
																		     (list
																		      'tl)
																		     (shen/lambda
																		      Y1176
																		      (nthcdr
																		      1
																		      Y1176))))
																		   (shen/do
																		    (shen/shen.set-lambda-form-entry
																		     (append
																		      (list
																		       'tc)
																		      (shen/lambda
																		       Y1177
																		       (shen/tc
																		       Y1177))))
																		    (shen/do
																		     (shen/shen.set-lambda-form-entry
																		      (append
																		       (list
																			'thaw)
																		       (shen/lambda
																			Y1178
																			(shen/thaw
																			Y1178))))
																		     (shen/do
																		      (shen/shen.set-lambda-form-entry
																		       (append
																			(list
																			 'tlstr)
																			(shen/lambda
																			 Y1179
																			 (shen/tlstr
																			 Y1179))))
																		      (shen/do
																		       (shen/shen.set-lambda-form-entry
																			(append
																			 (list
																			  'track)
																			 (shen/lambda
																			  Y1180
																			  (shen/track
																			  Y1180))))
																		       (shen/do
																			(shen/shen.set-lambda-form-entry
																			 (append
																			  (list
																			   'trap-error)
																			  (shen/lambda
																			   Y1181
																			   (shen/lambda
																			   Y1182
																			   (shen/trap-error
																			   Y1181
																			   Y1182)))))
																			(shen/do
																			 (shen/shen.set-lambda-form-entry
																			  (append
																			   (list
																			    'tuple?)
																			   (shen/lambda
																			    Y1183
																			    (shen/tuple?
																			     Y1183))))
																			 (shen/do
																			  (shen/shen.set-lambda-form-entry
																			   (append
																			    (list
																			     'type)
																			    (shen/lambda
																			     Y1184
																			     (shen/lambda
																			     Y1185
																			     (shen/type
																			     Y1184
																			     Y1185)))))
																			  (shen/do
																			   (shen/shen.set-lambda-form-entry
																			    (append
																			     (list
																			      'return)
																			     (shen/lambda
																			      Y1186
																			      (shen/lambda
																			       Y1187
																			       (shen/lambda
																			       Y1188
																			       (shen/lambda
																			       Y1189
																			       (shen/lambda
																			       Y1190
																			       (shen/return
																			       Y1186
																			       Y1187
																			       Y1188
																			       Y1189
																			       Y1190))))))))
																			   (shen/do
																			    (shen/shen.set-lambda-form-entry
																			     (append
																			      (list
																			       'unabsolute)
																			      (shen/lambda
																			       Y1191
																			       (shen/unabsolute
																				Y1191))))
																			    (shen/do
																			     (shen/shen.set-lambda-form-entry
																			      (append
																			       (list
																				'undefmacro)
																			       (shen/lambda
																				Y1192
																				(shen/undefmacro
																				 Y1192))))
																			     (shen/do
																			      (shen/shen.set-lambda-form-entry
																			       (append
																				(list
																				 'unput)
																				(shen/lambda
																				 Y1193
																				 (shen/lambda
																				  Y1194
																				  (shen/lambda
																				   Y1195
																				   (shen/unput
																				   Y1193
																				   Y1194
																				   Y1195))))))
																			      (shen/do
																			       (shen/shen.set-lambda-form-entry
																				(append
																				 (list
																				  'unprofile)
																				 (shen/lambda
																				  Y1196
																				  (shen/unprofile
																				   Y1196))))
																			       (shen/do
																				(shen/shen.set-lambda-form-entry
																				 (append
																				  (list
																				   'union)
																				  (shen/lambda
																				   Y1197
																				   (shen/lambda
																				    Y1198
																				    (shen/union
																				    Y1197
																				    Y1198)))))
																				(shen/do
																				 (shen/shen.set-lambda-form-entry
																				  (append
																				   (list
																				    'untrack)
																				   (shen/lambda
																				    Y1199
																				    (shen/untrack
																				     Y1199))))
																				 (shen/do
																				  (shen/shen.set-lambda-form-entry
																				   (append
																				    (list
																				     'undefmacro)
																				    (shen/lambda
																				     Y1200
																				     (shen/undefmacro
																				     Y1200))))
																				  (shen/do
																				   (shen/shen.set-lambda-form-entry
																				    (append
																				     (list
																				      'update-lambda-table)
																				     (shen/lambda
																				      Y1201
																				      (shen/lambda
																				      Y1202
																				      (shen/update-lambda-table
																				      Y1201
																				      Y1202)))))
																				   (shen/do
																				    (shen/shen.set-lambda-form-entry
																				     (append
																				      (list
																				       'vector)
																				      (shen/lambda
																				       Y1203
																				       (shen/vector
																					Y1203))))
																				    (shen/do
																				     (shen/shen.set-lambda-form-entry
																				      (append
																				       (list
																					'vector?)
																				       (shen/lambda
																					Y1204
																					(shen/vector?
																					Y1204))))
																				     (shen/do
																				      (shen/shen.set-lambda-form-entry
																				       (append
																					(list
																					 'vector->)
																					(shen/lambda
																					 Y1205
																					 (shen/lambda
																					 Y1206
																					 (shen/lambda
																					 Y1207
																					 (shen/vector->
																					 Y1205
																					 Y1206
																					 Y1207))))))
																				      (shen/do
																				       (shen/shen.set-lambda-form-entry
																					(append
																					 (list
																					  'value)
																					 (shen/lambda
																					  Y1208
																					  (shen/value
																					   Y1208))))
																				       (shen/do
																					(shen/shen.set-lambda-form-entry
																					 (append
																					  (list
																					   'variable?)
																					  (shen/lambda
																					   Y1209
																					   (shen/variable?
																					    Y1209))))
																					(shen/do
																					 (shen/shen.set-lambda-form-entry
																					  (append
																					   (list
																					    'var?)
																					   (shen/lambda
																					    Y1210
																					    (shen/lambda
																					    Y1211
																					    (shen/lambda
																					    Y1212
																					    (shen/lambda
																					    Y1213
																					    (shen/lambda
																					    Y1214
																					    (shen/var?
																					    Y1210
																					    Y1211
																					    Y1212
																					    Y1213
																					    Y1214))))))))
																					 (shen/do
																					  (shen/shen.set-lambda-form-entry
																					   (append
																					    (list
																					     'when)
																					    (shen/lambda
																					     Y1215
																					     (shen/lambda
																					      Y1216
																					      (shen/lambda
																					       Y1217
																					       (shen/lambda
																						Y1218
																						(shen/lambda
																						 Y1219
																						 (shen/when
																						 Y1215
																						 Y1216
																						 Y1217
																						 Y1218
																						 Y1219))))))))
																					  (shen/do
																					   (shen/shen.set-lambda-form-entry
																					    (append
																					     (list
																					      'write-byte)
																					     (shen/lambda
																					      Y1220
																					      (shen/lambda
																					       Y1221
																					       (shen/write-byte
																						Y1220
																						Y1221)))))
																					   (shen/do
																					    (shen/shen.set-lambda-form-entry
																					     (append
																					      (list
																					       'write-string)
																					      (shen/lambda
																					       Y1222
																					       (shen/lambda
																						Y1223
																						(shen/write-string
																						 Y1222
																						 Y1223)))))
																					    (shen/do
																					     (shen/shen.set-lambda-form-entry
																					      (append
																					       (list
																						'write-to-file)
																					       (shen/lambda
																						Y1224
																						(shen/lambda
																						 Y1225
																						 (shen/write-to-file
																						  Y1224
																						  Y1225)))))
																					     (shen/do
																					      (shen/shen.set-lambda-form-entry
																					       (append
																						(list
																						 'y-or-n?)
																						(shen/lambda
																						 Y1226
																						 (shen/y-or-n?
																						  Y1226))))
																					      (shen/do
																					       (shen/shen.set-lambda-form-entry
																						(append
																						 (list
																						  '+)
																						 (shen/lambda
																						  Y1227
																						  (shen/lambda
																						  Y1228
																						  (shen/+
																						  Y1227
																						  Y1228)))))
																					       (shen/do
																						(shen/shen.set-lambda-form-entry
																						 (append
																						  (list
																						   '*)
																						  (shen/lambda
																						   Y1229
																						   (shen/lambda
																						    Y1230
																						    (shen/*
																						    Y1229
																						    Y1230)))))
																						(shen/do
																						 (shen/shen.set-lambda-form-entry
																						  (append
																						   (list
																						    '/)
																						   (shen/lambda
																						    Y1231
																						    (shen/lambda
																						     Y1232
																						     (shen//
																						     Y1231
																						     Y1232)))))
																						 (shen/do
																						  (shen/shen.set-lambda-form-entry
																						   (append
																						    (list
																						     '-)
																						    (shen/lambda
																						     Y1233
																						     (shen/lambda
																						      Y1234
																						      (shen/-
																						      Y1233
																						      Y1234)))))
																						  (shen/do
																						   (shen/shen.set-lambda-form-entry
																						    (append
																						     (list
																						      '==)
																						     (shen/lambda
																						      Y1235
																						      (shen/lambda
																						       Y1236
																						       (shen/==
																						       Y1235
																						       Y1236)))))
																						   (shen/do
																						    (shen/shen.set-lambda-form-entry
																						     (append
																						      (list
																						       '<e>)
																						      (shen/lambda
																						       Y1237
																						       (shen/<e>
																							Y1237))))
																						    (shen/do
																						     (shen/shen.set-lambda-form-entry
																						      (append
																						       (list
																							'<end>)
																						       (shen/lambda
																							Y1238
																							(shen/<end>
																							Y1238))))
																						     (shen/do
																						      (shen/shen.set-lambda-form-entry
																						       (append
																							(list
																							 '<!>)
																							(shen/lambda
																							 Y1239
																							 (shen/<!>
																							 Y1239))))
																						      (shen/do
																						       (shen/shen.set-lambda-form-entry
																							(append
																							 (list
																							  '@p)
																							 (shen/lambda
																							  Y1240
																							  (shen/lambda
																							  Y1241
																							  (shen/@p
																							  Y1240
																							  Y1241)))))
																						       (shen/do
																							(shen/shen.set-lambda-form-entry
																							 (append
																							  (list
																							   '@v)
																							  (shen/lambda
																							   Y1242
																							   (shen/lambda
																							    Y1243
																							    (shen/@v
																							    Y1242
																							    Y1243)))))
																							(shen/shen.set-lambda-form-entry
																							 (append
																							  (list
																							   '@s)
																							  (shen/lambda
																							   Y1244
																							   (shen/lambda
																							    Y1245
																							    (concat
																							     (concat
																							     Y1244)
																							     Y1245))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(defun shen/shen.initialise nil
  (shen/do (shen/shen.initialise-environment)
	   (shen/do (shen/shen.initialise-lambda-forms)
		    (shen/shen.initialise-signedfuncs))))

(provide 'shen-elisp)
(shen/shen.initialise)

