;;; font-lock+.el --- Enhancements to standard library `font-lock.el'.  -*- lexical-binding:t -*-
;;
;; Filename: font-lock+.el
;; Description: Enhancements to standard library `font-lock.el'.
;; Author: Drew Adams
;; Maintainer: Drew Adams (concat "drew.adams" "@" "oracle" ".com")
;; Copyright (C) 2007-2026, Drew Adams, all rights reserved.
;; Created: Sun Mar 25 15:21:07 2007
;; Version: 0
;; Package-Requires: ()
;; Last-Updated: Sat Dec  5 15:35:42 2026 (-0800)
;;           By: drew0
;;     Update #: 396
;; URL: https://www.emacswiki.org/emacs/download/font-lock%2b.el
;; Doc URL: https://www.emacswiki.org/emacs/HighlightLibrary
;; Keywords: languages, faces, highlighting
;; Compatibility: GNU Emacs: 22.x, 23.x, 24.x, 25.x, 26.x, 27.x, 28.x, 29.x, 30.x, 31.x
;;
;; Features that might be required by this library:
;;
;;   `cl-lib', `font-lock', `macroexp', `syntax'.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;;    Enhancements to standard library `font-lock.el'.
;;
;;  This library tells font lock to ignore any text that has the text
;;  property `font-lock+-ignore'.  This means, in particular, that font
;;  lock will not erase or otherwise interfere with highlighting that
;;  you apply using library `highlight.el'.
;;
;;  Note: If you customize option `yank-excluded-properties' to `t'
;;        (or add `font-lock+-ignore' to it), then standard `yank'
;;        commands will exclude `font-lock+-ignore' from yanked text.
;;
;;  Load this library after standard library `font-lock.el' (which
;;  should be preloaded).  Put this in your Emacs init file (~/.emacs):
;;
;;    (require 'font-lock+)
;;
;;
;;  Commands defined here:
;;
;;    `fl+-selection-off', `fl+-selection-on', `fl+-selection-toggle'.
;;
;;  Non-interactive functions defined here:
;;
;;    `fl+--ignored-p', `fl+--next-ignore-change',
;;    `fl+-put-text-property-unless-ignore', `fl+--selection-off/on'.
;;
;;
;;  ***** NOTE: For Emacs releases 29+, the following functions
;;              defined in `font-lock.el' (and `treesit.el', if
;;              built with tree-sitter) have been advised:
;;
;;    `font-lock-append-text-property',
;;    `font-lock-default-fontify-syntactically',
;;    `font-lock-default-unfontify-region',
;;    `font-lock-fillin-text-property',
;;    `font-lock-fontify-anchored-keywords',
;;    `font-lock-fontify-keywords-region',
;;    `font-lock-fontify-syntactic-keywords-region',
;;    `font-lock-prepend-text-property',
;;    `treesit-font-lock-fontify-region'.
;;
;;
;;  ***** NOTE: For Emacs releases < 29, the following functions
;;              defined in `font-lock.el' have been REDEFINED HERE:
;;
;;    `font-lock-append-text-property', `font-lock-apply-highlight',
;;    `font-lock-apply-syntactic-highlight',
;;    `font-lock-default-unfontify-region',
;;    `font-lock-fillin-text-property',
;;    `font-lock-fontify-anchored-keywords',
;;    `font-lock-fontify-keywords-region',
;;    `font-lock-fontify-syntactically-region',
;;    `font-lock-prepend-text-property'.
;;
;;  Suggested binding:
;;
;;    (define-key ctl-x-map [(down-mouse-1)] 'font-lock-selection-toggle)
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Change Log:
;;
;; 2026/12/05 drew0
;;     Typos.
;;     fl+--selection-off/on, font-lock-default-unfontify-region:
;;       Handle both properties: font-lock+-ignore and font-lock-ignore.
;;     fl+--selection-off/on: Remove legacy property font-lock-ignore, if present.
;; 2026/12/02 drew0
;;     Added lexical-binding:t.
;;     Added: fl+--ignored-p,  fl+--make-obsolete, fl+--next-ignore-change,
;;            fl+-put-text-property-unless-ignore.
;;     Renamed font-lock--selection-off/on to fl+--selection-off/on.
;;     Handle Emacs 29+ with advice, not redefinition.
;;     Use prefix fl+- for names here.
;;     Use cl-incf, not incf, aliasing it to incf for old Emacs.
;;     Load font-lock.el when compile only in Emacs < 22.
;; 2022/04/02 dadams
;;     Added: font-lock-selection-off, font-lock-selection-on, font-lock-selection-toggle,
;;            font-lock-selection--off/on.
;; 2014/08/30 dadams
;;     Require cl.el when compile, for incf.
;;     Load font-lock.el[c] when compile, for macro save-buffer-state.
;;     font-lock-(prepend|append)-text-property:
;;       Update for Emacs 24: Canonicalize old forms.
;;     font-lock-fontify-syntactically-region: Updated for Emacs 24.
;; 2014/08/28 dadams
;;     put-text-property-unless-ignore: Use next-single-property-change.
;; 2007/03/25 dadams
;;     Created.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 2, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; see the file COPYING.  If not, write to
;; the Free Software Foundation, Inc., 51 Franklin Street, Fifth
;; Floor, Boston, MA 02110-1301, USA.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

(require 'font-lock)

(eval-when-compile
  (unless (require 'cl-lib nil t)
    (require 'cl) ;; incf
    (defalias 'cl-incf 'incf)))

(eval-when-compile
  (when (< emacs-major-version 22)
    (load-library "font-lock"))) ;; Macro save-buffer-state

;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Vanilla Emacs 29 added a user option named `font-lock-ignore'.
;; `font-lock+.el' had long used a text property with that same name -
;; no relation to that option.  To avoid any confusion I've renamed
;; the text property previously used by `font-lock+.el' to
;; `font-lock+-ignore'.
;;
;; This predicate checks both properties, `font-lock+-ignore' (new)
;; and `font-lock-ignore' (legacy).
(defun fl+--ignored-p (position &optional object)
  "Return non-nil if `font-lock+' is to ignore POSITION in OBJECT."
  (or (get-text-property position 'font-lock+-ignore object)
      (get-text-property position 'font-lock-ignore  object)))

(defun fl+--next-ignore-change (beg limit &optional object)
  "First position in OBJECT between BEG and LIMIT where ignore status changes.
That is, return the first position where the status changes for
property `font-lock+-ignore' or (for legacy support) property
`font-lock-ignore'."
  (let ((p1  (next-single-property-change beg 'font-lock+-ignore object limit))
        (p2  (next-single-property-change beg 'font-lock-ignore  object limit)))
    (min p1 p2)))

(defun fl+-put-text-property-unless-ignore (start end property value &optional object)
  "`put-text-property', but ignore text with property `font-lock+-ignore'.
Put text PROPERTY with VALUE on [START, END) in OBJECT, unless
ignored.

Ignored stretches of text have property `font-lock+-ignore' (or legacy
property `font-lock-ignore')."
  (let ((pos    (min start end))
        (limit  (max start end)))
    (while (< pos limit)
      (let ((next  (fl+--next-ignore-change pos limit object)))
        (unless (fl+--ignored-p pos object)
          (put-text-property pos next property value object))
        (setq pos  next)))))

(defun fl+--make-obsolete (obsolete-name current-name &optional when)
  "Same as `make-obsolete', but usable also for Emacs prior to Emacs 23."
  (if (< emacs-major-version 23)
      (with-no-warnings (make-obsolete obsolete-name current-name))
    (make-obsolete obsolete-name current-name when)))

(defalias 'font-lock-selection-toggle 'fl+-selection-toggle) ; Keep alias for a while.
(fl+--make-obsolete 'font-lock-selection-toggle 'fl+-selection-toggle "2026")
(defun fl+-selection-toggle (start-event &optional msgp)
  "Toggle font-locking for the text you select with the mouse."
  (interactive "e\np")
  (font-lock-selection--off/on start-event 'toggle msgp))

(defalias 'font-lock-selection-off 'fl+-selection-off) ; Keep alias for a while.
(fl+--make-obsolete 'font-lock-selection-off 'fl+-selection-off "2026")
(defun fl+-selection-off (start-event &optional msgp)
  "Turn font-lock off for the text you select with the mouse."
  (interactive "e\np")
  (font-lock-selection--off/on start-event t msgp))

(defalias 'font-lock-selection-on 'fl+-selection-on) ; Keep alias for a while.
(fl+--make-obsolete 'font-lock-selection-on 'fl+-selection-on "2026")
(defun fl+-selection-on (start-event &optional msgp)
  "Turn font-lock on for the text you select with the mouse."
  (interactive "e\np")
  (font-lock-selection--off/on start-event nil msgp))

(defalias 'font-lock-selection--off/on 'fl+--selection-off/on) ; Keep alias for a while.
(fl+--make-obsolete 'font-lock-selection--off/on 'fl+--selection-off/on "2026")
(defun fl+--selection-off/on (start-event &optional new-state msgp)
  "Helper for commands that turn font-lock on/off for mouse selection."
    (save-excursion
    (run-hooks 'mouse-leave-buffer-hook) ; Let temporary modes like Isearch turn off.
    (let* ((echo-keystrokes  0)
           (start-posn       (event-start start-event))
           (start-point      (posn-point start-posn))
           (end-point        start-point)
           (start-window     (posn-window start-posn))
           (new-state        (if (eq 'toggle new-state)
                                 (and (not (get-text-property start-point 'font-lock+-ignore))
                                      (not (get-text-property start-point 'font-lock-ignore)))
                               new-state)))
      (with-current-buffer (window-buffer start-window)
        (let ((read-only                          buffer-read-only)
              (modified-p                         (buffer-modified-p))
              (inhibit-modification-hooks         t)
              (font-lock-fontify-region-function  'ignore) ; Else `put-text-property' calls it.
              event)
          (setq buffer-read-only  nil)
          (track-mouse
            (while (progn (setq event  (read-event))
                          (or (mouse-movement-p event)
                              (memq (car-safe event) '(switch-frame select-window))))
              (unless (memq (car-safe event) '(switch-frame select-window))
                (setq end-point  (posn-point (event-end event))))
              (unless (integer-or-marker-p end-point)
                (funcall (if (fboundp 'user-error) #'user-error #'error)
                         "Mouse dragged out of window"))
              (font-lock-default-unfontify-region start-point end-point)
              (put-text-property start-point end-point 'font-lock+-ignore new-state)
              ;; Get rid of legacy property `font-lock-ignore', if present.
              (remove-list-of-text-properties start-point end-point '(font-lock-ignore))))
          (setq buffer-read-only  read-only)
          (set-buffer-modified-p modified-p)))
      (font-lock-mode) (font-lock-mode)
      (when msgp (message "Font-lock now %s the text you selected"
                          (if new-state 'IGNORES 'HANDLES))))))


(eval-when-compile
  (unless (fboundp 'declare-function) (defmacro declare-function (&rest _args) nil)))


(declare-function fl+--split-range     "font-lock+" (fun start end &rest args))
(declare-function fl+--split-text-prop "font-lock+" (fun start end prop value &optional object))
(declare-function fl+--wrap-fontify    "font-lock+" (fun &rest args))

;; We don't need to advise functions `font-lock-apply-highlight' and
;; `font-lock-apply-syntactic-highlight', because they're `defsubst's, and are used only inside
;; `font-lock-fontify-keywords-region', `font-lock-fontify-anchored-keywords', and
;; `font-lock-fontify-syntactically-region', which are taken care of.
;;
(when (>= emacs-major-version 29)       ; Use advice for Emacs 29+.

  (require 'cl-lib)                     ; cl-letf

  (defun fl+--split-range (fun start end &rest args)
    "Call FUN on sub-stretches of [START, END) not marked ignored."
    (let ((pos  start)
          res)
      (while (< pos end)
        (let ((next  (fl+--next-ignore-change pos end)))
          (unless (fl+--ignored-p pos) (setq res  (apply fun pos next args)))
          (setq pos  next)))
      res))

  (defun fl+--split-text-prop (fun start end prop value &optional object)
    "Call FUN on stretches of [START, END) in OBJECT not marked ignored."
    (let ((pos  start))
      (while (< pos end)
        (let ((next  (fl+--next-ignore-change pos end object)))
          (unless (fl+--ignored-p pos object)
            (funcall fun pos next prop value object))
          (setq pos  next)))))

  (defun fl+--wrap-fontify (fun &rest args)
    "Run FUN, guarding property writers against `font-lock+-ignore'."
    (let ((put-fn      (symbol-function 'put-text-property))
          (add-fn      (symbol-function 'add-text-properties))
          (prepend-fn  (symbol-function 'font-lock-prepend-text-property))
          (append-fn   (symbol-function 'font-lock-append-text-property))
          (fill-fn     (symbol-function 'font-lock-fillin-text-property)))
      (cl-letf (((symbol-function 'put-text-property)
                 (lambda (start end prop value &optional object)
                   (fl+--split-text-prop put-fn start end prop value object)))
                ((symbol-function 'add-text-properties)
                 (lambda (start end props &optional object)
                   (fl+--split-text-prop add-fn start end props nil object)))
                ((symbol-function 'font-lock-prepend-text-property)
                 (lambda (start end prop value &optional object)
                   (fl+--split-text-prop prepend-fn start end prop value object)))
                ((symbol-function 'font-lock-append-text-property)
                 (lambda (start end prop value &optional object)
                   (fl+--split-text-prop append-fn start end prop value object)))
                ((symbol-function 'font-lock-fillin-text-property)
                 (lambda (start end prop value &optional object)
                   (fl+--split-text-prop fill-fn start end prop value object))))
        (apply fun args))))

  (advice-add 'font-lock-default-unfontify-region :around #'fl+--split-range)

  ;; Wrap property writers for (anchored-)keyword and syntactic fontifying.
  ;;
  ;; (Don't wrap `syntax-propertize'.  `syntax-propertize-function' is used for highlighting
  ;; syntax things such as string/comment boundaries.  Ignoring any text for that would mess up
  ;; syntax parsing.)
  ;;
  (dolist (fn  '(font-lock-fontify-keywords-region
                 font-lock-fontify-anchored-keywords
                 font-lock-fontify-syntactically-region
                 font-lock-default-fontify-syntactically
                 treesit-font-lock-fontify-region))
    (when (fboundp fn)
      (advice-add fn :around #'fl+--wrap-fontify)))

  ;; Wrap helpers, in case they're called outside `fontify-*'.
  (dolist (fn  '(font-lock-prepend-text-property
                 font-lock-append-text-property
                 font-lock-fillin-text-property))
    (advice-add fn :around #'fl+--split-text-prop))

  )

(when (< emacs-major-version 29)
  (with-no-warnings


    ;; REPLACES ORIGINAL in `font-lock.el'.
    ;;
    ;; Don't unfontify any text that has property `font-lock+-ignore' or `font-lock-ignore'.
    ;;
    (defun font-lock-default-unfontify-region (beg end)
      "Unfontify from BEG to END, except text with property `font-lock+-ignore'.
\(Same for legacy property `font-lock-ignore'.)"
      (let ((here  (min beg end))
            (end1  (max beg end))
            chg chg-legacy)
        (while (< here end1)
          (setq chg         (next-single-property-change here 'font-lock+-ignore nil end1)
                chg-legacy  (next-single-property-change here 'font-lock-ignore  nil end1))
          (unless (or (get-text-property here 'font-lock+-ignore)
                      (get-text-property here 'font-lock-ignore))
            (remove-list-of-text-properties here (min chg chg-legacy)
                                            (append font-lock-extra-managed-props
                                                    (if font-lock-syntactic-keywords
                                                        '(syntax-table face font-lock-multiline)
                                                      '(face font-lock-multiline)))))
          (setq here  (min chg chg-legacy)))))


    ;; REPLACES ORIGINAL in `font-lock.el'.
    ;;
    ;; Use `fl+-put-text-property-unless-ignore' instead of `put-text-property'.
    ;;
    (defun font-lock-prepend-text-property (start end prop value &optional object)
      "Prepend to one property of the text from START to END.
Arguments PROP and VALUE specify the property and value to prepend to the value
already in place.  The resulting property values are always lists.
Optional argument OBJECT is the string or buffer containing the text."
      (let ((val  (if (listp value) value (list value)))
            next prev)
        (while (/= start end)
          (setq next  (next-single-property-change start prop object end)
                prev  (get-text-property start prop object))
          ;; Canonicalize old forms of face property.
          (and (memq prop '(face font-lock-face))  (listp prev)
	       (or (keywordp (car prev))  (memq (car prev) '(foreground-color background-color)))
	       (setq prev  (list prev)))
          (fl+-put-text-property-unless-ignore start next prop
                                               (append val (if (listp prev) prev (list prev)))
                                               object)
          (setq start  next))))


    ;; REPLACES ORIGINAL in `font-lock.el'.
    ;;
    ;; Use `fl+-put-text-property-unless-ignore' instead of `put-text-property'.
    ;;
    (defun font-lock-append-text-property (start end prop value &optional object)
      "Append to one property of the text from START to END.
Arguments PROP and VALUE specify the property and value to append to the value
already in place.  The resulting property values are always lists.
Optional argument OBJECT is the string or buffer containing the text."
      (let ((val  (if (listp value) value (list value)))
            next prev)
        (while (/= start end)
          (setq next  (next-single-property-change start prop object end)
                prev  (get-text-property start prop object))
          ;; Canonicalize old forms of face property.
          (and (memq prop '(face font-lock-face))  (listp prev)
	       (or (keywordp (car prev))  (memq (car prev) '(foreground-color background-color)))
	       (setq prev (list prev)))
          (fl+-put-text-property-unless-ignore start next prop
                                               (append (if (listp prev) prev (list prev)) val)
                                               object)
          (setq start  next))))


    ;; REPLACES ORIGINAL in `font-lock.el'.
    ;;
    ;; Use `fl+-put-text-property-unless-ignore' instead of `put-text-property'.
    ;;
    (defun font-lock-fillin-text-property (start end prop value &optional object)
      "Fill in one property of the text from START to END.
Arguments PROP and VALUE specify the property and value to put where none are
already in place.  Therefore existing property values are not overwritten.
Optional argument OBJECT is the string or buffer containing the text."
      (let ((start  (text-property-any start end prop nil object))
            next)
        (while start
          (setq next  (next-single-property-change start prop object end))
          (fl+-put-text-property-unless-ignore start next prop value object)
          (setq start  (text-property-any next end prop nil object)))))


    ;; REPLACES ORIGINAL in `font-lock.el'.
    ;;
    ;; Use `fl+-put-text-property-unless-ignore' instead of `put-text-property'.
    ;;
    (defun font-lock-apply-syntactic-highlight (highlight)
      "Apply HIGHLIGHT following a match.
HIGHLIGHT should be of the form MATCH-HIGHLIGHT,
see `font-lock-syntactic-keywords'."
      (let* ((match     (nth 0 highlight))
             (start     (match-beginning match)) (end (match-end match))
             (value     (nth 1 highlight))
             (override  (nth 2 highlight)))
        (if (not start)
            ;; No match but we might not signal an error.
            (unless (nth 3 highlight) (error "No match %d in highlight %S" match highlight))
          (when (and (consp value)  (not (numberp (car value)))) (setq value  (eval value)))
          (when (stringp value) (setq value  (string-to-syntax value)))
          ;; Flush the syntax-cache.  I believe this is not necessary for
          ;; font-lock's use of syntax-ppss, but I'm not 100% sure and it can
          ;; still be necessary for other users of syntax-ppss anyway.
          (syntax-ppss-after-change-function start)
          (cond ((not override)
                 ;; Can't override existing fontification.
                 (or (text-property-not-all start end 'syntax-table nil)
                     (fl+-put-text-property-unless-ignore start end 'syntax-table value)))
                ((eq override t)
                 ;; Override existing fontification.
                 (fl+-put-text-property-unless-ignore start end 'syntax-table value))
                ((eq override 'keep)
                 ;; Keep existing fontification.
                 (font-lock-fillin-text-property start end 'syntax-table value))))))


    ;; REPLACES ORIGINAL in `font-lock.el'.
    ;;
    ;; Use `fl+-put-text-property-unless-ignore' instead of `put-text-property'.
    ;;
    ;; (Parameter PPSS is used by Emacs 22 and 23, but not by Emacs 24+.)
    ;;
    (defun font-lock-fontify-syntactically-region (start end &optional loudly ppss)
      "Put proper face on each string and comment between START and END.
START should be at the beginning of a line."
      (when (fboundp 'syntax-propertize) ; Emacs 24+.
        (syntax-propertize end)) ; Apply any needed syntax-table properties.
      (let ((comment-end-regexp  (or font-lock-comment-end-skip
                                     (regexp-quote (replace-regexp-in-string
                                                    "^ *" "" comment-end))))
            (state               (or ppss  (syntax-ppss start))) ; Find the `start' state.
            face beg)
        (when loudly (message "Fontifying %s... (syntactically...)" (buffer-name)))
        (while (progn ; Find each interesting place between here and `end'.
                 (when (or (nth 3 state)  (nth 4 state))
                   (setq face   (funcall font-lock-syntactic-face-function state)
                         beg    (max (nth 8 state) start)
                         state  (parse-partial-sexp (point) end nil nil state 'syntax-table))
                   (when face (fl+-put-text-property-unless-ignore beg (point) 'face face))
                   (when (and (eq face 'font-lock-comment-face)
                              (or font-lock-comment-start-skip  comment-start-skip))
                     ;; Find the comment delimiters
                     ;; and use font-lock-comment-delimiter-face for them.
                     (save-excursion
                       (goto-char beg)
                       (when (looking-at (or font-lock-comment-start-skip  comment-start-skip))
                         (fl+-put-text-property-unless-ignore
                          beg (match-end 0) 'face font-lock-comment-delimiter-face)))
                     (when (looking-back comment-end-regexp (point-at-bol) t)
                       (fl+-put-text-property-unless-ignore (match-beginning 0) (point) 'face
                                                            font-lock-comment-delimiter-face))))
                 (< (point) end))
          (setq state  (parse-partial-sexp (point) end nil nil state 'syntax-table)))))


    ;; REPLACES ORIGINAL in `font-lock.el'.
    ;;
    ;; 1. Use `fl+-put-text-property-unless-ignore' instead of `put-text-property'.
    ;; 2. Use `defun' instead of `defsubst', since we don't want to reproduce whole library.
    ;;
    (defun font-lock-apply-highlight (highlight)
      "Apply HIGHLIGHT following a match.
HIGHLIGHT should be of the form MATCH-HIGHLIGHT, see `font-lock-keywords'."
      (let* ((match     (nth 0 highlight))
             (start     (match-beginning match)) (end (match-end match))
             (override  (nth 2 highlight)))
        (if (not start)
            ;; No match but we might not signal an error.
            (or (nth 3 highlight)  (error "No match %d in highlight %S" match highlight))
          (let ((val  (eval (nth 1 highlight))))
            (when (eq (car-safe val) 'face)
              (add-text-properties start end (cddr val))
              (setq val  (cadr val)))
            (cond ((not (or val  (eq override t)))
                   ;; If `val' is nil, don't do anything.  It is important to do it
                   ;; explicitly, because when adding nil via things like
                   ;; `font-lock-append-text-property', the property is actually
                   ;; changed from <face> to (<face>) which is undesirable.  --Stef
                   nil)
                  ((not override)
                   ;; Can't override existing fontification.
                   (unless (text-property-not-all start end 'face nil)
                     (fl+-put-text-property-unless-ignore start end 'face val)))
                  ((eq override t)
                   ;; Override existing fontification.
                   (fl+-put-text-property-unless-ignore start end 'face val))
                  ((eq override 'prepend)
                   ;; Prepend to existing fontification.
                   (font-lock-prepend-text-property start end 'face val))
                  ((eq override 'append)
                   ;; Append to existing fontification.
                   (font-lock-append-text-property start end 'face val))
                  ((eq override 'keep)
                   ;; Keep existing fontification.
                   (font-lock-fillin-text-property start end 'face val)))))))


    ;; REPLACES ORIGINAL in `font-lock.el'.
    ;;
    ;; 1. Use `fl+-put-text-property-unless-ignore' instead of `put-text-property'.
    ;; 2. Use `defun' instead of `defsubst', since we don't want to reproduce whole library.
    ;;
    (defun font-lock-fontify-anchored-keywords (keywords limit)
      "Fontify according to KEYWORDS until LIMIT.
KEYWORDS should be of the form MATCH-ANCHORED, see `font-lock-keywords',
LIMIT can be modified by the value of its PRE-MATCH-FORM."
      (let ((matcher          (nth 0 keywords))
            (lowdarks         (nthcdr 3 keywords))
            (lead-start       (match-beginning 0))
            (pre-match-value  (eval (nth 1 keywords))) ; Evaluate PRE-MATCH-FORM.
            highlights)
        ;; Set LIMIT to value of PRE-MATCH-FORM or the end of line.
        (if (not (and (numberp pre-match-value)  (> pre-match-value (point))))
            (setq limit  (line-end-position))
          (setq limit  pre-match-value)
          (when (and font-lock-multiline  (>= limit (line-beginning-position 2)))
            ;; this is a multiline anchored match
            ;; (setq font-lock-multiline  t)
            (fl+-put-text-property-unless-ignore (if (= limit (line-beginning-position 2))
                                                     (1- limit)
                                                   (min lead-start (point)))
                                                 limit
                                                 'font-lock-multiline t)))
        (save-match-data
          ;; Find an occurrence of `matcher' before `limit'.
          (while (and (< (point) limit)  (if (stringp matcher)
                                             (re-search-forward matcher limit t)
                                           (funcall matcher limit)))
            ;; Apply each highlight to this instance of `matcher'.
            (setq highlights  lowdarks)
            (while highlights
              (font-lock-apply-highlight (car highlights))
              (setq highlights  (cdr highlights)))))
        ;; Evaluate POST-MATCH-FORM.
        (eval (nth 2 keywords))))


    ;; REPLACES ORIGINAL in `font-lock.el'.
    ;;
    ;; Use `fl+-put-text-property-unless-ignore' instead of `put-text-property'.
    ;;
    (defun font-lock-fontify-keywords-region (start end &optional loudly)
      "Fontify according to `font-lock-keywords' between START and END.
START should be at the beginning of a line.
LOUDLY, if non-nil, allows progress-meter bar."
      (unless (eq (car font-lock-keywords) t)
        (setq font-lock-keywords  (font-lock-compile-keywords font-lock-keywords)))
      (let ((case-fold-search  font-lock-keywords-case-fold-search)
            (keywords          (cddr font-lock-keywords))
            (bufname           (buffer-name))
            (count 0)
            (pos               (make-marker))
            keyword matcher highlights)
        ;;
        ;; Fontify each item in `font-lock-keywords' from `start' to `end'.
        (while keywords
          (when loudly
            (message "Fontifying %s... (regexps..%s)" bufname (make-string (cl-incf count) ?.)))
          ;;
          ;; Find an occurrence of `matcher' from `start' to `end'.
          (setq keyword  (car keywords) matcher (car keyword))
          (goto-char start)
          (while (and (< (point) end)
                      (if (stringp matcher)
                          (re-search-forward matcher end t)
                        (funcall matcher end))
                      ;; Beware empty string matches since they will
                      ;; loop indefinitely.
                      (or (> (point)  (match-beginning 0))  (progn (forward-char 1) t)))
            (when (and font-lock-multiline
                       (>= (point) (save-excursion (goto-char (match-beginning 0))
                                                   (forward-line 1) (point))))
              ;; this is a multiline regexp match
              ;; (setq font-lock-multiline  t)
              (fl+-put-text-property-unless-ignore (if (= (point)
                                                          (save-excursion
                                                            (goto-char (match-beginning 0))
                                                            (forward-line 1) (point)))
                                                       (1- (point))
                                                     (match-beginning 0))
                                                   (point)
                                                   'font-lock-multiline t))
            ;; Apply each highlight to this instance of `matcher', which may be
            ;; specific highlights or more keywords anchored to `matcher'.
            (setq highlights  (cdr keyword))
            (while highlights
              (if (numberp (car (car highlights)))
                  (font-lock-apply-highlight (car highlights))
                (set-marker pos (point))
                (font-lock-fontify-anchored-keywords (car highlights) end)
                ;; Ensure forward progress.  `pos' is a marker because anchored
                ;; keyword may add/delete text (this happens e.g. in grep.el).
                (when (< (point) pos) (goto-char pos)))
              (setq highlights  (cdr highlights))))
          (setq keywords  (cdr keywords)))
        (set-marker pos nil)))

    ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(provide 'font-lock+)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; font-lock+.el ends here
