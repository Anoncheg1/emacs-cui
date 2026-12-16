;;; cui-block.el --- ai special block related variables and code -*- lexical-binding: t; -*-

;; Copyright (C) 2026 github.com/Anoncheg1,codeberg.org/Anoncheg
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Author: <github.com/Anoncheg1,codeberg.org/Anoncheg>

;;; License

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Defines functions for dealing with cui block as Org special-block

;; None Org babel: We choose not to fake as babel source block and use
;; functionality because it require too much advices.

;; Note Org terms:
;; - element - "room" you are in (e.g., a paragraph) (TYPE PROPS) (org-element-at-point)

;; - context - "furniture" you are touching within that room (e.g., a
;;   bold word, a link). (TYPE PROPS) (org-element-context)
;; - org-dblock-start-re
;;
;;; TODO:
;; - replace all cl-lib with built-in Elisp code
;; - simplify some functions
;; - get rid of lambdas.

;;; Code:
;; -=-= includes
(require 'org)
(require 'org-element)
(require 'org-macs)
(require 'ob) ; for tangling
(require 'cl-lib) ; for `cl-letf', cl-defun, cl-loop, cl-case
(require 'cui-debug)

;; -=-= customizable variables
(defcustom cui-block-fontify-markdown-flag t
  "Non-nil means enable fontinfication for ```lang blocks."
  :type 'boolean
  :group 'cui)

(defcustom cui-block-fontify-org-tables-flag nil
  "Non-nil means enable fontinfication for Org tables."
  :type 'boolean
  :group 'cui)

(defcustom cui-block-fontify-markdown-headers-and-formatting-flag t
  "Non-nil means enable fontinfication for Org tables."
  :type 'boolean
  :group 'cui)

(defcustom cui-block-fontify-latex-flag t
  "Non-nil means enable fontinfication for not quoted LaTex."
  :type 'boolean
  :group 'cui)

(defcustom cui-block-fontify-pagesep-flag t
  "Non-nil means enable fontinfication for markdown \"---\" page separator."
  :type 'boolean
  :group 'cui)

(defcustom cui-block-roles-prefixes '(("SYS" . system)
                                      ("ME" . user)
                                      ("ai" . assistant) ; lowercase for style, but case is ignored
                                      ("AI_REASON" . assistant_reason)) ; "AI_REASON" used in `cui-block-msgs--parse-part'
  "Map cui roles to chat prefixes to output to user.
When restapi -> prefix, first matched is used.
Used in `cui-block-msgs--parse-part' with ignoring case..
Closely bound with `cui-block--chat-prefixes-re' variable."
  :type '(repeat (cons (string :tag "Role Name")
                       (symbol :tag "Role Symbol")))
  :group 'cui)

;; (let ((role "Me"))
;;   (cdr (assoc-string role cui-block-roles-prefixes t))) ;; => 'user

(defcustom cui-block-roles-restapi
  '(("system" . system)
    ("user" . user)
    ("assistant" . assistant)
    ("assistant_reason" . assistant_reason))
  "Map RestAPI JSON reply roles to cui roles.
Used by `cui-block--insert-stream-response' in sensitive to case way."
  :type '(repeat (cons (string :tag "Role Name")
                       (symbol :tag "Role Symbol")))
  :group 'cui)

;; (cdr (assoc-string "assistant" cui-block-roles-restapi)) ; => assistant
;; (car (rassoc ' cui-block-roles-restapi)) ; => "+me"

(defcustom cui-block-parse-part-hook nil
  "For changing last message right before sending after reading it.
Run before request preparation after splitting cui block to chat messages.
Accept two arguemnts, return modified first argument.
Hook should accept two parameters:
- message content - raw string of after role prefix.
- role prefix as a symbol from from `cui-block-roles-prefixes'.
Implemented as a list of functions that called with two arguments but resu
Executed from left to right and pass it result value as content
 arguments string to next."
  :type 'hook
  :group 'cui)

(defvar cui-block-after-chat-insertion-hook nil
  "Hook that is called after reseived chat response was inserted.
For stream response it is called after every fragments.
For STREAM executed for every word and one time with TYPE=\'end.
For non-STREAM executed one time with TYPE=\'end.
Arguments: type, role-text, pos, buffer
- TYPE - simbol
  - \='role - for streaming
  - \='text
  - \='end (for end of text for role),
  - \='start (with empty ROLE-TEXT),
- ROLE-TEXT - text,
- POS - position before text insertion
- STREAM - stream mode or a single insertion.")


(defcustom cui-block-jump-to-end-of-block t
  "If non-nil, jump to the end of the block after inserting response."
  :type 'boolean
  :group 'cui)

(defcustom cui-block-fill-function #'cui-block-fill-insert
  "If non-nil this function will be called after insertion of text.
Current buffer is buffer with cui block with position of pointer right
after insertion of text.
Accept parameters: POS before insertion and and STREAM boolean flag.
Should check that position is not inside markdown block
and string is not quoted with \"> \".  Should be executed in
save-excursion to preserve relative point position.
TODO: for streaming: save and pass begining of paragraph or line."
  :type '(choice (const :tag "None" nil)
                 (function :tag "Function"))
  :group 'cui)

(defcustom cui-block-mark-steps
  '(cui-block-mark-step-word
    cui-block-mark-step-word-with-separators
    cui-block-mark-step-org-element
    cui-block-mark-step-markdown-content
    cui-block-mark-step-markdown-with-header
    cui-block-mark-step-chat-message
    cui-block-mark-step-block-content
    cui-block-mark-step-whole-block)
  "Ordered list of step functions.
Used by `cui-block-mark-at-point-by-steps'.

Each step is called with one argument CTX, a plist containing
  :pos        original point position
  :block-beg  beginning of the cui block
  :block-end  end of the cui block
Point is moved to :pos before each step is called.

It must return either nil, or a list (BEG END) of the region it would
mark.  Steps that fail should return nil so the driver can skip them.
Reordering, removing, or appending symbols customizes the progression."
  :type '(repeat function)
  :group 'cui-block)

;; -=-= faces
(defface cui-block-quote
    '((((class color) (min-colors 88) (background dark))  :background "#282828" :foreground "shadow")
      (((class color) (min-colors 88) (background light)) :background "#eeeeee" :foreground "gray")

      (((class color) (min-colors 8) (background dark))  :foreground "cyan") ; :background "cyan" :foreground "black"
      (((class color) (min-colors 8) (background light)) :foreground "yellow")
      (t :background "gray" :extend t))
  "Face for single markdown quoted text."
  :group 'cui-faces)

(defface cui-block-m-header1
  '((((background dark)) :foreground "yellow" :weight light)
    (((background light)) :foreground "green" :weight bold))
  "Face for single markdown header single # character."
  :group 'cui-faces)

(defface cui-block-m-header2
  '((((background dark)) :foreground "gold2" :weight light)
    (((background light)) :foreground "gold3" :weight bold))
  "Face for single markdown header two # characters."
  :group 'cui-faces)

(defface cui-block-m-header3
  '((((background dark)) :foreground "orange" :weight light)
    (((background light)) :foreground "gold4" :weight light))
  "Face for single markdown header three and more # characters."
  :group 'cui-faces)

(defface cui-block-m-header4
  '((((background dark)) :foreground "orange3" :weight light)
    (((background light)) :foreground "orange4" :weight light))
  "Face for single markdown header three and more # characters."
  :group 'cui-faces)

(defcustom cui-block-m-header-colors '(cui-block-m-header1 cui-block-m-header2 cui-block-m-header3 cui-block-m-header4)
  "Colors that used to fontify markdown headers.
First is used for one # character 4 for ####, for 5 and more 4 is used."
  :type '(repeat face)
  :group 'cui-faces)

(defface cui-chat-role	   ;Copied from `font-lock-variable-name-face'
  '((((class color) (min-colors 16) (background light)) (:foreground "sienna" :slant italic))
    (((class color) (min-colors 16) (background dark)) (:foreground "DarkGoldenrod" :slant italic))
    (((class color) (min-colors 8)) (:foreground "yellow" :weight light))
    (t :inverse-video t))
  "Face used for [AI]: [ME]:."
  :group 'cui-faces)

(defface cui-bold '((t :inherit default))
  "Face used for *,** and *** Org and markdown text formatting."
  :group 'cui-faces)

;; -=-= variables
(defvar cui-block-roles-restapi-unknown 'assistant
  "Used for restapi reply if role in JSON was not found.
In `cui-block--insert-stream-response'.")

(defvar cui-block-roles-prefixes-unknown 'assistant
  "Used in `cui-block-msgs--parse-part' for prefix not found.
In `cui-block-roles-prefixes'.")

;; ;; RestAPI -> Prefix
;; (let ((role 'user1))
;;   (or (car (rassoc role cui-block-roles-prefixes))
;;       (car (rassoc cui-block-roles-restapi-unknown cui-block-roles-prefixes)))) ; => "ai+"

;; ;; Prefix -> system
;; (let ((role "+me1"))
;;   (or (cdr (assoc-string role cui-block-roles-prefixes)) ; Get value by key
;;       cui-block-roles-prefixes-unknown)) ; => assistant

(defconst cui-block--cui-block-begin-re "^[ \t]*#\\+begin_\\(ai\\|cui\\).*$")
(defconst cui-block--cui-block-end-re "^[ \t]*#\\+end_\\(ai\\|cui\\).*$")
(defconst cui-block--cui-block-begin-end-re "^[ \t]*#\\+\\(begin\\|end\\)_\\(ai\\|cui\\).*$")
;; org-babel-src-name-regexp)
(defvar cui-block--markdown-begin-re "^\\s-*```\\([^\s\t\n[{]+\\)[\s\t]*$")
(defvar cui-block--markdown-end-re "^[\s\t]**```[\s\t]*$")
;; (defvar cui-block--markdown-beg-end-re "^[\s\t]*```\\(.*\\)$")
(defvar cui-block--markdown-beg-end-re "^[\s\t]*```\\([^`\n]*\\)$")
(defvar cui-block--chat-prefixes-re "^[\s\t]*\\[\\([^\]]+\\)\\(:\\]\\|\\]:\\)\\s-*"
  "Prefix should be at the begining of the line with spaces or without.
Or roles regex.")
;; (defvar cui-block--markdown-header-re "^\\(#+\\)\\s-+\\([0-9a-zA-Z][).]\\)?\\s-*\\(.*\\)$"
(defvar cui-block--markdown-header-re "^\\(#+\\)[ \t]+\\([0-9a-zA-Z][).]\\)?[ \t]*\\(.*\\)$"
  "Match markdown headers starting with one or more # character.
`match-string':
1) # characters to calc length
2) if numerated header we get this part
3) text of header without # and numbers
Used for highlighting and for jumping.")


(defface cui-block--me-ai-chat-prefixes-font-face
  '((t :weight bold))
  "Face font for chat roles (default bold).
You can customize this font with `set-face-attribute'."
  :group 'cui)

;; -=-= fn: block-p, element-by-marker

(defun cui-block--type-p (node)
  "Return non-nil if NODE is a special block of type \"ai\" or \"cui\"."
  (and (consp node)                                             ; reject nil/string/t start
       (eq (org-element-type node) 'special-block)              ; only special blocks qualify
       (let ((type (org-element-property :type node)))          ; nil :type -> invalid block
         (and (stringp type)                                    ; :type could be nil/symbol
              (member (downcase type) '("ai" "cui"))))))        ; case-insensitive type match


(defun cui-block--at-point (&optional element)
  "Return nearest enclosing `ai' or `cui' special block, or nil.
A block is valid when its :type is \"ai\" or \"cui\" (case-insensitive).
If optional ELEMENT is provided, use it as the starting node for lineage
resolution; otherwise start from point.
Return the valid special-block element list, or nil otherwise.

This function may modify the match data."
  (catch 'cui-block                                             ; early exit on first match
    (org-element-with-disabled-cache
      (let ((node (let ((start (or element                            ; ELEMENT wins over point context
                                   (org-element-at-point))))           ; at-point may be nil (non-Org/bob)
                    (and (consp start) start))))                      ; reject nil/string/t start
        (while node                                                   ; manual parent walk: read :parent only
          (when (and (eq (org-element-type node) 'special-block)      ; nearest enclosing or self
                     (let ((type (org-element-property :type node)))  ; nil :type -> invalid block
                       (and (stringp type)                            ; :type could be nil/symbol
                            (member (downcase type) '("ai" "cui"))))) ; case-insensitive type match
            (throw 'cui-block node))                                  ; matched: bail out immediately
          (setq node (org-element-property :parent node)))            ; pure :parent lookup, cache-safe
        nil))))                                                        ; no match anywhere up the chain


(defun cui-block-p (&optional element find-parent)
  "Get at point or check ELEMENT if it is a cui block.
With FIND-PARENT non-nil and ELEMENT, return the nearest enclosing cui
 block for ELEMENT.
Without ELEMENT, resolve from point in current buffer.
Return a valid `ai'/`cui' `org-mode' special block.

This function may modify the match data."
  (if (and element (null find-parent))
      (when (cui-block--type-p element)   ; check element itself
        element)
    ;; else - element is nil or find-parent
    (cui-block--at-point element)))       ; walk up from element or point


;; -=-= info - get-info, get-request-type, get-sys
(defun cui-block-get-info (&optional element no-eval)
  "Parse the header of cui block.
ELEMENT is the element of the special block.
Like `org-babel-get-src-block-info' but instead of list return only
arguments.
To get value use: (alist-get :value (cui-block-get-info))
Use ELEMENT only in current moment.
When optional argument NO-EVAL is non-nil, do not evaluate Lisp
in parameters.
Return an alist of key-value pairs."
  (org-babel-parse-header-arguments
   (org-element-property
    :parameters
    (or element (cui-block-p))) no-eval))


(defun cui-block--get-request-type (info)
  "Look at the header of cui block.
returns the type of request.  INFO is the alist of key-value
  pairs from `cui-block-get-info'."
  ; (alist-get :chat info 'x) - return x if  there is no :chat, if present return string or number value or nil if no value
  (cond
   ((not (eql 'x (alist-get :chat info 'x))) 'chat)
   ((not (eql 'x (alist-get :completion info 'x))) 'completion)
   ((not (eql 'x (alist-get :complete info 'x))) 'completion)
   (t 'chat)))

;; old, not used
;; (cl-defun cui-block--get-sys (&key info default)
;;   "Check if :sys exist in #+begin_cui parameters.
;; If exist return nil or string, if not exist  return `default'.
;; Argument INFO is the alist of key-value pairs from `cui-block-get-info'.
;; DEFAULT is a string with default system prompt for LLM."
;;   (let ((sys-raw  (alist-get :sys info 'x)))
;;     ;; if 'x - not resent
;;     (if (eql 'x sys-raw)
;;         default
;;       ;; else - nil or string
;;       sys-raw)))

;; -=-= info - get-val

;; Logic & Purpose:
;;  ----------------
;;  Cui blocks require parameters that may be defined in three distinct scopes.
;;  This macro provides a unified "Waterfall" lookup and type-safety layer:
;;
;;  1. Priority Sourcing (The Waterfall):
;;     - Local Header (INFO):  Explicit block arguments (e.g., :model "gpt-4").
;;                             If a key exists without a value (e.g., :flag),
;;                             it is treated as a boolean `t`.
;;     - Subtree Properties:   Inherited Org-mode properties. These are
;;                             ALWAYS strings (e.g., #+PROPERTY: model gpt-4).
;;     - Default Value:        The hardcoded fallback if no other source exists.
;;
;;  2. Type Normalization (The Coercion):
;;     Org properties return strings, but Elisp logic needs types. This
;;     logic handles "human" input error (e.g., typing "nil" or "off" in Org):
;;
;;     - 'number:  Converts strings; handles "nil" strings and empty switches as nil.
;;     - 'bool:    Strict whitelist. Only "t", "true", "yes", "on", "1" are `t`.
;;                 Strings like "off", "no", or "0" become `nil`.
;;     - 'string:  Filters out bare switches (t) and "nil" strings to return
;;                 a clean Elisp `nil` symbol.

;; Everything inside the mapcar (like intern and symbol-name) happens
;;  while the code is being loaded or compiled. The cui-block--get-val
;;  function is what actually does the work when the code is executed.


(defun cui-block--get-val (info key &optional prop default type)
  "Resolve and cast VALUE from INFO, Org properties, or DEFAULT.
Arguments
- KEY is keyword as in header specified.
- PROP is keyword without column first character converted to string, used
 to get org property with `org-entry-get-with-inheritance'.
- TYPE is a symbol: number, bool or string or nil to pass is it was
 detected in info.
Return new value."
  (let* ((entry (assoc key info))
         ;; 1. Value sourcing: Priority (Header Alist > Org Prop > Default)
         (entry (or (and entry
                     (or (cdr entry) t))
                (and prop (org-entry-get-with-inheritance prop))))
         (v (or entry default)))
    ;; (print (list "vv" entry v type))
    ;; 2. Declarative Type Casting
    (pcase type
      ('number (cond ((and (eq entry t) (not default)) nil)
                     ((and (eq entry t) default) nil)
                     ((or (null v) (eq v t) (and (stringp v) (string-equal v "nil"))) nil) ; key without value or "nil"
                     ((stringp v) (string-to-number v))
                     ((numberp v) v)
                     (t (user-error "Invalid number: %s" v))))
      ('bool   (when (and v (or (eq v t)
                                (and (stringp v)
                                     (member (downcase v) '("t" "true" "yes" "on" "1")))))
                 t))
      ('string (if (and entry (string-equal entry "nil"))
                   nil
                 ;; else
                 (if (eq entry t) ; no value
                     (if (not default)
                         ""
                       ;; else
                       default)
                   ;; else
                   v)))
      (_ (if (string-equal v "nil")
                   nil
                 ;; else
                 (if (and (not default)
                          (eq v t)) ; no value
                     nil
                   ;; else
                   v))))))

;; info cases:
;; :n - (:n) - (cui-block--get-val '((:n)) :n nil nil 'number) -> nil
;; :n - (:n) - (cui-block--get-val '((:n)) :n nil 10 'number) -> nil
;;  - () - (cui-block--get-val '() :sys) -> nil
;;  - () - (cui-block--get-val '() :sys nil "vv" 'string) -> "vv"
;; :sys - (:sys) - (cui-block--get-val '((:sys)) :sys) -> nil
;; :sys - (:sys) - (cui-block--get-val '((:sys)) :sys nil nil 'string) -> ""
;; :sys - (:sys) - (cui-block--get-val '((:sys)) :sys nil "vv" 'string) -> "vv"
;; :sys "" - (:sys . "") - (cui-block--get-val '((:sys . "")) :sys) -> ""
;; :sys "" - (:sys . "") - (cui-block--get-val '((:sys . "")) :sys nil "vv" 'string) -> ""
;; :sys nil - (:sys . "nil") - (cui-block--get-val '((:sys . "nil")) :sys) -> nil
;; :sys "nil" - (:sys . "nil") - (cui-block--get-val '((:sys . "nil")) :sys) -> nil
;; :sys "nil" - (:sys . "nil") - (cui-block--get-val '((:sys . "nil")) :sys nil "vv" 'string) -> nil
;; :sys "t" - (:sys . "t") - (cui-block--get-val '((:sys . "t")) :sys) -> "t"

;; info cases:
;; - string: '((:model . "openai/gpt-4.1"))
;; - int: '((:max-tokens . 3000))
;; - 'nil: '((:model))
;; - only key: '((:model))
;; - nil: '((:model . "nil"))
;; get value from info:
;; - (alist-get :model '((:model . "nil"))) => "nil"
;; - (alist-get :model '((:model))) => nil
;; - (alist-get :model '(())) => nil
;; - (assoc :model '(())) => nil => (cdr nil) => nil
;; - (assoc :model '((:model))) => (:model) => (cdr '(:model)) => nil
;; - (assoc :model '((:model . "nil"))) => (:model . "nil") => (:model . "nil") => "nil"
;; (concat \":\" (symbol-name sym))
;; Solution:
;; (let* ((v1 (assoc :model '((:model))))
;;           (v2 (cdr v1)))
;;     (if (and v1 (not v2))
;;         "nil"
;;       v2))

;; -=-= get-content: help fn
(defun cui-block--replace-string-in-string (string from to replacement)
  "Replace the substring of STRING from FROM to TO with REPLACEMENT."
  (concat (substring string 0 from)
          replacement
          (substring string to)))

(defun cui-block--apply-noweb (string)
  "Expand noweb Org links in STRING.
Add text property around replaced part to highlight it.
Used as argument for `cui-block-msgs--modify-vector-last-user-content' and
 `cui-block-msgs--modify-vector-content'."
  (cui--debug "cui-block--apply-noweb"  string)
  ;; (org-babel-expand-noweb-references (list "markdown" string))
  (let ((pos 0) beg end replacement)
    (while (string-match "<<\\([^\n]+?\\)>>" string pos)
      (setq beg (match-beginning 0))
      (setq end (match-end 0))

      (setq replacement (org-babel-expand-noweb-references
                        (list "markdown" (substring (substring
                                                     string
                                                     beg end)))))
      (setq pos (+ beg (length replacement)))
      (setq string (cui-block--replace-string-in-string
                    string
                    beg end
                    replacement))
      (add-text-properties beg (+ beg (length replacement)) '(face region) string)))
  string)


(defun cui-block--contents-region (&optional element)
  "Return cons with start and end position of cui block content.
Start and first line after header, end at of line of the first not empty
 line before footer.
Same as `org-src--contents-area', but without content.
Optional argument ELEMENT should be cui block if specified.
Return nil or cons."
  (let ((element (or element (cui-block-p))))
    (when element
      (let ((beg (org-element-property :contents-begin element))
            (end (org-element-property :contents-end element)))
        (cui--debug "cui-block--contents-region %s" beg end)
        (save-excursion
          (if (and beg end)
              (progn
                (goto-char end)
                ;; skip empty lines
                (while (and (bolp) (>= (point) beg))
                  (backward-char))
                (forward-char)
                (cons beg (point)))
            ;; else - empty block
            (org-with-wide-buffer
             (goto-char (org-element-property :begin element))
             (cons (line-beginning-position 2) (line-beginning-position 2)))))))))


(defun cui-block--region (&optional element)
  "Return whole cui block cons start and end positions.
Executes in non-`org-mode' as well.
In not `org-mode' return whole buffer min max position.
Start at header begining of line, end at footer end of line.
Optional argument ELEMENT is cui block."
  (let ((element (or element (when (derived-mode-p 'org-mode)
                               (cui-block-p)))))
    (if element
        (cons (org-element-property :begin element)
	      (save-excursion
                (goto-char (org-element-property :end element))
	        (skip-chars-backward " \r\t\n")
                (point)))
      ;; else
      (when (not (derived-mode-p 'org-mode))
        (cons (point-min) (point-max))))))

;; -=-= get-content: fn

(defun cui-block-get-content (&optional element noweb-control noweb-context not-clear-properties)
  "Extracts the text content of the #+begin_cui...#+end_cui block.
Don't support tags and Org links expansion, for that use
 `cui-block-tags-get-content-main' instead.
ELEMENT is the element of the cui block, use only in current moment, if
 buffer modified you will need new ELEMENT.
If NOWEB-CONTROL boolean is non-nil, activate no noweb references.
If NOWEB-CONTEXT  is non-nil,  NOWEB-CONTROL is  not used,  Org property
 :eval is used, that may be \"yes\" \"tangle\" \"no-export\", etc.
NOWEB-CONTEXT may be one of :tangle, :export or :eval, the last is by
 default, more documentation in `org-babel-noweb-p' function.
same as `org-babel--normalize-body'.
Return string without properties or nil.
Optional argument NOT-CLEAR-PROPERTIES, prevent cleaning of properties,
 we add properties to highlight expanded noweb references for
 previewing."
  (let ((reg (cui-block--contents-region element)))
    (when reg
      (let ((con-beg (car reg))
            (con-end (cdr reg)))
        (cui--debug "cui-block-get-content %s %s" con-beg con-end)
        (org-with-wide-buffer
         (let* ((unexpanded-content (if (or (not con-beg) (not con-end))
                                        (error "Empty block")
                                      ;; else
                                      (string-trim (buffer-substring-no-properties con-beg con-end))))
                (noweb-control (or noweb-control
                                   (org-babel-noweb-p (cui-block-get-info element)
                                                      (or noweb-context :eval))
                                   (org-entry-get (point) "cui-noweb" t)))
                (content (if noweb-control
                             ;; pass info
                             (if not-clear-properties
                                 (cui-block--apply-noweb unexpanded-content)
                               ;; else
                               (org-babel-expand-noweb-references (list "markdown" unexpanded-content))) ; main
                           unexpanded-content)))
           (string-trim content)))))))

;; -=-= help function to call hooks as pipeline with one argument
(defun cui-block--pipeline (funcs init-val &rest args)
  "Process INIT-VAL through a pipeline of functions FUNCS.
Each function in FUNCS is called as (func val &rest ARGS), where VAL is
 the result of previous function (or INIT-VAL for the first), and ARGS
 are optional additional arguments supplied to each function.
So only first argument modified by functions.
Used for `cui-restapi-after-prepare-messages-hook'.
Returns the result of the final function in FUNCS, or INIT-VAL if FUNCS
 is nil."
  (if funcs
      (let ((result init-val))
        (dolist (f funcs result)
          (setq result (apply f result args))))
    ;; else
    init-val))

(defmacro cui-block--pipeline-macro (var-list func-list)
  "Apply FUNC-LIST sequentially to a plist created from VAR-LIST.

Useful for pipelining variable transformations, e.g. in hooks.
Each function should accept and return a plist.  The macro constructs the plist
from VAR-LIST variable names (as keywords) and their current values, then passes
it through each function in FUNC-LIST.

Returns a list of resulting values for VAR-LIST, in order.
If func-list is nil return original VAR-LIST."
  `(let* ((initial-plist
           (list ,@(apply #'append
                          (mapcar (lambda (v)
                                    (list (intern (concat ":" (symbol-name v))) v))
                                  var-list))))
          (result
           (let ((plist initial-plist))
             (dolist (f ,func-list plist)
               (setq plist (funcall f plist)))))
          (vals
           (mapcar (lambda (v)
                     (plist-get result (intern (concat ":" (symbol-name v)))))
                   ',var-list)))
     vals))

;; -=-= regions list: find-region by position

(defun cui-block--find-region-with-position (regions pos)
  "Find region for POS in REGIONS provided.
Return ((START . END) . N) [the region boundaries and region number]
REGION boundary points (sorted, e.g.  (10 20 30)), is positions returned
 by `cui-block--markdown-block-regions' or
 `cui-block--chat-role-regions'.
POS should be within any region, or at its left boundary.  Else return
 nil."
  ;; Initialization: 'start' and 'end' will hold the current region's boundaries.
  ;; 'i' counts regions found so far.
  (let ((start nil)
        (end nil)
        (i -1))
    ;; Iterate through 'regions' list.
    (dolist (x regions)
      ;; Update start and count if x <= pos.
      (if (<= x pos)
          (setq start x i (1+ i))
        ;; If x > pos and 'end' not set, set end boundary.
        (unless end (setq end x))))
    ;; If both start and end found, return region and index.
    (if (and start end)
        (cons (cons start end) i)
      ;; Special case: pos == start and it's at a region boundary.
      (if (and start (not end)
               (eq pos start)
               (> (length regions) 1))
          (cons (cons (nth (- (length regions) 2) regions)
                      start)
                (- i 1))
        ;; else - If not found, return nil.
        ;; (if (and start (not end))
        ;;     (cons (cons start end) i)
          ;; else
          nil))))

;; -=-= at-special-p

(defun cui-block--in-regexp (regexp &optional pos)
  "Return (BEG . END) if POS lies within a match of REGEXP on its line.
POS defaults to point.  Only the line containing POS is searched;
unlike `org-in-regexp', multi-line matches are not considered.
Return nil if POS is not inside any match.  Point is preserved."
  (save-excursion
    (when pos (goto-char pos))
    (let ((pos (point))
          (eol (line-end-position)))
      (beginning-of-line)
      (catch 'found
        (while (re-search-forward regexp eol t)
          (when (and (>= (match-end 0) pos)
                     (<= (match-beginning 0) pos))
            (throw 'found (cons (match-beginning 0) (match-end 0)))))
        nil))))


(defun cui-block--at-special-p (pos &optional what with-surrounding)
  "Return non-nil if POS is inside or at a special block construct.
WHAT is a symbol or list among `table', `quote', `link',
`chat-prefix', `chat-prefix-line', `bold', and `latex'
\(nil means all).
WITH-SURROUNDING, when non-nil, returns the span including the
surrounding delimiters (the default behavior).  When nil, returns
the span of the inner content only, excluding the enclosing
delimiters where applicable.

Each matching clause returns a (BEG . END) cons; the first wins.
`bold' returns the span of the innermost enclosing `**'/'***' pair
on POS's line.  `latex' returns the span of an enclosing
\\[...\\], \\(...\\) (multiline or inline) construct.
Point and match data are modified as a side effect."
  (goto-char pos)
  (beginning-of-line)
  (let ((what (if (listp what) what (list what)))
        (beg (point))
        (eol (line-end-position)))
    (unless what
      (setq what '(table quote chat-prefix-line link latex bold)))
    (or (and (memq 'chat-prefix what)
             (cui-block--in-regexp cui-block--chat-prefixes-re pos))
        (and (memq 'link what)
             (cui-block--in-regexp org-link-any-re pos))
        ;; LaTeX: multiline \\[ ... \\]  and  \\( ... \\)  (any number of
        ;; lines), then inline \\( ... \\) on POS's line.
        (and (memq 'latex what)
             (let ((res nil))
               (goto-char beg)
               (while (and (not res)
                           (re-search-forward
                            "[^\\(]\\\\\(.*\\\\\)[^\\)]" eol t))
                 (when (and (<= (match-beginning 0) pos)
                            (>= (match-end 0) pos))
                   (if with-surrounding
                       (setq res (cons (match-beginning 0) (match-end 0)))
                     ;; Trim the surrounding \\( and \\) delimiters
                     (setq res (cons (+ (match-beginning 0) 2)
                                     (- (match-end 0) 2))))))
               res))
        (and (memq 'bold what)
             (progn
               (goto-char beg)
               (let ((res (or (cui-block--markdown-in-paired-p "***" pos)
                              (cui-block--markdown-in-paired-p "**" pos))))
                 (when res
                   (cons (nth 0 res) (1+ (nth 1 res)))))))


             ;; (progn
             ;;   (goto-char beg)
             ;;   (let ((stack nil) (result nil))
             ;;     (while (and (not result)
             ;;                 (re-search-forward "\\(\\*\\{2,3\\}\\)" eol t))
             ;;       (let ((mbeg (match-beginning 0))
             ;;             (mend (match-end 0))
             ;;             (len (length (match-string 1))))
             ;;         (if (and stack (= (caar stack) len))
             ;;             (let ((op (pop stack)))
             ;;               (when (and (<= (cdr op) pos) (>= mbeg pos))
             ;;                 (if with-surrounding
             ;;                     (setq result (cons (cdr op) mend))
             ;;                   ;; Trim the ** or *** delimiters
             ;;                   (setq result (cons (+ (cdr op) len)
             ;;                                      (- mend len))))))
             ;;           (push (cons len mbeg) stack))))
             ;;     result)))

        (cond ((and (memq 'quote what) (looking-at "^\\s-*> "))
               (if with-surrounding
                   (cons beg eol)
                 (cons (match-end 0) eol)))
              ((and (memq 'chat-prefix-line what)
                    (looking-at cui-block--chat-prefixes-re))
               (if with-surrounding
                   (cons beg (match-end 0))
                 (cons (match-end 0) eol)))
              ((and (memq 'table what)
                    (looking-at "^[ \t]*\\(|\\|\\+-[-+]\\).*"))
               (cons beg eol))))))

;; -=-= Markdown - block - regions, block-p, content-range

(defun cui-block--markdown-block-regions (beg end)
  "Return positions of markdown subblocks beginning and ending at headers.
Executes in non-`org-mode' as well.
BEG and END is a range in which to search markdown.

Executes in non-`org-mode' as well.

Blocks inside a section introduced by `cui-block--chat-prefixes-re'
are ignored, because chat prefixes act as page separators.

Return list of integers positions or nil.
Positions in list are beginnings of lines with ```.
Move pointer and modify the match data."
  (goto-char beg)
  (let (regions markdown-beg)
    (while (< (point) end)
      (let* ((loop-start (point))
             ;; 1) find next chat-prefix separator (or end if none).
             (sep-found (re-search-forward cui-block--chat-prefixes-re end t))
             (sep-beg (if sep-found (match-beginning 0) end))
             (sep-end (if sep-found (match-end 0) end)))
        ;; rewind to loop-start: the markdown search must cover
        ;; [loop-start, sep-beg), which starts *before* the separator.
        (goto-char loop-start)
        ;; 2) find markdown block, bounded by sep-beg.
        (if (and (re-search-forward cui-block--markdown-beg-end-re sep-beg t)
                 (setq markdown-beg (line-beginning-position))
                 (re-search-forward cui-block--markdown-end-re sep-beg t))
            (progn
              (push markdown-beg regions)
              (push (line-beginning-position) regions))
          ;; no block before separator: skip separator section
          (goto-char (if sep-found sep-end end)))))
    ;; trailing unterminated block
    (when (and regions
               (not (member markdown-beg regions))
               (progn (goto-char markdown-beg)
                      (looking-at cui-block--markdown-begin-re)))
      (push markdown-beg regions)
      (push end regions))
    (when regions
      (reverse regions))))


(defun cui-block--markdown-between-block-regions (beg end &optional block-regions)
  "Return non-empty text ranges outside markdown blocks in BEG..END.
Each element is a cons cell (START . END) of buffer positions covering
text before the first block, between consecutive blocks, or after the
last block:
  - before the first ``` block (first line after cui block header),
  - between consecutive ``` blocks (END at the first line of a block,
    START at the end line of the preceding block),
  - after the last ``` block (at the final line of the cui block).
For `cui-block--contents-region'.
Positions are line-beginning positions (or BEG / END as appropriate).
Empty gaps and adjacent blocks are omitted.

Executes in non-`org-mode' as well.

If BLOCK-REGIONS is non-nil, use it instead of calling
`cui-block--markdown-block-regions'.  Works outside `org-mode'.
Return a list of (START . END) cons cells, or nil when none exist."
  (let ((blocks (or block-regions (cui-block--markdown-block-regions beg end)))
        (prev-end beg)
        (result nil))
    ;; `blocks' is a flat ascending list (b1 e1 b2 e2 ...).
    ;; Walk it pair-by-pair, emitting a gap whenever the running tail
    ;; of the previous block is strictly before the next block's beg.
    (while blocks
      (let ((b (car blocks))
            (e (cadr blocks)))
        (when (< prev-end b)
          (push (cons prev-end b) result))
        (setq prev-end e)
        (setq blocks (cddr blocks))))
    ;; Trailing gap (or the whole region when there are no blocks,
    ;; in which case prev-end is still BEG).
    (when (< prev-end end)
      (push (cons prev-end end) result))
    (nreverse result)))

;; (cui-block--markdown-between-block-regions 4396 5050 '(4426 5022 5027 5036)) ; => ((4396 . 4426) (5022 . 5027) (5036 . 5050))

(defun cui-block--markdown-block-p (&optional limit-start limit-end regions)
  "Return (cons beg end) if current line is inside markdown block or nil.
Executes in non-`org-mode' as well.
If POS is not provided current cursor position is used.
LIMIT-START and LIMIT-END are parameters for
 `cui-block--markdown-block-regions', if not provided cui block
 content region is used or `point-min' and `point-max`.
If REGIONS parameter is provided it is useed instead of LIMIT-START and
 LIMIT-END.
If POS at the footer of block, return nil.

Return (cons beg end), Where beg is bol for markdown block, end is bol
 of next line after markdown block.  If not found return nil.

Move pointer at the end of the last markdown subblock footer and modify
 the match data."
  (cui--debug "cui-block--markdown-block-p N0 %s %s" limit-start limit-end)
  ;; - preparation
  (let ((pos (line-beginning-position))
        (reg (unless (and limit-start limit-end)
               (if (derived-mode-p 'org-mode)
                   (or (cui-block--contents-region)
                       (error "Not at cui block in Org mode"))
                 ;; else
                 (cons (point-min) (point-max))))))
    (let ((limit-start (or limit-start (car reg)))
          (limit-end (or limit-end (cdr reg))))
      ;; - main
      (cui--debug "cui-block--markdown-block-p N1 %s %s %s" pos limit-start limit-end)
      (when-let* ((regions (or regions (cui-block--markdown-block-regions limit-start limit-end)))
                  (res (cui-block--find-region-with-position regions pos)))
        (cui--debug "cui-block--markdown-block-p N10 %s %s %s" (point) regions res)
        (if (zerop (mod (cdr res) 2)) ; we need 0 2 4
            (car res)
          ;; else - special case - pointer at the footer line.
          (cui--debug "cui-block--markdown-block-p N11" regions res)
          (goto-char pos)
          (when (and (looking-at cui-block--markdown-end-re)
                     (> (length regions) (cdr res)))
            ;; second attempt
            (forward-line -1)
            (let ((res (cui-block--find-region-with-position regions (point))))
              (cui--debug "cui-block--markdown-block-p N2" res)
              (when (zerop (mod (cdr res) 2))
                (car res)))))))))


(defun cui-block--markdown-block-content-range (m-block-start m-block-end)
  "For markdown subblock return cons of content start and content ends.
M-BLOCK-START M-BLOCK-END are line begin position of markdown range with
 header and footer as returned by `cui-block--markdown-block-p',
 `cui-block--markdown-block-regions'.

Move pointer."
  (goto-char m-block-end) ; begin of line at ```
  (while (bolp)
    (backward-char))
  (cons (save-excursion
          (goto-char m-block-start)
          (forward-line)
          (point))
        (point)))


;; -=-= Markdown - in-bold-p, in-quotes-p
(defun cui-block--markdown-in-paired-p (delimiter &optional pos beg end)
  "Return cons of inside-bounds of the markdown quote pair containing POS.
The car is the position right after the opening DELIMITER; the cdr is
the position right before the closing DELIMITER.  For an empty pair
\(adjacent delimiters) both bounds coincide, so CAR = CDR.  POS on
either delimiter counts as inside.  Return nil if POS is not inside
such a pair.

If BEG END are not provided, look for DELIMITER at the current line only.
DELIMITER must be a non-empty string (\"`\" or \"```\"), defaults to \"`\".

Match data is modified as a side effect."
  (let ((pos (or pos (point))))
    (goto-char (or beg (line-beginning-position)))
    (let ((eol (or end (line-end-position)))
          (result nil)
          (count 0)
          start
          open-end
          stop)

      ;; get all before
      (while (and (not stop) (search-forward delimiter eol t))
        (let ((odd-p (= (mod count 2) 1)))
          (if (and (> (match-beginning 0) pos)
                   (not odd-p))
              (setq stop t)
            ;; else
            (if (and odd-p
                     (or (> (match-beginning 0) pos)
                         (>= (1- (match-end 0)) pos)))
                (progn
                    (setq result (list start (1- (match-end 0)) open-end  (match-beginning 0) ))
                    (setq stop t))
              ;; else
              (setq count (1+ count))

              (setq start (match-beginning 0))
              (setq open-end (match-end 0)) ; character after

              ;; (print (list count start open-end stop))
              (goto-char open-end)))))
        (goto-char pos)
        result)))

(defun cui-block--markdown-in-bold-p (pos)
  "Check if POS position at `**' or `*' in current buffer."
  (or (cui-block--markdown-in-paired-p "**" pos)
      (cui-block--markdown-in-paired-p "*" pos)))


(defun cui-block--markdown-in-quotes-p (pos)
  "Return t if POS position in markdown backquote block at current line.
Executes in non-`org-mode' as well.
\(```...``` or `...`\) on current line or at quote itself.
If pos at quite it will be found too.

Move pointer and modify the match data as a side effect."
  (or (cui-block--markdown-in-paired-p "```" pos)
      (cui-block--markdown-in-paired-p "`" pos)))


;; -=-= Markdown - block - fix indentation

(defun cui-block--indentation-dedent-string (text)
  "Remove common leading spaces from multi-line string TEXT.
Return multi-line fixed string."
  (let ((lines (split-string text "\n"))
        (min-indent nil))
    ;; Pass 1: minimum leading-space count over non-blank lines.
    (dolist (line lines)
      (unless (string-match-p "\\` *\\'" line) ; all spaces
        (let ((indent (string-match "[^ ]" line)))  ; nil if all spaces
        (setq indent (or indent (length line)))
          (setq min-indent (if min-indent (min min-indent indent) indent)))))
    ;; Pass 2: cut and concat lines
    (cond
     ((or (null min-indent) (zerop min-indent)) text)
     (t
      (mapconcat
       (lambda (line)
           (substring line (min (length (string-trim-left line "")) min-indent)))
       lines "\n")))))

(defun cui-block--indentation-dedent-lines (line-beg line-end)
  "Remove common leading spaces from lines LINE-BEG..LINE-END.
Where LINE-BEG from 1.
Careful, move pointer.
Modify current buffer."
  ;; (interactive "*nStart line: \nnEnd line: ")
  (cui--debug "cui-block--indentation-dedent-lines %s %s" line-beg line-end)
  (goto-char (point-min))
  (forward-line (1- line-beg))
  (let* ((begin (point))
         (nlines (- line-end line-beg -1))
         (min-indent nil))
    ;; Pass 1: find minimum leading-space count over non-blank lines.
    (let ((n nlines))
      (while (> n 0)
        (let ((bol (point))
              (eol (line-end-position)))
          (when (re-search-forward "[^ \r]" eol t)
            (setq min-indent
                  (min (or min-indent most-positive-fixnum)
                       (- (match-beginning 0) bol)))))
        (forward-line 1)
        (setq n (1- n))))
    ;; Pass 2: strip min-indent leading spaces from each line.
    (when (and min-indent (> min-indent 0))
      (goto-char begin)
      (let ((n nlines))
        (while (> n 0)
          (delete-region (point)
                         (min (+ (point) min-indent) (line-end-position)))
          (forward-line 1)
          (setq n (1- n)))))))


;; -=-= Markdown - block - compose
;; cui-block-tags--compose-m-block
(defun cui-block--compose-m-block (content &optional lang header)
  "Surround CONTENT string in markdown block with HEADER string.
Surrounded markdown block have LANG or \"auto\".
Markdown blocks and message prefixes in CONTENT are escaped.
Remove unneded spaces from content.

Optional arguments:
- LANG is a language of content, it is used in header.
- HEADER is a line above markdown to describe it for LLM, should not have
 new line characters at edges.
- HEADER added after first chat prefix or just at the begining if
 CONTENT dont starts with chat prefix.
To detect LANG use `cui-block-tags--filepath-to-language'.
Return string or nil if content is empty."
  (cui--debug "cui-block--compose-m-block N1 lang=%s header=%s" lang header)
  (cui--debug "cui-block--compose-m-block N2" content)
  (when (and content
             (not (string-empty-p content)))
    (let* (;; fix indentation
           (ct (cui-block--indentation-dedent-string content))
           ;; mask message prefix
           (ct (replace-regexp-in-string cui-block--chat-prefixes-re
                                              "_\\&"
                                              ct))
           ;; mask inner markdown blocks
           (ct (string-replace "```" "\\`\\`\\`" ct))
           ;; wrap in markdown block
           (ct (concat "\n```" (or lang "auto") "\n"
                            ct
                            "\n```"))
           ;; add header
           (ct (concat (when  header ; (not (string-equal-ignore-case lang "ai")))
                         (concat "\n" header))
                       ct)))
      (cui--debug "cui-block--compose-m-block N3" ct)
      ct)))


;; -=-= Markdown - headers folding, end of current
(defun cui-block--markdown-heading-p ()
  "Check if cursor at # header, ignore markdown blocks.
like `org-before-first-heading-p'."
  (save-excursion
    (forward-line 0) ; (move-beginning-of-line 1) ?
    (and (looking-at cui-block--markdown-header-re)
         (not (cui-block--markdown-block-p)))))

(defun cui-block--markdown-heading-back-to ()
  "Go back to beginning of heading, return point or nil.
Respect message prefixes, cui blocks and --- page separator.
`org-back-to-heading-or-point-min'."
  (or (when (cui-block--markdown-heading-p)
        (let ((lbp (line-beginning-position))) ; returns point
          (goto-char lbp)))
      (let* ((beg-of-message (cui-block--find-next-prev-region -1))
             (page-sep (save-excursion
                        (catch 'result
                          (while (re-search-backward "^---" beg-of-message t)
                            (when (save-excursion (not (cui-block--markdown-block-p)))
                              (throw 'result (line-beginning-position))))
                          nil)))
             (min-lim-pos (max beg-of-message ; begin of prefix or block
                               (or page-sep (point-min)))))
        (re-search-backward cui-block--markdown-header-re min-lim-pos t))))

(defun cui-block--markdown-heading-end-of-subtree (&optional reverse)
  "Goto to the end of a visible subtree at point and return point.
If REVERSE is non-nil, goto to the beginning of the subtree instead.
Cursors should be at header."
  (when (cui-block--markdown-heading-back-to)
    (let* ((current-level (save-excursion
                            (beginning-of-line)
                            (if (looking-at cui-block--markdown-header-re)
                                (length (match-string 1))
                              1)))
           (start (line-beginning-position))
           (beg-of-message (save-excursion (cui-block--find-next-prev-region -1)))
           (end-of-message (save-excursion (cui-block--find-next-prev-region)))
           (page-sep (save-excursion
                       (when (re-search-forward "^---" end-of-message t)
                         (unless (save-excursion (cui-block--markdown-block-p))
                           (forward-line)
                           (line-beginning-position)))))
           (lim (min end-of-message (or page-sep end-of-message (point-max))))
           (re (format "^\\(#\\{1,%d\\}\\) " current-level))
           (not-block-p (lambda ()
                          (save-excursion
                            (move-beginning-of-line 1)
                            (not (cui-block--markdown-block-p)))))
           found)

      (cui--debug "cui-block--markdown-heading-end-of-subtree reverse=%s current-level=%s lim=%s"
                  reverse current-level lim)

      (if reverse
          (progn
            (beginning-of-line)
            (while (and (not found)
                        (re-search-backward re beg-of-message t))
              (when (funcall not-block-p)
                (setq found (line-beginning-position)))))
        ;; else
        (progn
          (end-of-line)
          (while (and (not found)
                      (re-search-forward re lim t))
            (when (funcall not-block-p)
              (setq found (line-beginning-position))))))

      (cond
       (found (goto-char found))
       (reverse (goto-char start))
       (t (goto-char lim) (beginning-of-line)))
      (point))))


;; -=-= response: insert
(defun cui-block--insert-single-response (end-marker &optional text insert-me not-final)
  "Insert result to cui block.
If text is nil, it counts as INSERT-ME and FINAL.

Set as callback `cui-restapi--url-request-on-change-function' in
`cui-restapi--url-request'.
- END-MARKER is where to put result, is a buffer and position at the end
  of block, from `cui-block--get-content-end-marker' function.
- TEXT  is  string  from  the  response of  OpenAI  API  extracted  with
  `cui-restapi--get-single-response-text'.
- if INSERT-ME is not nil, [ME] inserted.
- if NOT-FINAL is non-nill, fill-function is not used.
Variable `cui-block-roles-prefixes' is used to format role to text."
  (cui--debug "cui-block--insert-single-response end-marker %s \n insert-me %s \n not-final %s \n text:"
              end-marker insert-me not-final text)
  (let ((buffer (marker-buffer end-marker))
        (pos (marker-position end-marker))
        (text (when text (string-trim text))))
    (cui--debug "cui-block--insert-single-response buffer,pos:" buffer pos "")
    ;; - write in target buffer
    (with-current-buffer buffer ; Where target cui block located.
      (save-excursion
        ;; set mark (point) to allow user "C-u C-SPC" command to easily select the generated text
        (push-mark end-marker t)
        ;; - go  to the end of previous line and open new one
        (goto-char (1- pos)) ; to use insert before end-marker to preserve it at the end of block

        (when (and text (not (string-empty-p text)))
          ;; - remove empty lines between end of block and user question.
          (while (bolp)
            (delete-char -1))
          (newline)
          (newline)
          ;; - insert [ai]: and response
          (insert "[" (car (rassoc 'assistant cui-block-roles-prefixes)) "]: "
                  (if (string-match "\n" text) ; multiline answer we start with a new line.
                      "\n"
                    ;; else
                    "")
                  text)

          ;; - update marker
          (forward-char) ; for [ME] to the line of end block
          (set-marker end-marker (point))
          ;; - hook
          (undo-boundary)
          (run-hook-with-args 'cui-block-after-chat-insertion-hook 'start nil pos nil)
          (run-hook-with-args 'cui-block-after-chat-insertion-hook 'end text pos nil)
          ;; - "auto-fill"
          (when (and cui-block-fill-function
                     (not not-final))
            (undo-boundary)
            (funcall cui-block-fill-function pos nil))

          (org-element-cache-reset)

          (setq pos (marker-position end-marker))
          (goto-char pos))

        ;; - Insert [ME]
        (when insert-me
          (while (bolp)
            (delete-char -1))
          (newline)
          (newline)
          (insert "[" (car (rassoc 'user cui-block-roles-prefixes)) "]: \n")
          (forward-char -1)
          (setq pos (point))
          (set-marker end-marker pos)))

      (when (or insert-me (and text (not (string-empty-p text))))
        (when cui-block-jump-to-end-of-block
          (goto-char pos))
        ;; final
        (org-element-cache-reset)
        (undo-boundary)))))

;; Used in `cui-restapi--normalize-response' and in `cui-block--insert-stream-response'
(cl-deftype cui-block--response-type ()
  '(member role text stop error))

(cl-defstruct cui-block--response ; :type is not enforced now
  (type (user-error "No default value") :type cui-block--response-type)
  (payload (user-error "No default value") :type string))

;; (make-cui-block--response :type 'role :payload "user") ; #s(cui-block--response role "user")
;; (make-cui-block--response :type 'role) ; error
;; (make-cui-block--response :payload "role") ; error
;; (make-cui-block--response :type nil :payload "role") ; #s(cui-block--response nil "role")
;; (make-cui-block--response :type 'role :payload nil) ; #s(cui-block--response role nil)
;; (cui-block--response-type (make-cui-block--response :type 'role :payload "asd")) ; 'role
;; (cui-block--response-payload (make-cui-block--response :type 'role :payload "asd")) ; "asd"

(defvar-local cui-block--current-insert-position-marker nil
  "Where to insert the result.
Used for `cui-block--insert-stream-response'.")

(defvar-local cui-block--current-chat-role nil
  "During chat response streaming, this holds the role of the \"current speaker\".
Used for `cui-block--insert-stream-response'.")

(defun cui-block--insert-stream-response (end-marker &optional responses error-function insert-me)
  "Insert result to cui block for chat mode.
When first chunk received we stop waiting timer for request.
END-MARKER'is where to put result,
RESPONSES is a list of cui-block--response, processed by
`cui-restapi--normalize-response', consist of type symbol and payload
string.
Used as callback for `cui-restapi--url-request', called in url buffer.

Optional argument ERROR-FUNCTION should accept string as parameter.

Called within url-buffer.
Use buffer-local variables:
`cui-block--current-insert-position-marker',
`cui-block--current-chat-role'.

If response is multiline `cui-block-fill-function' may not
work properly.(may be old)
Argument INSERT-ME insert [ME]: at stop type of message."
  ;; (cui--debug "cui-block--insert-stream-response1 %s" (cui-restapi--normalize-response response)) ; response
  (cui--debug "cui-block--insert-stream-response N1" responses)
  (when responses
    (let ((buffer (marker-buffer end-marker))
          (pos (or cui-block--current-insert-position-marker
                   (marker-position end-marker)))
          (c-chat-role cui-block--current-chat-role)
          stop-flag)
      (cui--debug "cui-block--insert-stream-response N1 %s" buffer pos c-chat-role)
      ;; (cui--debug "cui-block--insert-stream-response2 %s" normalized)
      ;; (cui--debug "cui-block--insert-stream-response" normalized)
      (unwind-protect ; we need to save variables to url buffer
          (with-current-buffer buffer ; target buffer with block
            (save-excursion
              ;; - LOOP Per message
              (dolist (response responses)
                (unless stop-flag
                  (let ((type (cui-block--response-type response)) ; symbol
                        (payload (cui-block--response-payload response))
                        previous-role-prefix) ; string
                    (cui--debug "cui-block--insert-stream-response N1_1 %s %s %s" type end-marker cui-block--current-insert-position-marker)

                    (goto-char pos)
                    ;; - Remove lines above and provide space below, should be covered with tests.
                    (when (looking-at cui-block--cui-block-end-re) ; "#\\+end"
                      (goto-char (1- pos)) ; to use insert before end-marker to preserve it at the end of block
                      (while (bolp)
                        (delete-char -1))
                      (setq pos (point)))

                    ;; - Type of message
                    (pcase type
                      ('role (when (not (string= payload c-chat-role)) ; payload = role
                               (goto-char pos)

                               (setq c-chat-role payload)
                               (let* ((role-cui (or (cdr (assoc-string payload cui-block-roles-restapi))
                                                    cui-block-roles-restapi-unknown)) ; string to symbol
                                      (role-prefix (car (rassoc role-cui cui-block-roles-prefixes))))
                                 ;; run hook
                                 (when (and previous-role-prefix
                                            (not (string-equal previous-role-prefix role-prefix)))
                                   (run-hook-with-args 'cui-block-after-chat-insertion-hook 'end nil pos t))
                                 (setq previous-role-prefix role-prefix)
                                 ;; insert text
                                 (insert "\n[" role-prefix "]:\n")
                                 ;; run hook
                                 (run-hook-with-args 'cui-block-after-chat-insertion-hook 'role payload pos t)

                                 (setq pos (point)))))
                      ('text (progn ; payload = text
                               (goto-char pos)
                               (insert payload)
                               ;; - "auto-fill" if not in code block
                               (when cui-block-fill-function
                                 (funcall cui-block-fill-function pos t))

                               (run-hook-with-args 'cui-block-after-chat-insertion-hook 'text payload pos t)

                               (setq pos (point))))
                      ('error (progn
                                (setq stop-flag t)
                                (if error-function
                                    (funcall error-function payload (cui-block-get-header-marker))
                                  (error (cui-block--response-payload response)))))

                      ('stop (progn ; payload = stop_reason
                               (cui--debug "cui-block--insert-stream-response N2 stop_reason: %s" payload)
                               (goto-char pos)
                               (undo-boundary)
                               (run-hook-with-args 'cui-block-after-chat-insertion-hook 'end nil pos t)
                               (let ((text (concat "\n\n[" (car (rassoc 'user cui-block-roles-prefixes)) "]: "))) ; "ME"
                                 (if insert-me
                                     (insert text)
                                   ;; else
                                   (setq text ""))
                                 (setq pos (point)))

                               (org-element-cache-reset)
                               (setq stop-flag t))))))))
            ;; - without save-excursion - stop: go to the end.
            (when (and cui-block-jump-to-end-of-block
                       stop-flag)
              ;; for jumping
              (unless (region-active-p)
                (push-mark nil t))

              (goto-char pos)))
        ;; - after buffer - UNWINDFORMS - save variables to url-buffer
        (setq cui-block--current-insert-position-marker pos)
        (setq cui-block--current-chat-role c-chat-role)))))

;; -=-= chat: collect-chat-messages
(defun cui-block--get-chat-messages-positions (content-start content-end &optional prefix-re) ;  markdown-check
  "Return a flat list of positions for chat messages in current buffer.
Positions CONTENT-START CONTENT-END used as boundaries.
If MARKDOWN-CHECK is not-nil, positions counted only if not in markdown
 block.
Return positions  as start points  that match PREFIX-RE (normally  it is
`cui-block--chat-prefixes-re') at beginning of prefix,
and additional positions of content start
and content end at the beginin and the end of flat list."
  (when (< content-end content-start)
    (error "Point is at wrong position"))
  (cui--debug "cui-block--get-chat-messages-positions")
  ;; (cui--debug "cui-block--get-chat-messages-positions N2" (buffer-substring-no-properties content-start content-end))
  (save-excursion
    (let ((prefix-re (or prefix-re cui-block--chat-prefixes-re))
          ;; (regions (cui-block--markdown-block-regions content-start content-end)) ; for speed
          (positions))
      (goto-char content-start)
      ;; Collect all chat header positions
      (while (re-search-forward prefix-re content-end t) ; point at begin of next line or after space
        ;; (cui--debug "messages-positions1 %s" (point))
        ;; check that we are not in markdown subblock
        ;; (if markdown-check ; if t enable markdown check
        ;;     (unless (save-match-data
        ;;               (save-excursion
        ;;                 (cui-block--markdown-block-p content-start content-end regions)))
        ;;       (push (match-beginning 0) positions))
          ;; else
          (push (match-beginning 0) positions)
        (goto-char (match-end 0)))
      (setq positions (nreverse positions))
      ;; Ensure content-start is included first
      (unless (and positions (= (car positions) content-start))
        (push content-start positions))
      ;; Ensure content-end is included at last
      (unless (and positions (= (car (last positions)) content-end))
        (setq positions (append positions (list content-end))))
      ;; return
      positions)))

(defun cui-block--chat-role-regions (&optional element)
  "Simplification for `cui-block--get-chat-messages-positions'.
Executes in non-`org-mode' as well.
Optional argument ELEMENT should be cui block
Return line begining positions of first line of content, roles,
 #+end_cui line."
  (let* ((element (or element (when (derived-mode-p 'org-mode)
                                (cui-block-p))))
         (reg (or (when element (cui-block--contents-region element))
                  (cons (point-min) (point-max)))) ; in ai file
         (con-beg (car reg))
         (con-end (cdr reg)))
    (cui-block--get-chat-messages-positions con-beg con-end cui-block--chat-prefixes-re)))


(defun cui-block--chat-the-last-region (&optional element)
  "For cui-block ELEMENT return cons of last message beginin and end positions."
  (let* ((positions (cui-block--chat-role-regions element))
         (last-beg (car (last positions 2))) ; line begin position with prefix
         (last-end (car (last positions)))) ; beginin of line of the final #+end of cui
    ;; skip chat prefix
    (save-excursion
      (goto-char last-beg)
      (when (re-search-forward cui-block--chat-prefixes-re (line-end-position) t)
        (when (eq (match-beginning 0) last-beg)
          (setq last-beg (point)))))
    (cons last-beg last-end)))

;; -=-= Interactive: jump forward/backward

(defun cui-block--find-next-prev-region (&optional direction current-point regions)
  "Find the N-th next or previous region boundary.
DIRECTION is an integer: positive to move forward N regions, negative to
 move backward.
CURRENT-POINT is the position to start from (defaults to point).
REGIONS is a list of region boundaries (defaults to
 `cui-block--chat-role-regions`).
Returns the position of the N-th region boundary in the given DIRECTION,
 or nil if not found."
  (let* ((direction (or direction 1))
         (n (abs direction))
         (current-point (or current-point (point)))
         (regions (or regions (cui-block--chat-role-regions)))
         (count 0))
    (catch 'found
      (dolist (r (if (> direction 0) regions (reverse regions)))
        (when (if (> direction 0)
                  (> r current-point)
                (< r current-point))
          (setq count (1+ count))
          (when (= count n)
            (throw 'found r))))
      nil)))

(defun cui-block-next-message (&optional arg)
  "Navigate between cui block messages based on ARG.
Executes in non-`org-mode' as well.
ARG may be nil, forward if positive or backward if negative between
 roles in cui block.
Set cursor at next chat role or end block line or end of buffer."
  (interactive "^p")
  (or arg (setq arg 1))
  (when (and arg (< arg 0))
    (forward-line -1))
  (let ((target-region (cui-block--find-next-prev-region arg)))
    (cui--debug "cui-block-next-message %s %s" target-region arg)
    ;; Save cursor position if no region is active
    (unless (region-active-p) (push-mark nil t))
    ;; Jump to the target region if it exists
    (when target-region
      (goto-char target-region))))

(defun cui-block-previous-message (&optional arg)
  "Call `org-previous-visible-heading' or jump to previous ai message.
Work if cursor in cui block.
If at the first message, jump to the begining of current cui block.
Optional ARG should be positiove, 1 mean previous message."
  (interactive "^p")
  (cui-block-next-message (- (or arg 1))))


(defun cui-block-next-item (&optional arg)
  "Jump forward/backward by items, item type detected by cursor position.
Optional ARG may be positive or negative to indicate direction and
steps."
  (interactive "^p")
  (or arg (setq arg 1))
  (let* ((reg (or (cui-block--contents-region)
                  (cons (point-min) (point-max))))
         (beg (car reg))
         (end (cdr reg))
         (forward   (> arg 0))
         (step      (if forward -1 1))
         (search-fn (if forward #'re-search-forward #'re-search-backward))
         (bound     (if forward end beg))
         (moved     nil))
    (cond
     ;; begin/end of cui block
     ((save-excursion
        (move-beginning-of-line 1)
        (looking-at cui-block--cui-block-begin-end-re))
      (cui--debug "cui-block-next-item 1 begin/end %s" (/= arg 0))
      (if forward (end-of-line) (beginning-of-line))
      (while (and (/= arg 0)
                  (funcall search-fn
                           cui-block--cui-block-begin-end-re nil t))
        (cui--debug "cui-block-next-item 1.1 begin/end FFF")
        (setq arg (+ arg step))
        (setq moved t))
      (when moved (beginning-of-line)))

     ;; 1. Markdown Headers Clause
     ((and (cui-block--markdown-heading-p)
           (progn
             (cui--debug "cui-block-next-item 2 markdown-headers")
             (while (/= arg 0)

               (if (> arg 0)
                   (cui-block--markdown-heading-end-of-subtree)
                 ;; else
                 (cui-block--markdown-heading-end-of-subtree t))
               (setq arg (+ arg step))))))

     ;; 2. Markdown Block Beg/End Clause
     ((save-excursion
        (move-beginning-of-line 1)
        (looking-at cui-block--markdown-beg-end-re))
      (cui--debug "cui-block-next-item 3 markdown-block-beg/end forward=%s" forward)
      (if forward (end-of-line) (beginning-of-line))
      (while (and (/= arg 0)
                  (funcall search-fn
                           cui-block--markdown-beg-end-re bound t))
        (setq arg (+ arg step))
        (setq moved t))
      (when moved (beginning-of-line)))

     ;; message
     (t
      (cui--debug "cui-block-next-item 4 message")
      (cui-block-next-message arg)))))


(defun cui-block-previous-item (&optional arg)
  "Jump backward by items, item type detected by cursor position.
ARG should be positive number or nil."
  (interactive "^p")
  (cui-block-next-item (- (or arg 1))))

;; -=-= Interactive: mark-at-point - steps

(defun cui-block-mark-chat-message-at-point ()
  "Mark the prompt at point: [ME:], [AI:].
Used in `cui-block-mark-step-chat-message' and in
 `cui-block-mark-at-point'."
  (interactive)
  (when (cui-block-p)
    (when-let* ((regions (cui-block--chat-role-regions))
                (reg (car (cui-block--find-region-with-position regions (point))))
                (beg (car reg))
                (end (cdr reg)))
      (unless (region-active-p)
        (goto-char beg)
        (push-mark end t t)
        reg))))


(defvar cui-block-mark-word-chars "[:alnum:]_<>/@-")
(defvar cui-block-mark-step-word-seps (list "[[:space:]]" ">" "\\*\\*" "__" "(" ")"))

(defun cui-block-mark-step-word (pos _block-beg _block-end &optional include-separators)
  "Mark the word at POS using cui word separators.
Separators: whitespace, `>', `**', `__'.  Word characters are
letters, digits, `_', `-', and common function-name punctuation
\(but not `.', `,', or the separators above).

Special constructs in `quote', `chat-prefix', `link', `latex' and
`bold' are checked first via `cui-block--at-special-p'.

When INCLUDE-SEPARATORS is nil (the default), the buffer is
narrowed to any detected special span and the word scan runs
inside it, so the returned word excludes the surrounding
delimiters (e.g. `**goto-char**' returns just `goto-char').

When INCLUDE-SEPARATORS is non-nil, the full special span is
returned as-is, i.e. the surrounding delimiters are kept
\(e.g. `**goto-char**' returns the whole `**goto-char**').

Returns nil when point sits on a separator or immediately after
a `**'/`__' pair and no special construct matched."
  (message "a word")
  ;; Regexp / character-set definitions:
  ;;   SEPS       -- delimiters that bound a word (whitespace, `>',
  ;;                 `**', `__').
  ;;   WORD-RE    -- one word character (used with `looking-at-p').
  ;;   WORD-SKIP  -- same set, in `skip-chars-forward/backward' form
  ;;                 (NO outer brackets, `-' last so it is literal).
  (let ((seps cui-block-mark-step-word-seps)
        (word-re (concat "[" cui-block-mark-word-chars "]"))

        ;; (word-re "[[:alnum:]_!?=<>+*/&%$#:~^@'-]")
        ;; (word-skip "[:alnum:]_!?=<>+*/&%$#:~^@'-")
        (word-skip cui-block-mark-word-chars))
    ;; Restrict all scanning below to the detected special span (if
    ;; any), so the span's own delimiters never leak into the word.
    (save-restriction
      ;; Detect a markdown quote or any special construct (quote,
      ;; chat-prefix, link, latex, bold).  SPAN is a cons (BEG . END)
      ;; or nil.
      (let* ((span-quotes (let ((q (or (cui-block--markdown-in-quotes-p pos)
                                       (cui-block--markdown-in-bold-p pos))))
                            (when (and q (/= (nth 2 q) (nth 3 q)))
                              (if include-separators
                                  (cons (nth 0 q) (1+ (nth 1 q)))
                              (cons (nth 2 q) (nth 3 q))))))
             (span-special (cui-block--at-special-p pos '(quote chat-prefix link latex bold) include-separators))
             (a (or span-quotes span-special))
             (b (and span-quotes span-special))
             (span (if (and a b)
                       (let ((da (- (cdr a) (car a)))
                             (db (- (cdr b) (car b))))
                         (if include-separators
                             (if (> da db) a b)
                           (if (< da db) a b)))
                     a)))
        ;; (print span)
        (cond
         ;; ---- Caller asked to keep the delimiters --------------------
         ;; Return the raw special span as-is, e.g. `**goto-char**'.
         (span (list (car span) (cdr span)))

         ;; ---- Default: strip the delimiters --------------------------
         (t
          ;; If a special span was found, narrow to it and clamp POS
          ;; inside; otherwise scan the whole accessible buffer.
          (when span
            (narrow-to-region (car span) (cdr span))
            (setq pos (max (point-min) (min pos (point-max)))))
          (cond
           ;; POS sits directly on a separator: nothing to mark.
           ((save-excursion
              (goto-char pos)
              (catch 'sep
                (dolist (s seps) (when (looking-at-p s) (throw 'sep t)))))
            nil)

           ;; POS is immediately after a `**' or `__' pair (i.e. the
           ;; opening delimiter just ended here): nothing to mark.
           ((and (> pos (point-min))
                 (save-excursion
                   (goto-char (1- pos))
                   (catch 'sep
                     (dolist (s '("\\*\\*" "__"))
                       (when (looking-at-p s) (throw 'sep t))))))
            nil)

           ;; ---- Separator-delimited scan ------------------------------
           (t
            (let* ((sep (mapconcat #'identity seps "\\|"))
                   ;; BEG = end of the nearest separator to the left.
                   (beg (save-excursion
                          (goto-char pos)
                          (when (re-search-backward sep (line-beginning-position) t) (match-end 0))))
                   ;; END = start of the nearest separator to the right.
                   (end (save-excursion
                          (goto-char pos)
                          (when (re-search-forward sep (line-end-position) t) (match-beginning 0)))))
              (cond
               ;; Delimited on both sides: that region is the word.
               ((and beg end (not (= beg end)))
                (list beg end))

               ;; ---- Character-class fallback --------------------------
               ;; No surrounding separators (e.g. inside `[text](url)'
               ;; after narrowing, or in plain `foo.bar'): use explicit
               ;; word characters so `.', `,', `[', `]', `(', `)' etc.
               ;; split the word, regardless of syntax table.
               (t
                (save-excursion
                  (goto-char pos)
                  (when (looking-at-p word-re)
                    (let ((b (progn (skip-chars-backward word-skip) (point)))
                          (e (progn (skip-chars-forward  word-skip) (point))))
                      (when (< b e) (list b e))))))))))))))))

(defun cui-block-mark-step-word-with-separators (pos _block-beg _block-end)
  "Call `cui-block-mark-step-word with POS and INCLUDE-SEPARATORS set to t."
  (cui-block-mark-step-word pos nil nil t))

(defun cui-block-mark-step-org-element (pos _block-beg _block-end)
  "Step 0: Org element, unless a markdown block is smaller.
Argument POS is position where to find."
  (let* ((reg (cui-block--markdown-block-p))
         (block-size (when reg (- (cdr reg) (car reg)))))
    (deactivate-mark)
    (goto-char pos)
    (message "an org element")
    (org-mark-element)
    (if (and block-size
             (> (- (region-end) (region-beginning)) block-size))
        nil
      (list (region-beginning) (region-end)))))

(defun cui-block-mark-step-markdown-content (_pos block-beg block-end)
  "Step 1: Markdown block content.
Argument BLOCK-BEG is CUI block beg.
Argument BLOCK-END is CUI block end."
  (message "a content of markdown block")
  (when-let* ((rng1 (cui-block--markdown-block-p block-beg block-end))
              (rng2 (cui-block--markdown-block-content-range
                     (car rng1) (cdr rng1))))
    (list (car rng2) (cdr rng2))))

(defun cui-block-mark-step-markdown-with-header (_pos block-beg block-end)
  "Step 2: Markdown block with header and footer.
Argument BLOCK-BEG is CUI block beg.
Argument BLOCK-END is CUI block end."
  (message "a markdown block")
  (let ((rng (cui-block--markdown-block-p block-beg block-end)))
    (when rng
      (list (car rng)
            (progn (goto-char (cdr rng)) (line-end-position))))))

(defun cui-block-mark-step-chat-message (_pos _block-beg _block-end)
  "Step 3: Chat message at point."
  (message "a chat message")
  (cui-block-mark-chat-message-at-point)
  (list (region-beginning) (region-end)))

(defun cui-block-mark-step-block-content (_pos _block-beg _block-end)
  "Step 4: Block content region."
  (message "a content of CUI block")
  (let ((reg (cui-block--contents-region)))
    (when reg (list (car reg) (cdr reg)))))

(defun cui-block-mark-step-whole-block (_pos block-beg block-end)
  "Step 5: Whole cui block.
Argument BLOCK-BEG is CUI block beg.
Argument BLOCK-END is CUI block end."
  (message "a CUI block full")
  (list block-beg block-end))


;; -=-= Interactive: mark-at-point - by-steps
;;
(defun cui-block--activate-region (beg end)
  "Deactivate mark, move point to BEG, and set mark at END.
Single place for the repeated mark/point triad.
Return nil."
  (deactivate-mark)
  (goto-char beg)
  (set-mark end))


(defun cui-block-mark-at-point-by-steps ()
  "Progressively mark a larger region in cui block at point.

The sequence of steps is controlled by `cui-block-mark-steps', an
ordered list of functions; each takes POS, BLOCK-BEG, BLOCK-END and
returns (BEG END).

When a region is already active, the org-element step (if first) is
skipped so marking starts from the next step.
Return (PREV-INDEX INDEX)."
  (interactive)
  (let ((pos (point))
        (expanded nil)
        (cur-size (if (use-region-p)
                      (- (region-end) (region-beginning))
                    0))
        (inx 0)
        (prev-inx 0)
        found-beg found-end
        step
        (steps cui-block-mark-steps))
    (save-mark-and-excursion
      (when-let* ((block-region (cui-block--region))
                  (block-beg (car block-region))
                  (block-end (cdr block-region))
                  (nsteps (length steps)))
        ;; Skip first step if we already mark something.
        (when (region-active-p) (setq inx 1))
        (while (and (< inx nsteps)
                    (not expanded))
          (setq step (nth inx steps))
          (setq inx (1+ inx))
          (deactivate-mark)
          (goto-char pos)
          (when-let* ((reg (funcall step pos block-beg block-end)) ; may return nil
                      (beg (car reg))
                      (end (cadr reg))
                      (new-size (- end beg)))
            (when (<= new-size cur-size)
              (setq prev-inx (1- inx)))
            (cui--debug "cui-block-mark-at-point-by-steps %s %s %s %s %s"
                        inx step reg new-size cur-size)
            (when (and beg end
                       (> new-size cur-size)
                       (> new-size (1+ cur-size)))
              (cui-block--activate-region beg end)
              (setq expanded t
                    cur-size new-size
                    found-beg beg
                    found-end end))))))
    (when expanded
      (cui-block--activate-region found-beg found-end))
    (list prev-inx inx)))

;; -=-= Interactive: mark-at-point - main

(defun cui-block-mark-at-point (&optional arg)
  "Decide what to mark based on current position.
`cui-block-mark-at-point-by-steps' mark word if regions is not active.
This function add logic to check current position of point if region is
 not active.
Should be called at cui block.
If universal argument ARG is non-nil, mark content of cui block."
  (interactive "P")
  (let ((element (cui-block-p)))
    (when element
      (if (region-active-p)
          (cui-block-mark-at-point-by-steps)
        ;; else
        (when-let* ((bregion (cui-block--region element))
                    (bbeg (car bregion))
                    (bend (cdr bregion))
                    (pos (point)))
          (if arg
              ;; - mark block header
              (when-let* ((reg (funcall #'cui-block-mark-step-block-content nil nil nil))
                          (beg (car reg))
                          (end (cadr reg)))
                (cui-block--activate-region beg end))
            ;; else - check position - at line begin
            (move-beginning-of-line 1)
            (cond
             ;; at cui block header
             ((looking-at cui-block--cui-block-begin-end-re)
              (cui-block--activate-region bbeg bend)
              (message "a CUI block"))
             ;; at message prefix
             ((looking-at cui-block--chat-prefixes-re)
              (cui-block-mark-chat-message-at-point)
              (message "a chat message"))
             ;; at markdown block header
             ((= (or (car (save-excursion (cui-block--markdown-block-p))) -1)
                 (line-beginning-position))
              (let* ((reg (funcall #'cui-block-mark-step-markdown-content nil nil nil))
                          (beg (car reg))
                          (end (cadr reg)))
                (cui-block--activate-region beg end)))
             (t
              (goto-char pos)
              (cui-block-mark-at-point-by-steps)))))))))


;; -=-= fn: set-block-parameter

(defun cui-block-set-block-parameter (parameter &optional value not-jump-back)
  "Set PARAMETER in ai or src block header.
Uses marker for original position.
Removes next word after PARAMETER if it doesn't start with ':'.
If VALUE is provided and NOT-JUMP-BACK is nil, restores cursor."
  (let ((element (or (cui-block-p)
                     (org-element-lineage
                      (save-match-data (org-element-context)) (list 'src-block) t))))
    (if element
        (let ((param-str (if (symbolp parameter) (symbol-name parameter) parameter))
              (orig-marker (copy-marker (point)))
              ;; Force case-insensitive.
              (case-fold-search t))
          (goto-char (org-element-property :begin element)) ; (goto-char (car (cui-block--region)))
          ;; (goto-char (car (cui-block--region)))
          ;; Find parameter or insert it if missing
          (if (search-forward param-str (line-end-position) t)
              ;; Remove next word if not starts with ":"
              (let ((p (point)))
                (skip-chars-forward " \t")
                (let ((wn (thing-at-point 'word)))
                  (unless (string-prefix-p ":" wn)
                    (delete-region p (+ p (1+ (length wn)))))
                  (goto-char p)))
            ;; else - not found
            (re-search-forward "_\\(src\\|ai\\)\\s-*\\(\\w+\\)?" (line-end-position) t)
            (insert " " param-str))

          ;; Insert value if provided
          (if value
              (progn
                (insert (format " %s" value))
                (backward-word))
            ;; else
            (insert " "))
          ;; Jump back if needed
          (when (and value (not not-jump-back))
            (goto-char orig-marker)))
      ;; else
      (message "Not cui block here."))))

;; -=-= fn: find named block (Not used)
(defun cui-find-named-block (name)
  "Find the CUI block named NAME in current buffer.
Like `org-babel-find-named-block'.
Return the line-beginning position of the block's `#+name:' line,
or nil if no such block exists.  NAME nil matches any name."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward
           (concat org-babel-src-name-regexp
                   (if name (regexp-quote name) ".*?")
                   "[ \t]*\n"
                   "[ \t]*#\\+begin_cui\\>")
           nil t)
      (line-beginning-position))))

;; -=-= Markers

(defun cui-block-element-by-marker (marker)
  "Get cui block at MARKER position at marker buffer.
Used in prompt engineering only: cui-prompt.el."
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (goto-char marker)
      (cui-block-p))))

(defun cui-block--get-content-end-marker (&optional element)
  "Return a marker for the :contents-end property of ELEMENT.
Used in `cui-call-block'"
  (when-let* ((el (or element (cui-block-p)))
              (contents-end-pos (org-element-property :contents-end el)))
    (copy-marker contents-end-pos)))

(defun cui-block-get-header-marker (&optional element)
  "Return marker for current cui block or begining of buffer.
Executes in non-`org-mode' as well.
Pointer between # an + characters if it is `org-mode', otherwisde get
 marker from begining of current buffer.
If optional argument ELEMENT is non-nil it is used as cui block."
  (let* ((el (or element
                 (when (derived-mode-p 'org-mode)
                   (cui-block-p)))))
    (save-excursion
      (if el
          (progn
            (goto-char (org-element-property :begin el))
            (forward-char)) ; between # an + characters
        ;; else - just begining of buffer
        (goto-char (point-min)))
      (point-marker))))

;; -=-= Result

(defun cui-block-insert-result-message (message header-marker)
  "Insert MESSAGE to #+RESULT of block in buffer of HEADER-MARKER.
To get header marker you may use (cui-block-get-header-marker (cui-block-p))."
  (with-current-buffer (marker-buffer header-marker)
    (save-excursion
      (goto-char header-marker)
      (cui-block-insert-result message))))
;; (cui-block-insert-result-message "as" (cui-block-get-header-marker (cui-block-p)))

(defun cui-block-insert-result (result &optional result-params hash _exec-time)
  "Modified `org-babel-insert-result' function.
Insert RESULT into the current buffer.
TODO: EXEC-TIME.
Optional argument RESULT-PARAMS not used.
Optional argument HASH not used."
  (cui--debug "cui-block-insert-result" result)
  (when (stringp result)
    (setq result (substring-no-properties result)))
  (save-excursion
    (let* ((visible-beg (point-min-marker))
           (visible-end (copy-marker (point-max) t))
           (existing-result (cui-block-where-is-result t nil hash))
           ;; When results exist outside of the current visible
           ;; region of the buffer, be sure to widen buffer to
           ;; update them.
           (outside-scope (and existing-result
                               (buffer-narrowed-p)
                               (or (> visible-beg existing-result)
                                   (<= visible-end existing-result))))
           beg end
           ;; indent
           )
      (when outside-scope (widen)) ;; ! WIDDEN
      (goto-char existing-result) ;; must be true
      ;; (setq indent (current-indentation))
      (forward-line 1)
      (setq beg (point))
      (cond
       ((member "replace" result-params)
        (delete-region (point) (org-babel-result-end)))
       ((member "append" result-params)
        (goto-char (org-babel-result-end))
        (setq beg (point-marker))))
      (goto-char beg) (insert result "\n")
      (setq end (copy-marker (point) t))
      (org-babel-examplify-region beg end "")
      ;; finally
      (when outside-scope (narrow-to-region visible-beg visible-end)))) ;; ! NARROW
  t)

(defun cui-block-where-is-result (&optional insert _info hash)
  "Find a result block strictly related to CURRENT src block.
Modified `org-babel-where-is-src-block-result' function.
If Optional argument INSERT is non-nil just enshure that result field
 exist.
For _INFO HASH check `org-babel-where-is-src-block-result' function."
  (cui--debug "cui-block-where-is-result %s %s" insert hash)
  (let ((context (cui-block-p)))
    (catch :found
      (org-with-wide-buffer
       (let* ((name (org-element-property :name context))
              (named-results (and name (org-babel-find-named-result name))))
         (goto-char (or named-results (org-element-property :end context)))
         ;; Named result: Use as before.
         (cond
          (named-results
           (when (org-babel--clear-results-maybe hash)
             (org-babel--insert-results-keyword name hash))
           (throw :found (point)))
          ;; If named but no result, fall-through.
          (name)
          ;; Anonymous result: Check only immediately after block.
          ((let* ((after-src (org-element-property :end context))
                  (empty-result-re (concat org-babel-result-regexp "$"))
                  (case-fold-search t))
             ;; Step 1: Skip whitespace directly after src block.
             (goto-char after-src)
             (skip-chars-forward " \t\n")
             ;; Step 2: Check if current point is a result keyword.
             (when (looking-at empty-result-re)
               (forward-line 0) ;; Move to beginning of line.
               (when (org-babel--clear-results-maybe hash)
                 (org-babel--insert-results-keyword nil hash))
               (throw :found (point)))))
          ;; No result found in correct scope.
          ))
       ;; Insert a new result keyword if requested and none present.
      (when insert
        (save-excursion
          (goto-char (min (org-element-property :end context) (point-max)))
          (skip-chars-backward " \t\n")
          (forward-line)
          (unless (bolp) (insert "\n"))
          (insert "\n")
          (org-babel--insert-results-keyword
           (org-element-property :name context) hash)
          (point)))))))


(defun cui-block-remove-result (&optional header-marker info keep-keyword)
  "Remove the result of the current CUI block.
When HEADER-MARKER is non-nil, remove the result of the block it points
 into (see `cui-block-insert-result-message'); otherwise use the current
 buffer (INFO is passed to `cui-block-where-is-result' to locate the
 result).
When KEEP-KEYWORD is non-nil, keep the #+RESULT keyword and just remove
 the rest of the result."
  (interactive)
  (with-current-buffer (or (and header-marker (marker-buffer header-marker))
                           (current-buffer))
    (let ((location (or header-marker
                       (cui-block-where-is-result nil info)))
          (case-fold-search t))
      (when location
        (save-excursion
          (goto-char location)
          (when (looking-at org-babel-result-regexp)
            (delete-region
             (if keep-keyword (line-beginning-position 2)
               (save-excursion
                 (skip-chars-backward " \r\t\n")
                 (line-beginning-position 2)))
             (progn (forward-line) (org-babel-result-end)))))))))


;; -=-= Fontify: help functions
(defun cui-block--fontify-markdown-subblocks (start end)
  "Fontify ```language ... ``` fenced mardown code blocks.
Support markdown blocks with and without language specified.
We search for begining of block, then for end of block, then fontify
 with `org-src-font-lock-fontify-block'.
Argument START and END are limits for searching."
  ;; (print (list "cui-block--fontify-markdown-subblocks" start end))
  (goto-char start)
  (let ((case-fold-search t))
    (while (and (< (point) end)
                (re-search-forward cui-block--markdown-beg-end-re end t))
      (let ((lang (match-string 1))
            (block-begin (match-end 0))
            (block-begin-begin (match-beginning 0)))
        ;; no ``` at the same line
        (when (re-search-forward cui-block--markdown-end-re end t)
          (let ((block-end (match-beginning 0))
                (block-end-end (match-end 0)))
            ;; - fontify begin and end of markdown block
            (remove-text-properties block-begin-begin block-begin
                                    (list 'face '(org-block)))
            (remove-text-properties block-end block-end-end
                                    (list 'face '(org-block)))
            (add-text-properties
             block-begin-begin block-begin
             '(face org-block-begin-line))
            (add-text-properties
             block-end block-end-end
             '(face org-block-end-line))

            (remove-text-properties block-begin block-end '(face nil org-emphasis))

            ;; Add Org faces.
            (let ((src-face (nth 1 (assoc-string lang org-src-block-faces t))))
              (when (or (facep src-face) (listp src-face))
                (font-lock-append-text-property block-begin block-end 'face src-face))
              (font-lock-append-text-property block-begin block-end 'face 'org-block))

            (when (and lang
                       (not (string-match-p "```" lang))
                       (fboundp (org-src-get-lang-mode lang))) ; for org-src-font-lock-fontify-block
              ;; - fontify code inside markdown block
              ;; Fix for `org-src-font-lock-fontify-block' it should call `org-src-preserve-indentation-p' with mode,
              ;;  to not call `org-element-at-point'.
              ;; Debugger entered--Lisp error: (error "Invalid search bound (wrong side of point)")
              ;;   re-search-forward()
              ;;   org-element-paragraph-parser()
              ;;   #f(compiled-function ()
              ;;   org-element--parse-to()
              ;;   org-element-at-point()
              ;;   org-src-preserve-indentation-p()
              ;;   org-src-font-lock-fontify-block(#("elisp")
              ;;   cui-block--fontify-markdown-subblocks()
              ;;   cui-block--font-lock-fontify-markdown-blocks()
              (cl-letf (((symbol-function 'org-src-preserve-indentation-p)
                         (lambda (&rest _args) t)))
                (org-src-font-lock-fontify-block lang block-begin block-end))
              ;; - text property
              (put-text-property block-begin block-end
                                 'cui-markdown-block t)
              t)))))))


(defun cui-block--fontify-org-tables (start end)
  "Set face for lines like Org tables.
For current buffer in position between START and END.
Executed in `font-lock-defaults' chain."
  (let (mbeg)
    (goto-char start) ; in case
    (while (re-search-forward "^[\s-]*|" end t)
      (setq mbeg (match-beginning 0)) ; (prop-match-beginning match))
      (save-match-data
        (unless (cui-block--at-special-p mbeg '(quote chat-prefix-line))
          (goto-char mbeg)
          (end-of-line)
          (remove-text-properties mbeg (point)
                                  (list 'face))
          (put-text-property mbeg (point)
                             'face 'org-table)
          t)))))

(defun cui-block--fontify-markdown-pagesep (start end)
  "Set face and overlay to make page separators more visible, allowing editing.
For current buffer in position between START and END.
Uses a regex capture group to isolate and count ONLY the hyphens efficiently."
  (goto-char start)
  ;; Match lines with optional spaces, 1 or more hyphens (Group 1), and optional spaces
  (while (re-search-forward "^[\s\t]*\\(-\\{1,\\}\\)[\s\t]*$" end t)
    (let* ((match-beg (match-beginning 0))
           (lend (match-end 0))
           ;; Calculate length using ONLY the captured hyphen group (Group 1)
           (hyphen-count (- (match-end 1) (match-beginning 1))))

      ;; 3. CLEANUP: Always clear overlays from the ENTIRE match area first.
      (remove-overlays match-beg lend 'identity 'cui-markdown-pagesep)

      ;; 4. CREATION: Only render the styling if there are 3 or more HYPHENS
      (when (>= hyphen-count 3)
        (let* ((lstart (1- lend)) ; Overlay only goes on the very last character slot
               (ov (make-overlay lstart lend))
               ;; Get just the last character to anchor the display replacement
               (last-char (buffer-substring-no-properties lstart lend))
               ;; Ensure padding matches fill-column minus just the hyphen count
               (padding-len (max 0 (- fill-column hyphen-count)))
               (date-text (propertize (make-string padding-len ?\s)
                                      'face 'cui-block-quote
                                      'read-only t
                                      'intangible t
                                      'cursor-intangible t)))

          (overlay-put ov 'identity 'cui-markdown-pagesep)
          (overlay-put ov 'priority 100)
          ;; Concatenate the last character, the exact computed spaces, and the date.
          (overlay-put ov 'display (concat last-char date-text))))))
  (goto-char end))

(defun cui-block--fontify-markdown-headers (start end)
  "Fontify started with # character headers.
Argument START END are block begin and end, used as limits here."
  (goto-char start)

  (while (re-search-forward cui-block--markdown-header-re end t)
    ;; (print (point))

    (let ((b1 (match-beginning 1))
          (e1 (match-end 1))
          (b2 (match-beginning 2))
          (e2 (match-end 2))
          (b3 (match-beginning 3))
          (e3 (match-end 3))
          (hash-chars-length (1- (length (match-string 1)))))
      (let ((color (if (< hash-chars-length (length cui-block-m-header-colors)) ; 4
                       (nth hash-chars-length cui-block-m-header-colors)
                     ;; else
                     'cui-block-m-header4)))
        (remove-text-properties b3 e3
                                  (list 'face 'org-block nil '(org-block)))
        ;; Group 1: the first '#' chars
        (put-text-property b1 e1 'face color)
        ;; Group 2: 1) a) - numeration
        (when (and b2 e2)
          (put-text-property b2 e2 'face color))

        (when (and b3 e3)
          (remove-text-properties b3 e3
                                  (list '(org-block) 'org-block)))
        ;; ;; fontify bold more
        ;; (goto-char b3)

        ;; (when (re-search-forward (re-search-forward "\\*\\{1,3\\}\\(\\w[^*\n]+\\)\\*\\{1,3\\}" end t) end t)
          ;;   (put-text-property (match-beginning 1) (match-end 1)
          ;;                      'face (nth (1- i) colors))
          ;;   ;; (print (list "cyes" (match-string 1)))
          ;;   )
          ;; )
          ;; (put-text-property b1 e1
          ;;                    'face 'outline-2)
          ;; ;; Group 2: the header text
          ;; (put-text-property b2 e2
          ;;                    'face 'outline-1)
          ;; )
          )))
  (goto-char end))


(defun cui-block--fontify-markdown-single-quotes-and-formatting (start end)
  "Fontify markdown features between START and END.
- Bold markers (*, ** and ***).
- Headers: '#' and header text.
Org vs Markdown -
- Markdown - formatting only applies to contiguous spans of text
 with the markers on the same line.
- Org - may be split with new line.
We dont support Org-like split.  LLMs commonly think that Org dont
support splitting."
  (let (b1 e1 b2 e2)
    (goto-char start)
    ;; 1. *Bold*
    ;; old:  "\\*\\{1,3\\}\\([^*\n]+\\)\\*\\{1,3\\}" end t)
    (while (re-search-forward "\\(\\*\\{1,3\\}\\)\\([^*\n]+?\\)\\1" end t)
      (setq b1 (match-beginning 0))
      (setq e1 (match-end 0))
      (setq b2 (match-beginning 2)) ;; Group 2 is now the text inside the asterisks
      (setq e2 (match-end 2))

      (unless (cui-block--at-special-p b2 '(quote table chat-prefix link))
        ;; Clean up old properties
        (remove-text-properties b1 e1 '(face nil org-emphasis))
        (put-text-property b1 e1 'face (list :inherit '(org-block)))

        ;; Apply bolding safely without throwing off the cursor position
        (goto-char b1)
        (beginning-of-line)
        (if (looking-at cui-block--markdown-header-re)
            (put-text-property b2 e2 'face 'bold)
          ;; else
          (add-text-properties b2 e2 (list 'face (list :inherit '(bold org-block))))))

      (goto-char e1))

    ;; 2. `quote` RosyBrown1
    (goto-char start)
    (while (re-search-forward "`[^`]" end t) ; lines not started with *
      (goto-char (match-beginning 0))
      (if (re-search-forward "`\\([^`]+\\)`" (line-end-position) t)
          ;; (if (re-search-forward "`\\(\\([^`]+\\|\\)\\)`" (line-end-position) t)
          (progn
            (setq e1 (match-end 0))
            (setq b2 (match-beginning 1))
            (setq e2 (match-end 1))
            (unless (cui-block--at-special-p b2 '(quote chat-prefix link))

              ;; Only fontify the marker, not surrounding text
              (put-text-property b2 e2
                                 'face 'cui-block-quote)) ; org-clock-overlay org-agenda-restriction-lock
            (goto-char e1))
        ;; else
        (forward-line)))
    (goto-char end))) ;; Return t if performed work.

(defun cui-block--fontify-me-ai-chat-prefixes (lim-beg lim-end)
  "Fontify chat message prefixes like [ME:] with face.
Argument LIM-BEG cui block begining.
Argument LIM-END cui block ending."
  (let (sbeg send)
    (goto-char lim-beg)
    (prog1 (while (re-search-forward cui-block--chat-prefixes-re lim-end t)
             (setq sbeg (match-beginning 0))
             (setq send (match-end 0))
             ;; (unless (cui-block--at-special-p send)
             (put-text-property sbeg send 'face 'cui-chat-role)) ; 'cui-block--me-ai-chat-prefixes-font-face
      (goto-char lim-end))))

(defun cui-block--fontify-latex-blocks (lim-beg lim-end)
  "Fontify LaTeX math blocks.
We search for \\[...\\] multiline \\(...\\) from LIM-BEG to LIM-END."
  (let (sbeg send)
    (goto-char lim-beg)
    ;; Multiline \\[ ... \\]
    (while (re-search-forward "^[\s-]*\\\\\\[\\(.\\|\n\\)*?\\\\\\]" lim-end t)
      ;; Mybe we should use two separate regexs?: "^[ \t]*\\\\\\[[ \t]*$" and "^[ \t]*\\\\\\][ \t]*$"
      (setq sbeg (match-beginning 0))
      (setq send (match-end 0))

      (unless (or (cui-block--at-special-p send '(quote link chat-prefix)) ; multiline block with language
                  (cui-block--markdown-in-quotes-p send)) ; line
        (org-src-font-lock-fontify-block "latex" sbeg send))
      (goto-char send))
    ;; Inline \\( ... \\) - at one line
    (goto-char lim-beg)
    (while (re-search-forward "[^\\(]\\\\\(.*\\\\\)[^\\)]" lim-end t)
      (setq sbeg (match-beginning 0))
      (setq send (match-end 0))
      (unless (or (cui-block--at-special-p send '(quote link chat-prefix))
                  (cui-block--markdown-in-quotes-p send)) ; line
        (org-src-font-lock-fontify-block "latex" sbeg send))
      (goto-char send))
    (goto-char lim-end)))

;; -=-= Fontify: main
(defun cui-block--font-lock-fontify-markdown-and-org (limit)
  "Fontify markdown elements in cui blocks, up to LIMIT.
Elements: chat prefix, table, headers, quotes, LaTeX.
This is special fontify function, that return t when match found.
We insert advice right after `org-fontify-meta-lines-and-blocks-1' witch
called as a part of Org Font Lock mode configuration of keywords (in
`org-set-font-lock-defaults' and corresponding font-lock highlighting
rules in `font-lock-defaults' variable.
TODO: fontify if there is only end of cui block on page."
  (let ((case-fold-search t)
        beg end)
    ;; 1) Find cui block beg end.
    (while (and (< (point) limit)
                (re-search-forward cui-block--cui-block-begin-re limit t))
      (setq beg (match-end 0))
      (if (re-search-forward cui-block--cui-block-end-re limit t)
          (setq end (match-beginning 0))
        ;; else - end of block not found, apply block to the limit
        (setq end limit))
      ;; - apply fontification
      ;; As a general rule, we apply the element (container) faces
      ;; first and then prepend the object faces on top.
      (save-match-data
        ;; 2) fontify elements.
        ;; [AI]: [ME]:
        (cui-block--fontify-me-ai-chat-prefixes beg end)
        ;; table
        (when cui-block-fontify-org-tables-flag
          (cui-block--fontify-org-tables beg end))
        ;; headers and *bold*
        (when cui-block-fontify-markdown-headers-and-formatting-flag
          ;; Headers should be after bold formatting, because we
          ;; remove org-block from bold text on header and for bold
          ;; don't place org-block if on header
          (cui-block--fontify-markdown-headers beg end)
          (cui-block--fontify-markdown-single-quotes-and-formatting beg end))
        ;; LaTeX startin with [ or (
        (when cui-block-fontify-latex-flag
          (cui-block--fontify-latex-blocks beg end))
        ;; "---"
        (when cui-block-fontify-pagesep-flag
          (cui-block--fontify-markdown-pagesep beg end)))
      (goto-char end))
    ;; required by font lock mode:
    (goto-char limit))) ; return t

(defun cui-block--font-lock-fontify-markdown-blocks (limit)
  "Fontify markdown subblocks in cui blocks, up to LIMIT.
Used as separate function with `cui-block--font-lock-fontify-markdown-and-org'
for applying after others to replace smaller elements.
It firstly find CUI block begin and end and then ............
TODO: fontify if there is only end of cui block on page."
  ;; (print (list "cui-block--font-lock-fontify-markdown-and-org" (point) limit))
  (let ((case-fold-search t)
        beg end)
    (while (and (< (point) limit)
                (re-search-forward cui-block--cui-block-begin-re limit t))
      (setq beg (match-end 0))
      (if (re-search-forward cui-block--cui-block-end-re limit t)
          (setq end (match-beginning 0))
        ;; else - end of block not found, apply block to the limit
        (setq end limit))
      ;; - apply fontification
      ;; As a general rule, we apply the element (container) faces
      ;; first and then prepend the object faces on top.
      (save-match-data
        ;; ```block
        (when cui-block-fontify-markdown-flag
          (cui-block--fontify-markdown-subblocks beg end)))
      (goto-char end))
    ;; required by font lock mode:
    (goto-char limit))) ; return t


;; -=-= Fill-region, paragraph

;; (defun cui-block-fill-predicate-to-nobreak-lines ()
;;   nil)
(defun cui-block-fill-predicate-to-nobreak-lines ()
  "Return non-nil if line filling should not break at current point.
Used to set `fill-nobreak-predicate' as value.

Executes in non-`org-mode' as well.

Protects quote lines, table rows, and inline `*...*' / `**...**' spans."
  ;; (print (list "cui here" (point)))
  (save-match-data
    (let ((pos (point)))
      (or
       ;; Quote lines and table rows on the current line
       (save-excursion
         (goto-char pos)

         (forward-line 0)
         (or (looking-at "^> ")
             (looking-at "^[ \t]*\\(?:|\\|\\+[-+]+\\)")))
       ;; quoted
       (save-excursion
         (cui-block--markdown-in-quotes-p pos))
       ;; Inline **...** or *...* span containing POS on the current line
       (let ((res (cui-block--markdown-in-bold-p (point))))
         (and res (/= (car res) (point)))) ; required for  `fill-nobreak-predicate' for correctly working
       ))))

;; (defun cui-block--apply-to-region-lines (func start end &rest args)
;;   "Apply FUNC to each non-empty line in START..END with ARGS.
;; START and END are buffer positions or markers.  Calls FUNC as
;; \(FUNC line-start line-end . ARGS) for each line.  Returns a marker
;; at the adjusted END position."
;;   ;; - cui-block-fill-region calls cui-block--apply-to-region-lines for region with  #'fill-region-as-paragraph
;;   ;; - set fill-nobreak-predicate (fill-nobreak-p, fill-move-to-break-point) to  #'cui-block-fill-predicate-to-nobreak-lines
;;   ;; - for each line calls #'fill-region-as-paragraph
;;   ;; - calls fill-region-as-paragraph-default
;;   ;; - fill-move-to-break-point -> fill-nobreak-p
;;   ;; to test: (cui-block-fill-region (line-beginning-position) (line-end-position))
;;   (cui--debug "cui-block--apply-to-region-lines %s %s %s %s" func start end args)
;;   (let ((end-marker (copy-marker end))
;;         (fill-nobreak-predicate (cons #'cui-block-fill-predicate-to-nobreak-lines
;;                                       fill-nobreak-predicate)))
;;     (save-excursion
;;       (goto-char start)
;;       (while (< (point) (marker-position end-marker))
;;         (let ((line-start (line-beginning-position))
;;               (line-end (line-end-position)))
;;           (if (< line-start line-end)
;;               (progn
;;                 (apply func line-start line-end args)
;;                 ;; Ensure point advances past the current line even if FUNC
;;                 ;; leaves point earlier on the same line.
;;                 (when (<= (point) line-end)
;;                   (forward-line 1)))
;;             (forward-line 1)))))
;;     end-marker))

;; (defun cui-block--apply-to-region-lines (func start end &rest args)
;;   "Apply FUNC to each non-empty line in START..END with ARGS.
;; Calls FUNC as (FUNC line-start line-end . ARGS) per line, walking
;; bottom to top so edits by FUNC do not disturb the lines above.
;; START and END may be a current buffer positions or markers.
;; If END at begining of line we skip it. We process line at which START
;;  located.
;; Executes in non-`org-mode' as well.
;; Returns a marker at the adjusted END position."
;;   (cui--debug "cui-block--apply-to-region-lines %s %s %s %s" func start end args)
;;   (let ((end-marker (copy-marker end))
;;         (fill-nobreak-predicate (cons #'cui-block-fill-predicate-to-nobreak-lines
;;                                       fill-nobreak-predicate))
;;         (start-pos (if (markerp start) (marker-position start) start)))
;;     (save-excursion
;;       (goto-char end-marker)
;;       (when (> start-pos (save-excursion (goto-char end-marker) (line-beginning-position)))
;;         (forward-line -1))
;;       (while (>= (point) start-pos)
;;         (let ((line-end (line-end-position))
;;               (line-start (line-beginning-position)))

;;           (when (< line-start line-end)
;;             (apply func line-start line-end args)
;;             (goto-char line-start))
;;           (forward-line -1))))
;;     end-marker))

;; (defun cui-block--apply-to-region-lines (func start end &rest args)
;;   "Apply FUNC to each non-empty line in START..END with ARGS.
;; Calls FUNC as (FUNC line-start line-end . ARGS) per line, walking
;; bottom to top so edits by FUNC do not disturb the lines above.
;; START and END may be a current buffer positions or markers.
;; If END at begining of line we skip it. We process line at which START
;;  located.
;; Executes in non-`org-mode' as well.
;; Returns a marker at the adjusted END position."
;;   (cui--debug "cui-block--apply-to-region-lines %s %s %s %s" func start end args)
;;   (let ((end-marker (copy-marker end))
;;         (fill-nobreak-predicate (cons #'cui-block-fill-predicate-to-nobreak-lines
;;                                       fill-nobreak-predicate))
;;         (start-pos (if (markerp start) (marker-position start) start)))
;;     (save-excursion
;;       (goto-char end-marker)
;;       (when (> start-pos (line-beginning-position))
;;         (forward-line -1))
;;       ;; Process lines bottom-to-top, but never loop above the line that
;;       ;; contains START, and never spin when `forward-line -1' is a no-op
;;       ;; at `point-min'.
;;       (let ((start-bol (save-excursion
;;                              (goto-char start-pos)
;;                              (line-beginning-position))))
;;         (while (and (/= (point) (point-min))
;;                     (>= (point) start-bol)
;;                     (>= (point) fist-line-beg))
;;           (let ((line-end   (line-end-position))
;;                 (line-start (line-beginning-position)))
;;             (when (< line-start line-end)
;;               (apply func line-start line-end args))
;;             ;; FUNC may move point; restore it, then step up one line.
;;             (goto-char line-start)
;;             (forward-line -1)))))
;;     end-marker))

(defun cui-block--apply-to-region-lines (func start end &rest args)
  "Apply FUNC to each non-empty line in START..END with ARGS.
Calls FUNC as (FUNC line-start line-end . ARGS) per line, walking
bottom to top so edits by FUNC do not disturb the lines above.
START and END may be a current buffer positions or markers.
If END at begining of line we skip it.  We process line at which START
 located.
Executes in non-`org-mode' as well.
Returns a marker at the adjusted END position."
  (cui--debug "cui-block--apply-to-region-lines %s %s %s %s" func start end args)
  (let ((end-marker (copy-marker end))
        (fill-nobreak-predicate (cons #'cui-block-fill-predicate-to-nobreak-lines
                                      fill-nobreak-predicate))
        (start-pos (if (markerp start) (marker-position start) start)))
    (save-excursion
      (goto-char end-marker)
      (when (> start-pos (line-beginning-position))
        (forward-line -1))
      (let ((start-bol (save-excursion (goto-char start-pos)
                                       (line-beginning-position)))
            (done nil))
        (while (and (not done) (>= (point) start-bol))
          (let ((line-start (line-beginning-position))
                (line-end   (line-end-position)))
            (when (< line-start line-end)
              (apply func line-start line-end args))
            (goto-char line-start)
            (if (= (point) start-bol)
                (setq done t)          ; processed the start line → stop
              (forward-line -1))))))
    end-marker))


;; (defun cui-block-fill-region (beg end &optional justify)
;;   "Fill region line by line for not streaming.
;; Ignore markdown blocks, quoted lines and tables.
;; Used for not streaming one time insertion of response.
;; BEG END and JUSTIFY have same as in `fill-region-as-paragraph'.
;; TODO: use `forward-paragraph' instead of `forward-line'.
;; Return t if text was changed, nil otherwise."
;;   (cui--debug "cui-block-fill-region N1 %s %s %s" beg end justify)
;;   (when (/= beg end)
;;     (let ((modified-flag (buffer-chars-modified-tick))
;;           (end-marker (copy-marker end))
;;           (gaps (cui-block--markdown-between-block-regions beg end)))
;;       (save-excursion
;;         (dolist (gap gaps)
;;           (let ((gap-beg (car gap))
;;                 (gap-end (cdr gap)))
;;             (when (< gap-beg gap-end)
;;               (cui-block--apply-to-region-lines
;;                #'fill-region-as-paragraph
;;                gap-beg
;;                (min gap-end (marker-position end-marker))
;;                justify)))))
;;       (set-marker end-marker nil)
;;       (/= (buffer-chars-modified-tick) modified-flag))))

(defun cui-block-fill-region (beg end &optional justify)
  "Fill region line by line for not streaming.
Ignore markdown blocks, quoted lines and tables.
Used for not streaming one time insertion of response.
BEG END and JUSTIFY have same as in `fill-region-as-paragraph'.
TODO: use `forward-paragraph' instead of `forward-line'.
Return t if text was changed, nil otherwise."
  (cui--debug "cui-block-fill-region N1 %s %s %s" beg end justify)
  (when (/= beg end)
    (let ((modified-flag (buffer-chars-modified-tick))
          (end-marker (copy-marker end))
          (gaps (cui-block--markdown-between-block-regions beg end)))
      ;; Process gaps bottom to top so fills in a lower gap cannot
      ;; shift the bounds of a higher one.
      (dolist (gap (reverse gaps))
        (let ((gap-beg (car gap))
              (gap-end (cdr gap)))
          (when (< gap-beg gap-end)
            (cui-block--apply-to-region-lines
             #'fill-region-as-paragraph
             gap-beg
             (min gap-end (marker-position end-marker))
             justify))))
      (set-marker end-marker nil)
      (/= (buffer-chars-modified-tick) modified-flag))))

(defun cui-block-fill-insert (&optional pos stream)
  "Fill cui block for not streaming and for streaming.
Uses current position in current buffer as the end.
Full line by line.
Ignore markdown blocks, quoted text and Org tables.
If STREAM is non-nil this function called after insertion of a chink of
 text, use current cursor position and fill current line.
If STREAM is nil, then region from POS to current position is filled.
POS is position before insertion."
  (interactive)
  ;; (setq _pos _pos) ; for melpazoid
  (cui--debug "cui-block-fill-insert %s %s" (point) pos stream (region-active-p))
  (save-excursion
    (if stream
        ;; if at current line ``` or we are at begining of markdown block in cui block.
        (let ((case-fold-search t) ; if nil
              (end (point)))
          (unless
              ;; not markdown blocks
              (or (with-syntax-table org-mode-transpose-word-syntax-table
                    ;; backward for cui block
                    (when (re-search-backward cui-block--cui-block-begin-re nil t)
                      (goto-char end)
                      ;; backward for markdown block "begin". Same logic as in finction `cui-block-tags--is-special'
                      (when (re-search-backward cui-block--markdown-begin-re (match-end 0) t)
                        (goto-char end)
                        ;; backward for markdown block "end" after "begin"
                        (not (re-search-backward cui-block--markdown-end-re nil t)))))
                  ;; not quotes and not tables
                  (progn (goto-char end)
                         (beginning-of-line)
                         (or (looking-at "^> ") ; from `cui-block-fill-region-as-paragraph'
                             (looking-at "^[ \t]*\\(|\\|\\+-[-+]\\).*")))) ; skip tables
            (goto-char end)
            (fill-region-as-paragraph (line-beginning-position) (line-end-position)
                                      nil
                                      stream ; nosqueeze - dont remove space " " for stream
                                      )))
      ;; else not stream, single response.
      (let ((end (or pos (line-beginning-position))))
        (cui-block-fill-region end (point))))))

;; -=-= Fill-region, paragraph - interactive

(defun cui-block-fill-paragraph (&optional justify region)
  "Fill every line as paragraph in the current cui block.
Interacive function for cui block, like `org-fill-paragraph', that fill
 message or whole block.
Optional arguments:
- JUSTIFY is parameter of `fill-paragraph'.
- if REGION is non-nil and Transient Mark mode is enabled and the mark
 is active, fill each of the elements in the active region.
- if REGION is nil fill the current element or current line.
Return t paragraph was filled-changed."
  (interactive (progn
                 (barf-if-buffer-read-only)
                 (list (when current-prefix-arg 'full)
                       (and (region-active-p)
                            (not (= (region-beginning) (region-end)))))))
  ;; inspired by `org-fill-element'
  (cui--debug "cui-block-fill-paragraph N1 %s %s %s %s" justify region (point) (current-buffer) (region-active-p))

  (with-syntax-table org-mode-transpose-word-syntax-table
    ;; Determine the boundaries of the content
    (when-let* ((element (cui-block-p))
                (reg (cui-block--contents-region element))
                (beg (car reg))
                (end (cdr reg)))

      (unless (= beg end)
        (cui--debug "cui-block-fill-paragraph N11 %s %s %s %s" region (region-active-p))
        (when-let* ((reg
                     (cond
                      ;; region
                      (region
                       (cui--debug "cui-block-fill-paragraph N12 %s %s %s %s" region (region-active-p))
                       (let ((rbeg (region-beginning))
                             (rend (region-end)))
                         (cui--debug "cui-block-fill-paragraph N13 %s %s %s %s" rbeg rend beg end)
                         (cons rbeg rend)))
                      ;; at header
                      ((save-excursion
                         (move-beginning-of-line 1)
                         (looking-at cui-block--cui-block-begin-end-re))
                       (when (called-interactively-p 'any)
                         (message "Block content"))
                       (cons beg end))
                      ;; at message
                      ((save-excursion
                         (move-beginning-of-line 1)
                         (looking-at cui-block--chat-prefixes-re))
                       (when (called-interactively-p 'any)
                         (message "Chat message"))
                       (car (cui-block--find-region-with-position (cui-block--chat-role-regions) (point))))
                      (t (cons (line-beginning-position) (line-end-position)))))
                    (beg (car reg))
                    (end (cdr reg)))
          (cui--debug "cui-block-fill-paragraph N2 %s" beg end)
          (cui-block-fill-region beg end)) ; return t if changed
        ))))

;;;; provide
(provide 'cui-block)
;;; cui-block.el ends here
