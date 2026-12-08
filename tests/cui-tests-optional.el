;;; cui-tests-optional.el --- Tests. -*- lexical-binding: t; -*-

;; Copyright (c) 2025 github.com/Anoncheg1,codeberg.org/Anoncheg
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Author: github.com/Anoncheg1,codeberg.org/Anoncheg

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

;; Licensed under the GNU Affero General Public License, version 3 (AGPLv3)
;; <https://www.gnu.org/licenses/agpl-3.0.en.html>

;;; Commentary:
;;

(require 'ert)
(require 'cui-optional)
(defvar ert-enabled nil)
;; (eval-buffer)
;; (ert t)
;;

;;; Code:

;; -=-= Help function
(defmacro cui-tests-optional--with-special-context (&rest body)
  `(with-temp-buffer
     (org-mode)
     (transient-mark-mode)
     (prog1
         (let ((cui-restapi-con-token '(:openai "test-token-openai")))
           (insert "#+begin_ai\n")
           (let ((p1 (point)))
             (insert "\n#+end_ai")
             (goto-char p1)
             ,@body))
      (set-buffer-modified-p nil))))


;; -=-= For `cui-optional-remove-distant-empty-lines'

(ert-deftest cui-tests-optional--remove-distant-empty-lines1 ()
  (should
   (string-equal "line 1\n\nline 2\nline 3\nline 4\nline 5\n\nline 6\n"
               (let ((string "line 1\n\n\nline 2\n\n\nline 3\n\nline 4\nline 5\n\nline 6\n"))
                 (with-temp-buffer
                   ;; Set up initial buffer content
                   (insert string)
                   (cui-optional-remove-distant-empty-lines (point-min))
                   (buffer-substring-no-properties                           (point-min)
                                                                             (point-max)))))))

(ert-deftest cui-tests-optional--remove-distant-empty-lines2 ()
  (should
   (string-equal "line 1\n\nline 2\nline 3\nline 4\nline 5.\n[ME]:line 6\n"
               (with-temp-buffer
                 ;; Set up initial buffer content
                 (insert "line 1\n\nline 2\n\nline 3\n\n\n\nline 4\n\nline 5.\n[ME]:line 6\n")
                 (cui-optional-remove-distant-empty-lines (point-min))
                 (buffer-substring-no-properties                           (point-min)
                                                                           (point-max))))))

;; -=-= For `cui-optional-remove-headers-hook-function'
(ert-deftest cui-tests-optional--remove-headers-hook-function ()
  (with-temp-buffer
    (let (
          (cui-debug-buffer nil)
          p1
          p2
          res)
      (insert "** Something Importent1\n")
      (insert "#+begin_ai\n")
      (setq p1 (point))
      (insert "** not important **\n")
      (insert "#+end_ai\n")
      (setq p2 (point))
      (insert "** Something Importent2\n")
      (goto-char p2)
      (cui-optional-remove-headers-hook-function 'end "" p1 nil)
      (setq res (string-split (buffer-substring-no-properties (point-min) (point-max)) "\n"))
      (should
       (string-equal
        (nth 0 res) "** Something Importent1"))
      (should
       (string-equal
        (nth 1 res) "#+begin_ai"))
      (should
       (string-equal
        (nth 2 res) " ** not important **"))
      (should
       (string-equal
        (nth 3 res) "#+end_ai"))
      (should
       (string-equal
        (nth 4 res) "** Something Importent2")))))


;; -=-= For `cui-optional-markdown-cycle'

(ert-deftest cui-tests-optional--markdown-cycle ()
  (cui-tests-optional--with-special-context
   (cui-optional-markdown-folding-activation) ; folding activation
   (add-hook 'org-tab-first-hook #'cui-optional-markdown-cycle) ; For TAB key on "# headers"
   (advice-add 'org-shifttab :around #'cui-optional-markdown-folding-shifttab-advice)
   (let ((p (point)))
     (insert "# test header")
     (insert "\nsdasd\nasd\n[ai]:\n")
     ;; (buffer-substring-no-properties (line-beginning-position) (line-end-position))
     ;; - Fold
     (goto-char p)
     (org-cycle)
     (goto-char p)
     (should-not (text-properties-at (point)))
     (forward-line 1)
     (should (member 'cui-markdown-invisible  (text-properties-at (point))))
     (should (eq 'cui-markdown-value (get-text-property (point) 'cui-markdown-invisible)))

     ;; - UnFold
     (goto-char p)
     (org-cycle)
     (should-not (text-properties-at (point)))
     (forward-line 1)
     (should-not (text-properties-at (point)))
     ;; - Fold block
     (cui-optional-cycle-block)
     (should (eq 'cui-markdown-value (get-text-property (point) 'cui-markdown-invisible)))
     (goto-char p)
     (should-not (text-properties-at (point)))
     ;; - UnFold
     (cui-optional-cycle-block)
     (should-not (text-properties-at (point)))
     (forward-line 1)
     (should-not (text-properties-at (point)))
     ;; (goto-char p)
     ;; (text-properties-at (point))
     ;; (print (member 'cui-markdown-invisible  (text-properties-at (point))))
   ;; (buffer-substring-no-properties (point-min) (point-max))
   )))

;; -=-= For `cui-optional--hex-expression-p'
(ert-deftest cui-optional-tests--hex-expression-p ()
  (let (res
        (tests (list
                ;; --- should be t ---
                (cui-optional--hex-expression-p "0x1F")       ; C-style
                (cui-optional--hex-expression-p "0Xdead")     ; uppercase prefix
                (cui-optional--hex-expression-p "0x0")        ; zero is valid
                (cui-optional--hex-expression-p "#x1F")       ; Elisp #x
                (cui-optional--hex-expression-p "#XCAFE")     ; uppercase #X
                (cui-optional--hex-expression-p "#16rFF")     ; radix syntax
                (cui-optional--hex-expression-p "#2r1010")    ; any radix is accepted by `read`
                (cui-optional--hex-expression-p "-0x10")      ; signed
                (cui-optional--hex-expression-p "+0xFF")      ; signed
                ;; --- should be nil ---
                (cui-optional--hex-expression-p "")           ; empty
                (cui-optional--hex-expression-p "0x")         ; no digits
                (cui-optional--hex-expression-p "0xGG")       ; G not hex
                (cui-optional--hex-expression-p "0xFF foo")   ; trailing junk
                (cui-optional--hex-expression-p "foo 0xFF")   ; leading junk
                (cui-optional--hex-expression-p "0xFF\n")     ; trailing newline (not consumed)
                (cui-optional--hex-expression-p "hello")      ; symbol, not integer
                (cui-optional--hex-expression-p "\"0xFF\"")   ; string literal, not integer
                (cui-optional--hex-expression-p nil))))         ; non-string input
    (dolist (case tests)
      (push (not (null case)) res))
    ;; (print (reverse res)))
    (should (equal (reverse res) '(t t t t t t t t t nil nil nil nil nil nil nil nil nil)))))


;; -=-= For `cui-optional--words-around'
(ert-deftest cui-optional-tests--words-around ()
  (should (equal
           (with-temp-buffer (insert "0x1F-0x1F")  (cui-optional--words-around 5)) ; ("0x1F" "0x1F")
           '("0x1F" "0x1F")))

  (should (equal(with-temp-buffer (insert "#XCAFE-#2r1010")  (cui-optional--words-around 7))
                '("#XCAFE" "#2r1010")))
  (should (equal(with-temp-buffer (insert "\"abc-def\"s")    (cui-optional--words-around 5)) ; ("abc" "def")
                '("abc" "def")))
  (should (equal(with-temp-buffer (insert ")abc-def\n")    (cui-optional--words-around 5)) ; ("abc" "def")
                '("abc" "def")))
  (should (equal(with-temp-buffer (insert ")abc-\ndef\n")    (cui-optional--words-around 5)) ; ("abc" nil)
                '("abc" nil)))
  (should (equal(with-temp-buffer (insert "abc\n-def\n")    (cui-optional--words-around 5))
                '(nil "def")))
  (should (equal(with-temp-buffer (insert "-abc-def-")  (cui-optional--words-around 1)) ; (nil "abc")
                '(nil "abc")))
  (should (equal(with-temp-buffer (insert "abc")        (cui-optional--words-around 1)) ; (nil "bc") ; we dont check current character
                '(nil "bc")))
  (should (equal(with-temp-buffer (insert "")           (cui-optional--words-around 1)) ; (nil nil)
                '(nil nil))))

;; -=-= For `cui-optional--classify-hyphen'
(ert-deftest cui-optional-tests--classify-hyphen ()
  (should (eq
           (with-temp-buffer (insert "0x1F-0x1F")  (cui-optional--classify-hyphen 5)) ; en-dash
           'en-dash))
  (should (eq
           (with-temp-buffer (insert "0x1F -0x1F")  (cui-optional--classify-hyphen 6)) ; nil
           nil))
  (should (eq
           (with-temp-buffer (insert "0x1F - 0x1F")  (cui-optional--classify-hyphen 6)) ; 'em-dash
           'em-dash))
  (should (eq
           (with-temp-buffer (insert "0x1F - ")  (cui-optional--classify-hyphen 6)) ; 'em-dash
           'em-dash))
  (should (eq
           (with-temp-buffer (insert " - 0x1F")  (cui-optional--classify-hyphen 2)) ; nil
           nil)))

(ert-deftest cui-optional--classify-hyphen-test ()
  "Test `cui-optional--classify-hyphen' against known cases."
  (with-temp-buffer
    (insert "10-20")
    (goto-char 3)
    (should (eq (cui-optional--classify-hyphen) 'en-dash)))

  (with-temp-buffer
    (insert "2024-01-15")
    (goto-char 5)
    (should (eq (cui-optional--classify-hyphen) nil)))

  (with-temp-buffer
    (insert "01-15-2024")
    (goto-char 3)
    (should (eq (cui-optional--classify-hyphen) nil)))

  (with-temp-buffer
    (insert "2024-01")
    (goto-char 5)
    (should (eq (cui-optional--classify-hyphen) nil)))

  (with-temp-buffer
    (insert "1-15-2024")
    (goto-char 2)
    (should (eq (cui-optional--classify-hyphen) nil)))

  (with-temp-buffer
    (insert "10-20-30")
    (goto-char 3)
    (should (eq (cui-optional--classify-hyphen) 'en-dash)))

  (with-temp-buffer
    (insert "0xFF-0x1F")
    (goto-char 5)
    (should (eq (cui-optional--classify-hyphen) 'en-dash)))

  (with-temp-buffer
    (insert "a1-b2")
    (goto-char 3)
    (should (eq (cui-optional--classify-hyphen) 'en-dash)))

  (with-temp-buffer
    (insert "well-known")
    (goto-char 5)
    (should (eq (cui-optional--classify-hyphen) nil)))

  (with-temp-buffer
    (insert " - ")
    (goto-char 2)
    (should (eq (cui-optional--classify-hyphen) nil)))

  (with-temp-buffer
    (insert "2024-1-15")
    (goto-char 5)
    (should (eq (cui-optional--classify-hyphen) nil)))

  (with-temp-buffer
    (insert "5-10")
    (goto-char 2)
    (should (eq (cui-optional--classify-hyphen) 'en-dash)))

  (with-temp-buffer
    (insert "50-60")
    (goto-char 3)
    (should (eq (cui-optional--classify-hyphen) 'en-dash)))

  (with-temp-buffer
    (insert "- item")
    (goto-char 1)
    (should (eq (cui-optional--classify-hyphen) nil))))

;; -=-= For `cui-optional-markdown-blocks-correct-dashes-hook-function'
(ert-deftest cui-correct-dashes-en-dash-test ()
  "A single hyphen between two chars becomes an en-dash."
  (with-temp-buffer
    (insert "pages 10-20 here")
    (cui-optional-markdown-blocks-correct-dashes-hook-function (point-min) (point-max))
    (should (string= (buffer-string) "pages 10–20 here"))))

(ert-deftest cui-correct-dashes-em-dash-test ()
  "A hyphen surrounded by spaces becomes an em-dash."
  (with-temp-buffer
    (insert "wait - what happened")
    (cui-optional-markdown-blocks-correct-dashes-hook-function (point-min) (point-max))
    (should (string= (buffer-string) "wait — what happened"))))

(ert-deftest cui-correct-dashes-multiple-test ()
  "Multiple hyphens in one region are all corrected."
  (with-temp-buffer
    (insert "see 1-3 and 5-9 - ok")
    (cui-optional-markdown-blocks-correct-dashes-hook-function (point-min) (point-max))
    (should (string= (buffer-string) "see 1–3 and 5–9 — ok"))))

(ert-deftest cui-correct-dashes-multiple-test2 ()
  "Multiple hyphens in one region are all corrected."
  (with-temp-buffer
    (insert "see 1-3 and 5-9 - \nok")
    (cui-optional-markdown-blocks-correct-dashes-hook-function (point-min) (point-max))
    (should (string= (buffer-string) "see 1–3 and 5–9 — \nok"))))

(ert-deftest cui-correct-dashes-multiple-test3 ()
  "Multiple hyphens in one region are all corrected."
  (with-temp-buffer
    (insert "see 1\n- 3 and 5-9 - \nok")
    (cui-optional-markdown-blocks-correct-dashes-hook-function (point-min) (point-max))
    ;; (print (buffer-string)))
    (should (string= (buffer-string) "see 1\n- 3 and 5–9 — \nok"))))

;; -=-= For `cui-optional-quote-word-or-region'
(ert-deftest cui-optional--test-cui-quote-no-region ()
  "Word-at-point branch: nothing, degenerate, already-quoted, and happy path."
  ;; nothing under point -> unchanged
  (with-temp-buffer
    (insert "   ")
    (goto-char (point-min))
    (deactivate-mark)
    (cl-letf (((symbol-function 'cui-block-mark-step-word) (lambda (&rest _) nil)))
      (cui-optional-quote-word-or-region))
    (should (equal (buffer-string) "   ")))
  ;; degenerate range -> unchanged
  (with-temp-buffer
    (insert "word")
    (goto-char (point-min))
    (deactivate-mark)
    (cl-letf (((symbol-function 'cui-block-mark-step-word)
               (lambda (&rest _) (list (point-min) (point-min)))))
      (cui-optional-quote-word-or-region))
    (should (equal (buffer-string) "word")))
  ;; already wrapped in backticks -> unchanged
  (with-temp-buffer
    (insert "`foo`")
    (goto-char (point-min))
    (deactivate-mark)
    (cl-letf (((symbol-function 'cui-block-mark-step-word)
               (lambda (&rest _) (list (+ (point-min) 1) (+ (point-min) 4)))))
      (cui-optional-quote-word-or-region))
    (should (equal (buffer-string) "`foo`")))
  ;; happy path -> quoted once
  ;; (with-temp-buffer
  ;;   (insert "foo bar")
  ;;   (goto-char (point-min))
  ;;   (deactivate-mark)
  ;;   (cl-letf (((symbol-function 'cui-block-mark-step-word)
  ;;              (lambda (&rest _) (list (+ (point-min) 1) (+ (point-min) 4)))))
  ;;     (cui-optional-quote-word-or-region))
  ;;   (buffer-string))
  ;;   (should (equal (buffer-string) "`foo` bar")))
  )

(ert-deftest cui-optional--test-cui-quote-region ()
  "Region branch: single-line happy path and already-quoted guard."
  ;; active single-line region -> quoted once
  (with-temp-buffer
    (insert "abc def")
    (goto-char (point-min))
    (push-mark (+ (point-min) 3) t t)
    (goto-char (point-min))
    (cui-optional-quote-word-or-region)
    (should (equal (buffer-string) "`abc` def")))
  ;; region abutting a backtick -> already quoted, unchanged
  (with-temp-buffer
    (insert "abc`")
    (goto-char (point-min))
    (push-mark (+ (point-min) 3) t t)
    (goto-char (point-min))
    (cui-optional-quote-word-or-region)
    (should (equal (buffer-string) "abc`")))

  (with-temp-buffer
    (insert "abc. ")
    (goto-char (point-min))
    (cui-optional-quote-word-or-region)
    (should (equal (buffer-string) "`abc`. ")))

  (with-temp-buffer
    (insert "abc, ")
    (goto-char (point-min))
    (cui-optional-quote-word-or-region)
    (should (equal (buffer-string) "`abc`, ")))

  (with-temp-buffer
    (insert ",goto-char. ")
    (goto-char (+ 2 (point-min)))
    (cui-optional-quote-word-or-region)
    (setq res (buffer-string))
    (should (string-equal res ",`goto-char`. ")))

  (with-temp-buffer
    (insert "**goto-char**\n    v")
    (goto-char (+ 5 (point-min)))
    (cui-optional-quote-word-or-region)
    ;; (print (list (region-beginning) (region-end))))
    (should (= (point) 13))
    (setq res (buffer-string))
    (should (string-equal res "**`goto-char`**\n    v")))

  (with-temp-buffer
    (insert "*goto-char*\n    v")
    (goto-char (+ 5 (point-min)))
    (cui-optional-quote-word-or-region)
    (setq res (buffer-string))
    (should (string-equal res "*`goto-char`*\n    v")))

  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "    (cui-optional-quote-word-or-region)\n   v")
    (goto-char (+ 8 (point-min)))
    (cui-optional-quote-word-or-region)
    (should (= (point) 40))
    (setq res (buffer-string))
    (should (string-equal res "    (`cui-optional-quote-word-or-region`)\n   v")))

;;   (with-temp-buffer (insert "  goto-char") (goto-char 3)
;;   (cui-block-mark-step-word 3 nil nil))          ;; => (3 12) ✓
;; (with-temp-buffer (insert "a-b_c-d") (goto-char 1)
;;   (cui-block-mark-step-word 1 nil nil))          ;; => (1 8) ✓
;; (with-temp-buffer (insert "foo.bar") (goto-char 1)
;;   (cui-block-mark-step-word 1 nil nil))          ;; => (1 4) ✓
;; (with-temp-buffer (insert "**goto-char**") (goto-char 5)
;;   (cui-block-mark-step-word 5 nil nil t))        ;; => (3 15) ✓
  )


;; -=-= For `cui-block-mark-step-word'
;;; --- include-separators: bold ---
(ert-deftest cui-optional--test-bold-without-separators ()
  "Without include-separators, `**goto-char**' yields just `goto-char'."
  (with-temp-buffer
    (insert "**goto-char**")
    (goto-char (point-min))
    (let ((r (cui-block-mark-step-word (+ (point-min) 2) nil nil nil)))
      (should (equal (buffer-substring-no-properties (car r) (cadr r))
                     "goto-char")))))

(ert-deftest cui-optional--test-bold-with-separators ()
  "With include-separators, `**goto-char**' yields the whole span."
  (with-temp-buffer
    (insert "**goto-char**")
    ;; (cui-block-mark-step-word (+ (point-min) 2) nil nil t))
    (let ((r (cui-block-mark-step-word (+ (point-min) 2) nil nil t)))
      (should (equal (buffer-substring-no-properties (car r) (cadr r))
                     "**goto-char**")))))

;;; --- plain word between spaces ---
(ert-deftest test-plain-word ()
  "Plain `foo-bar' surrounded by whitespace yields `foo-bar'."
  (with-temp-buffer
    (insert "x foo-bar y")
    (goto-char (point-min))
    (let ((r (cui-block-mark-step-word (+ (point-min) 2) nil nil nil)))
      (should (equal (buffer-substring-no-properties (car r) (cadr r))
                     "foo-bar")))))

;;; --- point on separator returns nil ---
(ert-deftest test-on-separator-nil ()
  "Point on whitespace returns nil."
  (with-temp-buffer
    (insert " foo ")
    (goto-char (point-min))
    (should (null (cui-block-mark-step-word (point-min) nil nil nil)))))

;;; --- char-class fallback splits on '.' ---
(ert-deftest test-fallback-dot-splits ()
  "In `foo.bar' the dot splits the word: only one side is marked."
  (with-temp-buffer
    (insert "foo.bar")
    (goto-char (point-min))
    (let ((r (cui-block-mark-step-word (point-min) nil nil nil)))
      (should (equal (buffer-substring-no-properties (car r) (cadr r))
                     "foo")))
    (let ((r (cui-block-mark-step-word (+ (point-min) 4) nil nil nil)))
      (should (equal (buffer-substring-no-properties (car r) (cadr r))
                     "bar")))))
;; -=-= end
(provide 'cui-tests-optional)

;;; cui-tests-optional.el ends here
