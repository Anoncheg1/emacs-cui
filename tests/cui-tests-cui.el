;;; cui-tests-cui.el --- Tests -*- lexical-binding: t -*-
;; Copyright (c) 2025 github.com/Anoncheg1,codeberg.org/Anoncheg
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Author: <github.com/Anoncheg1,codeberg.org/Anoncheg>
;; Keywords: tools, async, callback
;; URL: https://github.com/Anoncheg1/async1

;; (eval-buffer)
;; (ert t)
;; emacs -Q --batch -l ert.el -l cui-debug.el -l cui-block.el -l cui-block-tags.el -l cui-timers.el -l cui-async1.el -l cui-restapi.el -l cui-prompt.el -l cui.el -l ./tests/cui-tests-cui.el -f ert-run-tests-batch-and-exit
;;
;;; License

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

;; -=-= includes

(require 'cui)
;; (print (list "vvvvvvvvvvvvvvvvvvvvvv1" (bound-and-true-p debug)))
(require 'ert)
(defvar ert-enabled nil)
; org-links - is optional dependency


;; -=-= Test: cui-expand-block-1
(defvar cui-tests-cui--expand-block-string1 "#+begin_ai
asdas
[[11::asds]]

[me:] VV
#+end_ai

#+name: asds
#+begin_ai
[ME]: Please
[ai]: My output
#+end_ai
")

(when (require 'org-links nil 'noerror)
  (ert-deftest cui-tests-cui--expand-block-1 ()
    (with-temp-buffer
      (org-mode)
      (insert cui-tests-cui--expand-block-string1)
      (goto-char 1)
      ;; (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
      ;; (cui-expand-block nil))
      (let ((cui-restapi-con-token "token")
            res)
        (setq res (substring-no-properties (cui-expand-block nil)))
        (should (string-equal
                 res
                 "[ME]: asdas
Please

[ai]: My output

[ME]: VV"))
        ;; (print (setq res (cui-expand-block-deep)))))
        (setq res (cui-expand-block-deep))
        (should (equal
                 res
                 '("POST" "https://api.openai.com/v1/chat/completions" (("Content-Type" . "application/json") ("Authorization" . "Bearer token"))
                   ((messages . [(:role system :content "Be helpful.") (:role user :content "asdas\nPlease") (:role assistant :content "My output") (:role user :content "VV")]) (model . "gpt-4o-mini") (stream . t)))
        ))))))

;; -=-= Test: cui-expand-block-2
(defvar cui-tests-cui--expand-block-string "#+begin_ai :model nil
[[* tt1]]

[[* tt2]]
#+end_ai

* tt1
asd

* tt2
asd2")


(defvar cui-tests-cui--expand-block-2-shouldbe "# tt1
asd


---




# tt2
asd2
---")
(when (require 'org-links nil 'noerror)
  (ert-deftest cui-tests-cui--expand-block-2 ()
    (with-temp-buffer
      (org-mode)
      (insert cui-tests-cui--expand-block-string)
      (goto-char 1)
      (let ((cui-restapi-con-token "token")
            res)
        (setq res (substring-no-properties (cui-expand-block nil)))
        (should
         (string-equal
          (concat "[ME]: " cui-tests-cui--expand-block-2-shouldbe)
          res))
        (let ((messages (cui-block-tags-get-content-ai-messages (cui-block-p)
                                                                t  ; noweb-control
                                                                nil ; links-only-last
                                                                nil ; not-clear-properties
                                                                )))
          ;; messages)))
          ;; (vconcat (list (list :role 'user :content cui-tests-cui--expand-block-2-shouldbe))))))
          (should (equal messages
                         (vconcat (list (list :role 'user :content cui-tests-cui--expand-block-2-shouldbe)))))
          (print (setq res (cui-expand-block-deep)))
          (should (equal
                   (cui-expand-block-deep)
'("POST" "https://api.openai.com/v1/chat/completions" (("Content-Type" . "application/json") ("Authorization" . "Bearer token")) ((messages . [(:role system :content "Be helpful.") (:role user :content "# tt1
asd


---




# tt2
asd2
---")]) (stream . t)))
        )))))))


;; -=-= Test: cui-debug--safe-format
(ert-deftest test-cui-debug--safe-format ()
  "Tests for `cui-debug--safe-format` with streamlined scenarios."
  (let ((cases '(
                 ("Hello %s!" ("World") "Hello! World\n")
                 ("%s %s" ("One" "Two") " One Two\n")
                 ("%s" ("Extra1" "Extra2") " Extra1 Extra2\n")
                 ("%s %s" ("First") " First\n")
                 ("No args here" () "No args here \n")
                 ("Empty %s" ("") "Empty \n")
                 )))
    (dolist (case cases)
      (let* ((fmt (nth 0 case))
             (args (nth 1 case))
             (expected (nth 2 case))
             (result (apply 'cui-debug--safe-format fmt args)))
        (should (equal result expected))))))
;; -=-= Test: cui--expand-block-deep-masking-chat
(ert-deftest cui--expand-block-deep-masking-chat () ; for masking chat prefixes
  (let ((tmpfile (make-temp-file "masking-chat-prefix" nil ".org")))
    (with-temp-file tmpfile
      (insert "#+begin_ai :model\n")
      (let ((p1 (point)))
        (insert "\n#+end_ai")
        (goto-char p1))
      (insert "test\n\n[ai]:\nblabla\n\n[ME]: vv"))

    (with-temp-buffer
      (org-mode)
      (insert "#+begin_ai :model\n")
      (let ((p1 (point)))
        (insert "\n#+end_ai")
        (goto-char p1))
      (insert (concat "[[" tmpfile "]]"))
      ;; (print (buffer-substring-no-properties (point-min) (point-max))))
      (let ((cui-restapi-con-token "token"))
        (should (equal (take 3 (cui-expand-block-deep))
                       '("POST" "https://api.openai.com/v1/chat/completions" (("Content-Type" . "application/json") ("Authorization" . "Bearer token")))))

        ;; ;; (cdr (car (nth 2 (cui-expand-block-deep)))))))
        ;; (should (= 2 (length (cdr (car (nth 2 (cui-expand-block-deep)))))))
        )
      (delete-file tmpfile))))

(ert-deftest cui--expand-block-deep-ai () ; for masking chat prefixes
  (let ((tmpfile (make-temp-file "masking-chat-prefix" nil ".ai")))
    (with-temp-file tmpfile
      (insert "test\n\n[ai]:\nblabla\n\n[ME]: vv"))

    (with-temp-buffer
      (org-mode)
      (insert "#+begin_ai :model\n")
      (let ((p1 (point)))
        (insert "\n#+end_ai")
        (goto-char p1))
      (insert (concat "[[" tmpfile "]]"))
      ;; (print (buffer-substring-no-properties (point-min) (point-max)))))
      (let ((cui-restapi-con-token "token"))
        ;; (print (last (cui-expand-block-deep) 1)))))
        ;; (take 3 (cui-expand-block-deep)))))
        (should (equal (take 3 (cui-expand-block-deep))
                 '("POST" "https://api.openai.com/v1/chat/completions" (("Content-Type" . "application/json") ("Authorization" . "Bearer token")))))))
        ;; (print (cui-expand-block-deep)))))
        ;; (should (= 4 (length (cdr (car (nth 2 (cui-expand-block-deep))))))))
      (delete-file tmpfile)))
;; -=-= Test: cui-before-send-hook
(ert-deftest cui-test-ctrl-c-ctrl-c-before-send-hook ()
  "Test that `cui-before-send-hook' receives BEG and END markers
matching the last CUI message, and that stopping via the hook
prevents `cui-ctrl-c-ctrl-c' from sending."
  (with-temp-buffer
     (org-mode)
     (insert "#+begin_ai\n[sys:]hello world\n [ME:] hello world2\n_[ME:] hello world2\n#+end_ai\n")
     (goto-char (point-min))

     (let (received-beg received-end hook-ran)
       (let ((cui-before-send-hook
              (list (lambda (beg end)
                      (setq hook-ran t
                            received-beg (copy-marker beg)
                            received-end (copy-marker end))
                      ;; (print (list "here1" hook-ran received-beg received-end))
                      ;; Stop execution of the rest of the send chain.
                      (throw 'cui-ctrl-c-ctrl-c--halt nil)))))
         ;; Guard against an implementation that signals instead of
         ;; returning when the hook stops the chain.
         (condition-case nil
             (catch 'cui-ctrl-c-ctrl-c--halt
               (cui-ctrl-c-ctrl-c))
           (error nil)))
       ;; (print (list "here" hook-ran received-beg received-end))))
       (should hook-ran)
       (should (markerp received-beg))
       (should (markerp received-end))
       (should (= (marker-position received-beg) 37))
       (should (= (marker-position received-end) 70)))))
;; -=-= provide
(provide 'cui-tests-cui)

;;; cui-tests-cui.el ends here
