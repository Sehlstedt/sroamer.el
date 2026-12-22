;;; sroamer-test.el --- Tests for sroamer.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; emacs -Q --batch -L . -l test/sroamer-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'sroamer)

(defmacro sroamer-test-with (notes &rest body)
  "Run BODY with NOTES, a list of plists, as the cache."
  (declare (indent 1))
  `(let ((sroamer--notes (make-hash-table :test #'equal)))
     (dolist (n ,notes) (puthash (plist-get n :name) n sroamer--notes))
     ,@body))

(defun sroamer-test-render (content)
  "CONTENT as it is shown, without properties."
  (with-temp-buffer
    (sroamer--insert-markdown content)
    (string-trim-right (buffer-substring-no-properties (point-min) (point-max)))))

(ert-deftest sroamer-test-server-address ()
  (should (equal (sroamer--normalize-server " notes.example.com/ ") "https://notes.example.com"))
  (should (equal (sroamer--normalize-server "http://localhost:8080/x") "http://localhost:8080"))
  (should-error (sroamer--normalize-server "https://me:pw@example.com") :type 'user-error)
  (should-error (sroamer--normalize-server "file:///etc/passwd") :type 'user-error))

(ert-deftest sroamer-test-inline ()
  (let ((plain (lambda (s) (substring-no-properties (sroamer--inline s)))))
    (should (equal (funcall plain "a **b** *c* `d*e*` ~~f~~ \\*g\\*") "a b c d*e* f *g*"))
    (should (equal (funcall plain "snake_case_name 2*3*4 a__b__c") "snake_case_name 2*3*4 a__b__c"))
    (should (equal (funcall plain "[text](Folder%2FNote).") "text."))
    (should (eq (get-text-property 0 'face (sroamer--inline "#tag")) 'sroamer-tag))
    (should-not (get-text-property 2 'face (sroamer--inline "a#tag")))
    (should-not (get-text-property 0 'face (sroamer--inline "#123")))))

(ert-deftest sroamer-test-bold-italic ()
  (should (equal (substring-no-properties (sroamer--inline "a ***b c*** **d** ***e**")) "a b c d *e")))

(ert-deftest sroamer-test-ascii ()
  (cl-letf (((symbol-function 'char-displayable-p) (lambda (c) (< c 128))))
    (should (equal (sroamer-test-render "- [x] å\n- b\n---\n| A |\n|---|\n| · |")
                   (concat "[x] å\n* b\n" (make-string 40 ?-) "\n+---+\n| A |\n+---+\n| · |\n+---+")))))

(ert-deftest sroamer-test-windows-console ()
  (cl-letf (((symbol-function 'char-displayable-p) #'always)
            ((symbol-function 'display-graphic-p) #'ignore))
    (let ((system-type 'windows-nt))
      (should (equal (sroamer--symbols "☑ ─") "[x] -"))
      (let ((sroamer-ascii nil)) (should (equal (sroamer--symbols "☑ ─") "☑ ─"))))
    (let ((system-type 'gnu/linux)) (should (equal (sroamer--symbols "☑ ─") "☑ ─")))))

(ert-deftest sroamer-test-links ()
  (should (equal (sroamer--link-target "Projects%2FN%C3%A4t.md#top") "Projects/Nät"))
  (should-not (sroamer--link-target "https://example.com"))
  (should-not (sroamer--link-target "../.attachments/x.png"))
  (should-error (sroamer--follow "file:///etc/passwd") :type 'user-error)
  (should-error (sroamer--follow "javascript:alert(1)") :type 'user-error))

(ert-deftest sroamer-test-blocks ()
  (cl-letf (((symbol-function 'char-displayable-p) #'always))
    (should (equal (sroamer-test-render "---\ntype: list\n---\n- [ ] a\n- [x] b\n") "☐ a\n☑ b"))
    (should (equal (sroamer-test-render "```\n# no *x*\n```\n# Yes\r\n") "  # no *x*\n\nYes"))
    (should (equal (sroamer-test-render "```\nnever closed") "  never closed"))
    (should (equal (sroamer-test-render "| A | B |\n|---|--:|\n| x\\|y | 1 |\nend")
                   "┌─────┬───┐\n│ A   │ B │\n├─────┼───┤\n│ x|y │ 1 │\n└─────┴───┘\nend"))))

(ert-deftest sroamer-test-drop-title ()
  (should (equal (sroamer--drop-title "# Home\n\nMy **text**\n" "Home") "My **text**\n"))
  (should (equal (sroamer--drop-title "# Homelab\nx" "Home") "# Homelab\nx"))
  (should (equal (sroamer--drop-title "Home\nx" "Home") "Home\nx")))

(ert-deftest sroamer-test-search ()
  (sroamer-test-with '((:name "A" :content "first\nabout Milk here\n" :tags ("home/food"))
                       (:name "Milk" :content "" :labels ("Shop")))
    (should (equal (mapcar (lambda (h) (cons (plist-get (car h) :name) (cdr h))) (sroamer--search "milk"))
                   '(("Milk") ("A" . "about Milk here"))))
    (should (= 1 (length (sroamer--search "#home"))))
    (should (= 0 (length (sroamer--search "#ho"))))
    (should (= 1 (length (sroamer--search "shop"))))
    (should (= 0 (length (sroamer--search "milk nothing"))))))

(provide 'sroamer-test)
;;; sroamer-test.el ends here
