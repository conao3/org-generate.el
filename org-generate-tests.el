;;; org-generate-tests.el --- Test definitions for org-generate  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/org-generate.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test definitions for `org-generate'.


;;; Code:

(require 'cort)
(require 'org-generate)

(defvar cort--dir nil)

(defun cort--file-contents (path)
  "Get all contents of PATH relative to `cort--dir'."
  (with-temp-buffer
    (insert-file-contents (expand-file-name path cort--dir))
    (buffer-string)))

(defmacro with-cort--org-generate-buffer (contents &rest body)
  "Evaluate BODY with a template containing CONTENTS."
  (declare (indent 1))
  `(let ((org-generate-root cort--dir)
         (org-generate-file (expand-file-name "template.org" cort--dir))
         (org-confirm-babel-evaluate nil)
         (org-generate-show-save-message nil))
     (with-temp-file org-generate-file (insert ,contents))
     (with-current-buffer (org-generate-file-buffer)
       (unwind-protect
           (progn ,@body)
         (kill-buffer (current-buffer))))))

(defmacro cort-deftest--org-generate (name testlst)
  "Define NAME with isolated temporary files for cases in TESTLST."
  (declare (indent 1))
  `(cort-deftest ,name
     (cort-generate-with-hook :equal
       (lambda () (setq cort--dir (make-temp-file "org-generate-" t)))
       (lambda () (delete-directory cort--dir t))
       ,testlst)))

(require 'ob-emacs-lisp)

(cort-deftest org-generate/simple
  (cort-generate :equal
    '(((+ 2 3) 5))))

(cort-deftest--org-generate org-generate/onefile
  '(((with-cort--org-generate-buffer "\
* hugo
** page
#+begin_src markdown
  ---
  title: \"xxx\"
  ---

  ### 1. First
  xxxx
#+end_src
"
       (buffer-string))
     "\
* hugo
** page
#+begin_src markdown
  ---
  title: \"xxx\"
  ---

  ### 1. First
  xxxx
#+end_src
")

    ((with-cort--org-generate-buffer "\
* hugo
** page
*** page
#+begin_src markdown
  ---
  title: \"xxx\"
  date: xx/xx/xx
  draft: true
  ---

  ### 1. First
  xxxx

  ### 2. Second
  yyyy
#+end_src
"
       (org-generate "hugo/page")
       (cort--file-contents "page"))
     "\
---
title: \"xxx\"
date: xx/xx/xx
draft: true
---

### 1. First
xxxx

### 2. Second
yyyy
")))

(cort-deftest--org-generate org-generate/heading-with-macro
  '(((with-cort--org-generate-buffer "\
#+MACRO: filename page.md
* hugo
** page
*** {{{filename}}}
#+begin_src markdown
  ---
  title: \"xxx\"
  ---

  ### 1. First
  xxxx
#+end_src
"
       (org-generate "hugo/page")
       (cort--file-contents "page.md"))
     "\
---
title: \"xxx\"
---

### 1. First
xxxx
")))

(cort-deftest--org-generate org-generate/template-name-with-macros
  '(((with-cort--org-generate-buffer "#+MACRO: category project
#+MACRO: title starter
* {{{category}}}
** unrelated
*** wrong.txt
#+begin_src text
wrong template
#+end_src
** {{{title}}}
:PROPERTIES:
:org-generate-root: output dir
:END:
*** result.txt
#+begin_src text
hello
#+end_src
"
       (make-directory "output dir")
       (let ((org-generate-root nil))
         (org-generate "{{{category}}}/{{{title}}}"))
       (list (cort--file-contents "output dir/result.txt")
             (file-exists-p "output dir/wrong.txt")))
     '("hello\n" nil))))

(cort-deftest--org-generate org-generate/heading-with-macro-using-user-input
  '(((with-cort--org-generate-buffer "\
#+MACRO: get-directory (eval (format \"%s/\" (read-string \"Filename: \")))
* hugo
** page
*** {{{get-directory}}}
**** page.md
#+begin_src markdown
  ---
  title: \"xxx\"
  ---

  ### 1. First
  xxxx
#+end_src
"
       (cl-letf (((symbol-function 'read-string)
                  (lambda (&rest _) "awesome")))
         (org-generate "hugo/page"))
       (cort--file-contents "awesome/page.md"))
     "\
---
title: \"xxx\"
---

### 1. First
xxxx
")))

(cort-deftest--org-generate org-generate/set-variable-with-macro
  '(((with-cort--org-generate-buffer "\
#+NAME: hugo-root
: ./
#+MACRO: hugo-root (eval (concat \":org-generate-root: \" (org-sbe \"hugo-root\") $1))
* hugo
** page
:PROPERTIES:
{{{hugo-root(content/blog/)}}}
:END:
*** page.md
#+begin_src markdown
  ---
  title: \"xxx\"
  ---

  ### 1. First
  xxxx
#+end_src
"
       (mkdir "content/blog" 'parents)
       (let ((org-generate-root nil))
         (org-generate "hugo/page"))
       (cort--file-contents "content/blog/page.md"))
     "\
---
title: \"xxx\"
---

### 1. First
xxxx
")))

(cort-deftest--org-generate org-generate/set-variable-using-property
  '(((with-cort--org-generate-buffer "\
#+MACRO: hugo-root-path (eval (concat \":org-generate-root: \" (org-entry-get-with-inheritance \"root\") $1))
* hugo
:PROPERTIES:
:root: ./
:END:
** page
:PROPERTIES:
{{{hugo-root-path(content/blog/)}}}
:END:
*** page.md
#+begin_src markdown
  ---
  title: \"xxx\"
  ---

  ### 1. First
  xxxx
#+end_src
"
       (mkdir "content/blog" 'parents)
       (let ((org-generate-root nil))
         (org-generate "hugo/page"))
       (cort--file-contents "content/blog/page.md"))
     "\
---
title: \"xxx\"
---

### 1. First
xxxx
")))

(cort-deftest--org-generate org-generate/include-file
  '(((with-cort--org-generate-buffer "\
* project
** general
*** LICENSE
#+INCLUDE: \"./mit.txt\" src text
"
       (with-temp-file "mit.txt"
         (insert "\
MIT License

Copyright (c) 2020 Naoya Yamashita

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the \"Software\"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
"))
       (org-generate "project/general")
       (cort--file-contents "LICENSE"))
     "\
MIT License

Copyright (c) 2020 Naoya Yamashita

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the \"Software\"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
")))

(cort-deftest--org-generate org-generate/split-template-files
  '(((with-cort--org-generate-buffer "\
* hugo
** page
#+INCLUDE: hugo.org::*page :only-contents t
"
       (with-temp-file "hugo.org"
         (insert "\
* page
** page.md
#+BEGIN_SRC markdown
  ---
  title: \"xxx\"
  ---

  ### 1. First
  xxxx
#+END_SRC
"))
       (org-generate "hugo/page")
       (cort--file-contents "page.md"))
     "\
---
title: \"xxx\"
---

### 1. First
xxxx
")))

(cort-deftest--org-generate org-generate/noweb-reference
  '(((with-cort--org-generate-buffer "\
#+NAME: year
: 2020

#+NAME: whoami
#+BEGIN_SRC sh
  # whoami
  WHOAMI=conao3; echo $WHOAMI
#+END_SRC

* project
** general
*** LICENSE
#+begin_src text :noweb yes
  MIT License

  Copyright (c) <<year()>> <<whoami()>>

  Permission is hereby granted, free of charge, to any person obtaining a copy
  of this software and associated documentation files (the \"Software\"), to deal
  in the Software without restriction, including without limitation the rights
  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
  copies of the Software, and to permit persons to whom the Software is
  furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included in all
  copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
  SOFTWARE.
#+end_src
"
       (require 'ob-shell)
       (org-generate "project/general")
       (cort--file-contents "LICENSE"))
     "\
MIT License

Copyright (c) 2020 conao3

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the \"Software\"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
")))

(cort-deftest--org-generate org-generate/plain-template
  '(((with-cort--org-generate-buffer "#+TITLE: Templates
* project
Introductory text.
** starter/cli
:PROPERTIES:
:org-generate-variable: name
:END:
*** {{name}}/
**** docs/README.txt
#+begin_src text
  Hello, {{name}}!
#+end_src
*** empty/
"
       (let ((org-generate-with-export-as-org nil))
         (list (org-generate-candidate)
               (cl-letf (((symbol-function 'read-string)
                          (lambda (&rest _) "demo")))
                 (org-generate "project/starter/cli")
                 (cort--file-contents "demo/docs/README.txt"))
               (file-directory-p "empty"))))
     '(("project/starter/cli") "Hello, demo!\n" t))))

(cort-deftest--org-generate org-generate/invalid-source
  '(((with-cort--org-generate-buffer "* project
** starter
*** good.txt
#+begin_src text
hello
#+end_src
*** invalid.txt
#+begin_example
#+begin_src text
not a source block
#+end_src
#+end_example
"
       (let ((org-generate-with-export-as-org nil))
         (list (condition-case err
                   (org-generate "project/starter")
                 (user-error (error-message-string err)))
               (file-exists-p "good.txt"))))
     '("Missing source block for invalid.txt" nil))))

(cort-deftest--org-generate org-generate/existing-output
  '(((with-cort--org-generate-buffer "* project
** starter
*** output.txt
#+begin_src text
generated
#+end_src
"
       (with-temp-file "output.txt" (insert "original\n"))
       (list (condition-case nil
                 (org-generate "project/starter")
               (file-already-exists 'conflict))
             (cort--file-contents "output.txt")))
     '(conflict "original\n"))))

(cort-deftest--org-generate org-generate/confirm-overwrite
  '(((with-cort--org-generate-buffer "* project
** starter
*** keep.txt
#+begin_src text
replace
#+end_src
*** update.txt
#+begin_src text
updated
#+end_src
*** new.txt
#+begin_src text
created
#+end_src
"
       (with-temp-file "keep.txt" (insert "keep\n"))
       (with-temp-file "update.txt" (insert "original\n"))
       (let (prompts dired-root)
         (cl-letf (((symbol-function 'completing-read)
                    (lambda (&rest _) "project/starter"))
                   ((symbol-function 'y-or-n-p)
                    (lambda (prompt)
                      (push prompt prompts)
                      (string-match-p "update\\.txt" prompt)))
                   ((symbol-function 'dired)
                    (lambda (root) (setq dired-root root))))
           (call-interactively #'org-generate))
         (list (length prompts)
               (equal dired-root (file-name-as-directory cort--dir))
               (cort--file-contents "keep.txt")
               (cort--file-contents "update.txt")
               (cort--file-contents "new.txt"))))
     '(2 t "keep\n" "updated\n" "created\n"))))

(cort-deftest--org-generate org-generate/root-with-spaces
  '(((with-cort--org-generate-buffer "* project
** starter
:PROPERTIES:
:org-generate-root: my project
:END:
*** output.txt
#+begin_src text
hello
#+end_src
"
       (make-directory "my project")
       (let ((org-generate-root nil))
         (org-generate "project/starter"))
       (cort--file-contents "my project/output.txt"))
     "hello\n")))

(cort-deftest--org-generate org-generate/root-with-escaped-spaces
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n:PROPERTIES:\n"
                 ":org-generate-root: my%20project\n:END:\n"
                 (org-generate-test--heading "output.txt" "hello\n"))
       (make-directory "my project")
       (let ((org-generate-root nil))
         (org-generate "project/starter"))
       (cort--file-contents "my project/output.txt"))
     "hello\n")))

(cort-deftest--org-generate org-generate/exported-property-drawer
  '(((mapcar
      (lambda (source)
        (with-cort--org-generate-buffer
            (concat "#+MACRO: properties (eval \":PROPERTIES:\\n"
                    ":org-generate-root: output\\n:END:\")\n"
                    "* project\n** starter\n" source "\n"
                    (org-generate-test--heading "output.txt" "hello\n"))
          (with-temp-file "properties.org"
            (insert ":PROPERTIES:\n:org-generate-root: output\n:END:\n"))
          (make-directory "output" t)
          (cl-letf (((symbol-function 'read-directory-name)
                     (lambda (&rest _) (error "Must not prompt for the root"))))
            (let ((org-generate-root nil))
              (org-generate "project/starter")))
          (prog1 (cort--file-contents "output/output.txt")
            (delete-file "output/output.txt"))))
      '("{{{properties}}}" "#+INCLUDE: \"properties.org\""))
     '("hello\n" "hello\n"))))

(cort-deftest--org-generate org-generate/select-after-included-headings
  '(((with-cort--org-generate-buffer
         (concat "* project\n#+INCLUDE: \"included.org\"\n** starter\n"
                 (org-generate-test--heading "output.txt" "hello\n"))
       (with-temp-file "included.org"
         (insert "* starter\n"
                 (org-generate-test--heading "wrong.txt" "wrong\n")))
       (org-generate "project/starter")
       (list (cort--file-contents "output.txt") (file-exists-p "wrong.txt")))
     '("hello\n" nil))))

(cort-deftest--org-generate org-generate/change-template-file
  '(((let* ((org-generate-file (expand-file-name "first.org" cort--dir))
            (second (expand-file-name "second.org" cort--dir)))
       (unwind-protect
           (progn
             (with-temp-file org-generate-file (insert "* first\n** template\n"))
             (with-temp-file second (insert "* second\n** template\n"))
             (list (org-generate-candidate)
                   (let ((org-generate-file second)) (org-generate-candidate))))
         (dolist (file (list org-generate-file second))
           (when (get-file-buffer file) (kill-buffer (get-file-buffer file))))))
     '(("first/template") ("second/template")))))

(defun org-generate-test--heading (name contents)
  "Build an output heading named NAME with source block CONTENTS."
  (format "*** %s\n#+begin_src text\n%s#+end_src\n" name contents))

(cort-deftest--org-generate org-generate/invalid-rendered-path
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n"
                 (org-generate-test--heading "first.txt" "first\n")
                 (org-generate-test--heading "{{path}}" "second\n"))
       (let ((org-generate-with-export-as-org nil)
             (org-generate-mustache-info (make-hash-table :test 'equal)))
         (list
          (mapcar (lambda (name)
                    (puthash "path" name org-generate-mustache-info)
                    (condition-case nil
                        (org-generate "project/starter")
                      (user-error 'rejected)))
                  (list "" "  " "./" "../outside" "nested/../file"
                        "~/outside" (expand-file-name "absolute.txt")
                        "line\nbreak"))
          (file-exists-p "first.txt")
          (file-exists-p "absolute.txt"))))
     '((rejected rejected rejected rejected rejected rejected rejected rejected)
       nil nil))))

(cort-deftest--org-generate org-generate/conflicting-output-plan
  '(((mapcar
      (lambda (headings)
        (with-cort--org-generate-buffer
            (concat "* project\n** starter\n"
                    (org-generate-test--heading "first.txt" "first\n")
                    headings)
          (let ((org-generate-with-export-as-org nil)
                (org-generate-mustache-info (make-hash-table :test 'equal)))
            (puthash "name" "shared" org-generate-mustache-info)
            (list (condition-case nil
                      (org-generate "project/starter")
                    (user-error 'conflict))
                  (file-exists-p "first.txt")
                  (file-exists-p "shared")))))
      (list (concat (org-generate-test--heading "shared" "one\n")
                    (org-generate-test--heading "./{{name}}" "two\n"))
            (concat (org-generate-test--heading "shared" "one\n") "*** shared/\n")
            (concat (org-generate-test--heading "shared/child.txt" "one\n")
                    (org-generate-test--heading "shared" "two\n"))))
     '((conflict nil nil) (conflict nil nil) (conflict nil nil)))))

(cort-deftest--org-generate org-generate/filesystem-conflicts-preflight
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n*** new-dir/\n"
                 (org-generate-test--heading "first.txt" "first\n")
                 (org-generate-test--heading "existing.txt" "second\n"))
       (with-temp-file "existing.txt" (insert "original\n"))
       (let ((existing
              (condition-case nil
                  (org-generate "project/starter")
                (file-already-exists 'exists))))
         (delete-file "existing.txt")
         (make-directory "existing.txt")
         (let ((directory
                (condition-case nil
                    (org-generate "project/starter")
                  (user-error 'directory))))
           (list existing directory (file-exists-p "first.txt")
                 (file-exists-p "new-dir")))))
     '(exists directory nil nil))))

(cort-deftest--org-generate org-generate/non-directory-parent
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n"
                 (org-generate-test--heading "first.txt" "first\n")
                 (org-generate-test--heading "parent/child.txt" "second\n"))
       (with-temp-file "parent" (insert "original\n"))
       (list (condition-case nil
                 (org-generate "project/starter")
               (user-error 'not-directory))
             (file-exists-p "first.txt")
             (cort--file-contents "parent")))
     '(not-directory nil "original\n"))))

(cort-deftest--org-generate org-generate/refuse-output-symlinks
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n:PROPERTIES:\n"
                 ":org-generate-variable: path\n:END:\n"
                 (org-generate-test--heading "first.txt" "first\n")
                 (org-generate-test--heading "{{path}}" "second\n"))
       (let ((org-generate-root (expand-file-name "output"))
             (org-generate-with-export-as-org nil)
             (org-generate-mustache-info (make-hash-table :test 'equal)))
         (make-directory org-generate-root)
         (make-directory "fixture")
         (with-temp-file "fixture/kept.txt" (insert "original\n"))
         (make-symbolic-link (expand-file-name "fixture") "output/linked-dir")
         (make-symbolic-link (expand-file-name "fixture/kept.txt") "output/linked-file")
         (make-symbolic-link (expand-file-name "fixture/missing.txt") "output/dangling")
         (list (mapcar (lambda (path)
                         (puthash "path" path org-generate-mustache-info)
                         (condition-case nil
                             (org-generate "project/starter")
                           (user-error 'rejected)))
                       '("linked-dir/new.txt" "linked-file" "dangling"))
               (file-exists-p "output/first.txt")
               (directory-files "fixture" nil "\\.txt$")
               (cort--file-contents "fixture/kept.txt"))))
     '((rejected rejected rejected) nil ("kept.txt") "original\n"))))

(cort-deftest--org-generate org-generate/overwrite-keeps-hard-link
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n"
                 (org-generate-test--heading "output.txt" "replacement\n"))
       (with-temp-file "output.txt" (insert "original\n"))
       (set-file-modes "output.txt" #o640)
       (add-name-to-file "output.txt" "original.txt")
       (cl-letf (((symbol-function 'completing-read)
                  (lambda (&rest _) "project/starter"))
                 ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                 ((symbol-function 'dired) #'ignore))
         (call-interactively #'org-generate))
       (list (cort--file-contents "original.txt")
             (cort--file-contents "output.txt")
             (logand (file-modes "output.txt") #o777)
             (directory-files "." nil "^\\.org-generate-")))
     '("original\n" "replacement\n" #o640 nil))))

(cort-deftest--org-generate org-generate/recheck-approved-overwrite
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n"
                 (org-generate-test--heading "output.txt" "replacement\n"))
       (with-temp-file "output.txt" (insert "original\n"))
       (with-temp-file "updated.txt" (insert "changed while prompting\n"))
       (cl-letf (((symbol-function 'completing-read)
                  (lambda (&rest _) "project/starter"))
                 ((symbol-function 'y-or-n-p)
                  (lambda (&rest _) (rename-file "updated.txt" "output.txt" t) t))
                 ((symbol-function 'dired) #'ignore))
         (list (condition-case nil
                   (call-interactively #'org-generate)
                 (file-already-exists 'changed))
               (cort--file-contents "output.txt"))))
     '(changed "changed while prompting\n"))))

(cort-deftest--org-generate org-generate/duplicate-templates
  '(((with-cort--org-generate-buffer "* project\n** starter\n** starter\n"
       (list (org-generate-candidate)
             (condition-case err
                 (org-generate "project/starter")
               (user-error (error-message-string err)))))
     '(("project/starter") "Template name is ambiguous: project/starter"))))

(cort-deftest--org-generate org-generate/variables-and-empty-output
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n:PROPERTIES:\n"
                 ":org-generate-variable: name name\n:END:\n"
                 "*** build/\n*** ./build/\n"
                 (org-generate-test--heading "./build/{{& name}}.txt" "{{name}} / {{& name}}\n")
                 (org-generate-test--heading "./build/blank.txt" ""))
       (let ((org-generate-with-export-as-org nil)
             prompts)
         (cl-letf (((symbol-function 'read-string)
                    (lambda (prompt &rest _) (push prompt prompts) "a & b")))
           (org-generate "project/starter"))
         (list prompts (cort--file-contents "build/a & b.txt")
               (cort--file-contents "build/blank.txt"))))
     '(("name: ") "a &amp; b / a & b\n" ""))))

(cort-deftest--org-generate org-generate/keyword-variables
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n:PROPERTIES:\n"
                 ":org-generate-variable: name\n:END:\n"
                 (org-generate-test--heading "{{name}}.txt" "{{name}}\n"))
       (let ((org-generate-with-export-as-org nil)
             (mustache-key-type 'keyword))
         (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "keyword")))
           (org-generate "project/starter"))
         (cort--file-contents "keyword.txt")))
     "keyword\n")))

(cort-deftest--org-generate org-generate/literal-plan
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n:PROPERTIES:\n"
                 ":org-generate-before-hook: must-not-run\n"
                 ":org-generate-after-hook: must-not-run\n:END:\n"
                 "*** docs/\n"
                 (org-generate-test--heading "./docs/readme.txt" "planned\n")
                 (org-generate-test--heading "existing.txt" "replacement\n"))
       (with-temp-file "existing.txt" (insert "original\n"))
       (let ((base (file-name-as-directory (file-truename cort--dir)))
             (org-mode-hook (list (lambda () (error "Must not run mode hooks")))))
         (cl-letf (((symbol-function 'org-generate--export-string-as-org)
                    (lambda (&rest _) (error "Must not export"))))
           (list (mapcar (lambda (entry)
                           (cons (file-relative-name (car entry) base) (cdr entry)))
                         (org-generate-plan "project/starter"))
                 (file-exists-p "docs")
                 (cort--file-contents "existing.txt")))))
     '((("docs") ("docs/readme.txt" . "planned\n") ("existing.txt" . "replacement\n"))
       nil "original\n"))))

(cort-deftest--org-generate org-generate/interactive-preview
  '(((with-cort--org-generate-buffer
         (concat "* project\n** starter\n*** docs/\n"
                 (org-generate-test--heading "docs/readme.txt" "planned\n")
                 (org-generate-test--heading "existing.txt" "replacement\n"))
       (with-temp-file "existing.txt" (insert "original\n"))
       (cl-letf (((symbol-function 'completing-read)
                  (lambda (_prompt candidates &rest _)
                    (unless (equal candidates '("project/starter"))
                      (error "Unexpected candidates: %S" candidates))
                    "project/starter"))
                 ((symbol-function 'y-or-n-p)
                  (lambda (&rest _) (error "Preview cannot prompt for overwrites"))))
         (save-window-excursion (call-interactively #'org-generate-preview)))
       (unwind-protect
           (list (with-current-buffer "*Org Generate Preview*"
                   (and (string-match-p "Directory +docs/" (buffer-string))
                        (string-match-p "New file +docs/readme\\.txt" (buffer-string))
                        (string-match-p "Would overwrite +existing\\.txt" (buffer-string))
                        t))
                 (file-exists-p "docs")
                 (cort--file-contents "existing.txt"))
         (kill-buffer "*Org Generate Preview*")))
     '(t nil "original\n"))))

;; (provide 'org-generate-tests)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; org-generate-tests.el ends here
