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
(require 'with-simulated-input)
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
       (with-simulated-input
           "awesome RET"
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
               (progn (with-simulated-input "demo RET"
                        (org-generate "project/starter/cli"))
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

;; (provide 'org-generate-tests)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; org-generate-tests.el ends here
