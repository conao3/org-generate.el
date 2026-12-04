;;; org-generate.el --- Generate template files/folders from org document  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 1.0.6
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1") (org "9.3") (mustache "0.23"))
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

;; Generate template files/folders from org document.


;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'org-element)
(require 'mustache)

(defgroup org-generate nil
  "Generate template files/folders from org document."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/org-generate.el"))

(defcustom org-generate-file (locate-user-emacs-file "org-generate.org")
  "Path to the Org file containing template definitions."
  :group 'org-generate
  :type 'file)

(defcustom org-generate-edit-recursive-edit nil
  "If non-nil, use `recursive-edit' for `org-generate-edit'."
  :group 'org-generate
  :type 'boolean)

(defcustom org-generate-with-export-as-org t
  "If non-nil, the target's definition is exported as org beforehand.
By exporting as org before generating it is possible to use some additional org
features like including files, macros replacements and the noweb reference
syntax."
  :group 'org-generate
  :type 'boolean)

(defcustom org-generate-show-save-message t
  "If non-nil, show a message after writing each file."
  :group 'org-generate
  :type 'boolean)

(defvar org-generate-root nil)
(defvar org-generate-mustache-info nil)
(defun org-generate-file-buffer ()
  "Return the buffer visiting `org-generate-file'."
  (find-file-noselect org-generate-file))

(defun org-generate--hash-table-from-alist (alist)
  "Create hash table from ALIST."
  (let ((h (make-hash-table :test 'equal)))
    ;; the first key-value pair in an alist gets precedence, so we
    ;; start from the end of the list:
    (dolist (pair (reverse alist) h)
      (let ((key (car pair))
            (value (cdr pair)))
        (puthash key value h)))))

(defun org-generate--child-headings (node)
  "Return the direct headline children of NODE."
  (cl-remove-if-not (lambda (child) (eq (org-element-type child) 'headline))
                    (org-element-contents node)))

(defun org-generate--read-headings ()
  "Parse the top-level headlines in the current buffer."
  (save-restriction
    (widen)
    (org-generate--child-headings (org-element-parse-buffer 'element))))

(defun org-generate--templates ()
  "Return an alist of template names and headlines in the current buffer."
  (cl-loop for category in (org-generate--read-headings)
           for name = (org-element-property :raw-value category)
           append (cl-loop for heading in (org-generate--child-headings category)
                           collect (cons (concat name "/"
                                                 (org-element-property :raw-value heading))
                                         heading))))

(defun org-generate-get-heading ()
  "Return the top-level headlines in the template file."
  (with-current-buffer (org-generate-file-buffer)
    (org-generate--read-headings)))

(defun org-generate-candidate ()
  "Return the template names available for completion."
  (with-current-buffer (org-generate-file-buffer)
    (mapcar #'car (org-generate--templates))))

(defun org-generate-search-heading (queue)
  "Return the headline matching template name QUEUE."
  (with-current-buffer (org-generate-file-buffer)
    (cdr (assoc queue (org-generate--templates)))))

(defun org-generate--create-string-for-export (heading marker)
  "Return the Org text needed to export HEADING.
Include its subtree, the parent heading and its section, and the file preamble.
Insert MARKER as a keyword in the selected heading's section."
  (let* ((start (org-element-property :begin heading))
         (end (org-element-property :end heading))
         parts)
    (save-excursion
      (save-match-data
        ;; Target heading and its subtree.
        (goto-char start)
        (org-end-of-meta-data t)
        (push (buffer-substring-no-properties (point) end) parts)
        (push (concat "\n#+ORG_GENERATE_TARGET: " marker "\n") parts)
        (push (buffer-substring-no-properties start (point)) parts)
        ;; Parent's heading and content.
        (goto-char start)
        (org-up-heading-safe)
        (push (buffer-substring-no-properties (point) (outline-next-heading)) parts)
        ;; Content before first heading.
        (goto-char (point-min))
        (unless (org-at-heading-p)
          (push (buffer-substring-no-properties (point-min) (outline-next-heading))
                parts))))
    ;; Create the string for export.
    (apply #'concat parts)))

(defvar org-export-with-properties)
(defun org-generate--export-string-as-org (string)
  "Export STRING as Org, including properties."
  (require 'ox-org)
  (let ((org-export-with-properties t))
    (org-export-string-as string 'org t)))

(defun org-generate--exported-heading (marker)
  "Find the headline containing MARKER in the exported Org buffer."
  (org-element-map (org-element-parse-buffer 'element) 'keyword
    (lambda (keyword)
      (when (and (equal (org-element-property :key keyword) "ORG_GENERATE_TARGET")
                 (equal (org-element-property :value keyword) marker))
        (let* ((section (org-element-property :parent keyword))
               (heading (org-element-property :parent section)))
          (when (and (eq (org-element-type section) 'section)
                     (eq (org-element-type heading) 'headline))
            heading))))
    nil t))

;;;###autoload
(defun org-generate-edit ()
  "Open `org-generate-file'."
  (interactive)
  (if org-generate-edit-recursive-edit
      (save-window-excursion
        (save-excursion
          (pop-to-buffer-same-window (org-generate-file-buffer))
          (recursive-edit)))
    (pop-to-buffer-same-window (org-generate-file-buffer))))

(defun org-generate--outputs (heading directory)
  "Render HEADING and its children relative to DIRECTORY.
Return an alist of paths and rendered contents.  A nil value marks a directory."
  (let* ((title (org-element-property :raw-value heading))
         (name (mustache-render title org-generate-mustache-info))
         (path (expand-file-name name directory))
         (children (org-generate--child-headings heading)))
    (cond
     ((string-empty-p name)
      (user-error "Empty output name for heading %s" title))
     ((string-suffix-p "/" name)
      (cons (cons path nil)
            (cl-mapcan (lambda (child) (org-generate--outputs child path))
                       children)))
     (children
      (user-error "Directory heading %s must end with /" title))
     (t
      (let* ((section (car (org-element-contents heading)))
             (src (when (eq (org-element-type section) 'section)
                    (org-element-map section 'src-block #'identity nil t))))
        (unless src
          (user-error "Missing source block for %s" title))
        (list (cons path
                    (mustache-render
                     (org-remove-indentation (org-element-property :value src))
                     org-generate-mustache-info))))))))

(defun org-generate-1 (root heading &optional confirm-overwrite)
  "Generate files from HEADING or only its children if ROOT is non-nil.
If CONFIRM-OVERWRITE is non-nil, ask before replacing each existing file."
  (let ((outputs (if root
                     (cl-mapcan (lambda (child)
                                  (org-generate--outputs child default-directory))
                                (org-generate--child-headings heading))
                   (org-generate--outputs heading default-directory))))
    (dolist (output outputs)
      (let ((file (car output))
            (contents (cdr output)))
        (if (null contents)
            (make-directory file t)
          (let ((exists (or (file-exists-p file) (file-symlink-p file))))
            (when (file-directory-p file)
              (user-error "Output path is a directory: %s" file))
            (when (and exists (not confirm-overwrite))
              (signal 'file-already-exists (list "Output file already exists" file)))
            (when (or (not exists)
                      (y-or-n-p (format "Overwrite %s? " file)))
              (make-directory (file-name-directory file) t)
              (with-temp-buffer
                (insert contents)
                (write-region nil nil file nil 'silent nil (unless exists 'excl)))
              (when org-generate-show-save-message
                (message "[org-generate] Saved: %s" file)))))))))

(defun org-generate--run (heading directory interactivep)
  "Generate from HEADING, using DIRECTORY as the initial root prompt location.
If INTERACTIVEP is non-nil, confirm overwrites and display the output in Dired."
  (let* ((pos (org-element-property :begin heading))
         (configured-root (org-entry-get pos "org-generate-root"))
         (root (file-name-as-directory
                (expand-file-name
                 (or org-generate-root
                     (if (and configured-root
                              (string-prefix-p "\"" configured-root))
                         (car (split-string-and-unquote configured-root))
                       configured-root)
                     (read-directory-name "Generate root: " directory directory t)))))
         (vars (org-entry-get-multivalued-property pos "org-generate-variable"))
         (before (org-entry-get-multivalued-property pos "org-generate-before-hook"))
         (after (org-entry-get-multivalued-property pos "org-generate-after-hook")))
    (unless (file-directory-p root)
      (user-error "Output root is not a directory: %s" root))
    (let ((default-directory root)
          (org-generate-mustache-info
           (or org-generate-mustache-info
               (org-generate--hash-table-from-alist
                (mapcar (lambda (var)
                          (cons var (read-string (format "%s: " var))))
                        vars)))))
      (dolist (hook before)
        (funcall (intern hook)))
      (org-generate-1 t heading interactivep)
      (dolist (hook after)
        (funcall (intern hook)))
      (when interactivep
        (dired root)))))

;;;###autoload
(defun org-generate (target)
  "Generate files using the Org template named TARGET.
When invoked interactively, confirm each overwrite and skip declined files.
When called from Lisp, signal `file-already-exists' for existing files."
  (interactive
   (let ((candidates (org-generate-candidate)))
     (unless candidates
       (user-error "No templates found in %s" org-generate-file))
     (list (completing-read "Generate: " candidates nil t))))
  (let ((directory default-directory)
        (interactivep (called-interactively-p 'any)))
    (with-current-buffer (org-generate-file-buffer)
      (save-restriction
        (widen)
        (let ((heading (cdr (assoc target (org-generate--templates)))))
          (unless heading
            (user-error "Template %s is not defined in %s" target org-generate-file))
          (if org-generate-with-export-as-org
              (let* ((marker (make-temp-name "org-generate-"))
                     (exported (org-generate--export-string-as-org
                                (org-generate--create-string-for-export heading marker))))
                (with-temp-buffer
                  (insert exported)
                  (let ((org-inhibit-startup t))
                    (org-mode))
                  (setq heading (org-generate--exported-heading marker))
                  (unless heading
                    (user-error "Template %s is missing from Org export" target))
                  (org-generate--run heading directory interactivep)))
            (org-generate--run heading directory interactivep)))))))

(provide 'org-generate)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; org-generate.el ends here
