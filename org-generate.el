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

(defun org-generate--read-headings (&optional granularity)
  "Parse the top-level headlines in the current buffer.
GRANULARITY is passed to `org-element-parse-buffer' and defaults to `element'."
  (save-restriction
    (widen)
    (org-generate--child-headings (org-element-parse-buffer (or granularity 'element)))))

(defun org-generate--templates (&optional granularity)
  "Return an alist of template names and headlines in the current buffer.
GRANULARITY is as for `org-generate--read-headings'."
  (cl-loop for category in (org-generate--read-headings granularity)
           for name = (org-element-property :raw-value category)
           append (cl-loop for heading in (org-generate--child-headings category)
                           collect (cons (concat name "/"
                                                 (org-element-property :raw-value heading))
                                         heading))))

(defun org-generate--template-names ()
  "Return the unique template names in the current buffer.
Parse only headlines, since names do not need sections or source blocks."
  (delete-dups (mapcar #'car (org-generate--templates 'headline))))

(defun org-generate-get-heading ()
  "Return the top-level headlines in the template file."
  (with-current-buffer (org-generate-file-buffer)
    (org-generate--read-headings)))

(defun org-generate-candidate ()
  "Return the template names available for completion."
  (with-current-buffer (org-generate-file-buffer)
    (org-generate--template-names)))

(defun org-generate-search-heading (queue)
  "Return the headline matching template name QUEUE."
  (with-current-buffer (org-generate-file-buffer)
    (cdr (assoc queue (org-generate--templates)))))

(defun org-generate--select-heading (target)
  "Return the one headline matching TARGET in the current Org buffer."
  (let ((matches (cl-remove-if-not
                  (lambda (entry) (equal (car entry) target))
                  (org-generate--templates))))
    (cond ((null matches)
           (user-error "Template %s is not defined in %s" target org-generate-file))
          ((cdr matches)
           (user-error "Template name is ambiguous: %s" target))
          (t (cdar matches)))))

(defun org-generate--create-string-for-export (heading marker)
  "Return the Org text needed to export HEADING.
Include its subtree, the parent heading and its section, and the file preamble.
Insert MARKER as a keyword on the line before HEADING."
  (let* ((start (org-element-property :begin heading))
         (end (org-element-property :end heading))
         (parent (org-element-property :parent heading))
         (first-child (car (org-generate--child-headings parent)))
         (data (org-element-property :parent parent))
         (first-category (car (org-generate--child-headings data))))
    (concat
     (buffer-substring-no-properties
      (point-min) (org-element-property :begin first-category))
     (buffer-substring-no-properties
      (org-element-property :begin parent) (org-element-property :begin first-child))
     ;; Anything between HEADING and its contents would detach a property
     ;; drawer that is only produced by Org export.
     "\n#+ORG_GENERATE_TARGET: " marker "\n"
     (buffer-substring-no-properties start end))))

(defvar org-export-with-properties)
(defun org-generate--export-string-as-org (string)
  "Export STRING as Org, including properties."
  (require 'ox-org)
  (let ((org-export-with-properties t))
    (org-export-string-as string 'org t)))

(defun org-generate--exported-heading (marker)
  "Find the headline following MARKER in the exported Org buffer."
  (let* ((data (org-element-parse-buffer 'element))
         (position (org-element-map data 'keyword
                     (lambda (keyword)
                       (when (and (equal (org-element-property :key keyword)
                                         "ORG_GENERATE_TARGET")
                                  (equal (org-element-property :value keyword) marker))
                         (org-element-property :begin keyword)))
                     nil t)))
    (when position
      (org-element-map data 'headline
        (lambda (heading)
          (when (> (org-element-property :begin heading) position)
            heading))
        nil t))))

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

(defun org-generate--output-path (name directory title)
  "Resolve rendered NAME under DIRECTORY, reporting errors for TITLE."
  (let* ((relative (if (memq system-type '(ms-dos windows-nt))
                       (subst-char-in-string ?\\ ?/ name)
                     name))
         (components (split-string relative "/" t)))
    (when (string-blank-p name)
      (user-error "Empty output name for heading %s" title))
    (when (or (file-name-absolute-p relative)
              (string-prefix-p "~" relative)
              (and (memq system-type '(ms-dos windows-nt))
                   (string-match-p "[<>:\"|?*]" relative))
              (string-match-p "[[:cntrl:]]" relative)
              (member ".." components)
              (not (cl-remove "." components :test #'equal)))
      (user-error "Invalid relative output path for %s: %S" title name))
    (let ((path (directory-file-name (expand-file-name relative directory))))
      (unless (string-prefix-p directory path)
        (user-error "Output path is outside its parent for %s: %S" title name))
      path)))

(defun org-generate--outputs (heading directory)
  "Render HEADING and its children relative to DIRECTORY.
Return an alist of absolute paths and rendered contents.
A nil value marks a directory."
  (let* ((title (org-element-property :raw-value heading))
         (name (mustache-render title org-generate-mustache-info))
         (path (org-generate--output-path name directory title))
         (children (org-generate--child-headings heading)))
    (cond
     ((string-suffix-p "/" name)
      (cons (cons path nil)
            (cl-mapcan (lambda (child)
                         (org-generate--outputs child (file-name-as-directory path)))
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

(defun org-generate--collect-outputs (root heading directory)
  "Collect and check the outputs for HEADING under DIRECTORY.
If ROOT is non-nil, use only the children of HEADING."
  (let* ((outputs (if root
                       (cl-mapcan (lambda (child)
                                    (org-generate--outputs child directory))
                                  (org-generate--child-headings heading))
                     (org-generate--outputs heading directory)))
         (fold-case (and (fboundp 'file-name-case-insensitive-p)
                         (file-name-case-insensitive-p directory)))
         (key (if fold-case #'downcase #'identity))
         (paths (make-hash-table :test 'equal))
         result)
    (dolist (output outputs)
      (let* ((file (car output))
             (normalized (funcall key file))
             (other (gethash normalized paths)))
        (cond
         ((not other)
          (puthash normalized output paths)
          (push output result))
         ((or (cdr other) (cdr output))
          (user-error "Conflicting outputs for %s" file)))))
    (dolist (output result)
      (let ((parent (file-name-directory (car output))))
        (while (not (equal parent directory))
          (let ((entry (gethash (funcall key (directory-file-name parent)) paths)))
            (when (cdr entry)
              (user-error "Output file is also a parent directory: %s" (car entry))))
          (setq parent (file-name-directory (directory-file-name parent))))))
    (nreverse result)))

(defun org-generate--check-output (file directory directoryp)
  "Validate FILE and its parents under DIRECTORY, from the root down.
If DIRECTORYP is nil, return the attributes of an existing regular file."
  (let ((parent (file-name-directory file)))
    (unless (equal parent directory)
      (org-generate--check-output (directory-file-name parent) directory t)))
  (cond
   ((file-symlink-p file)
    (user-error "Output path is a symbolic link: %s" file))
   ((not (file-exists-p file)) nil)
   (directoryp
    (unless (file-directory-p file)
      (user-error "Output path is not a directory: %s" file))
    nil)
   ((file-regular-p file) (file-attributes file 'integer))
   (t (user-error "Output path is not a regular file: %s" file))))

(defun org-generate--file-version (attributes)
  "Return the identity and modification times from file ATTRIBUTES."
  (when attributes
    (list (file-attribute-inode-number attributes)
          (file-attribute-device-number attributes)
          (file-attribute-modification-time attributes)
          (file-attribute-status-change-time attributes))))

(defun org-generate--check-file-version (file directory previous)
  "Check that FILE under DIRECTORY still matches attributes PREVIOUS."
  (unless (equal (org-generate--file-version
                  (org-generate--check-output file directory nil))
                 (org-generate--file-version previous))
    (signal 'file-already-exists (list "Output file changed during generation" file))))

(defun org-generate--write-output (file contents directory previous)
  "Write CONTENTS to FILE under DIRECTORY.
If PREVIOUS holds the attributes of an approved existing file, replace it."
  (org-generate--check-file-version file directory previous)
  (make-directory (file-name-directory file) t)
  (with-temp-buffer
    (insert contents)
    (if (not previous)
        (write-region nil nil file nil 'silent nil 'excl)
      ;; Replace the directory entry rather than updating a hard-linked inode.
      (unless (file-writable-p file)
        (user-error "Output file is not writable: %s" file))
      (let ((mode (file-modes file))
            (temp (make-temp-file
                   (expand-file-name ".org-generate-" (file-name-directory file)))))
        (unwind-protect
            (progn
              (write-region nil nil temp nil 'silent)
              (when mode (set-file-modes temp (logand mode #o777)))
              (org-generate--check-file-version file directory previous)
              (rename-file temp file t)
              (setq temp nil))
          (when temp (delete-file temp))))))
  (when org-generate-show-save-message
    (message "[org-generate] Saved: %s" file)))

(defun org-generate-1 (root heading &optional confirm-overwrite)
  "Generate files from HEADING or only its children if ROOT is non-nil.
If CONFIRM-OVERWRITE is non-nil, ask before replacing each existing file."
  (let* ((directory (file-name-as-directory (file-truename default-directory)))
         (outputs (org-generate--collect-outputs root heading directory))
         (checked
          (mapcar (lambda (output)
                    (cons output (org-generate--check-output
                                  (car output) directory (null (cdr output)))))
                  outputs))
         approved)
    ;; Finish validation and collect all decisions before touching the tree.
    (dolist (entry checked)
      (let ((file (caar entry))
            (exists (cdr entry)))
        (when (and exists (not confirm-overwrite))
          (signal 'file-already-exists (list "Output file already exists" file)))
        (when (or (not exists) (y-or-n-p (format "Overwrite %s? " file)))
          (push entry approved))))
    (dolist (entry (nreverse approved))
      (let ((file (caar entry))
            (contents (cdar entry)))
        (if contents
            (org-generate--write-output file contents directory (cdr entry))
          (org-generate--check-output file directory t)
          (make-directory file t))))))

(defun org-generate--root (pos directory)
  "Read the output root at POS, prompting from DIRECTORY when needed."
  (let* ((configured (org-entry-get pos "org-generate-root"))
         (configured (if (and configured (string-prefix-p "\"" configured))
                         (car (split-string-and-unquote configured))
                       (and configured (org-entry-restore-space configured))))
         (root (file-name-as-directory
                (expand-file-name
                 (or org-generate-root
                     (unless (or (null configured) (string-blank-p configured)) configured)
                     (read-directory-name "Generate root: " directory directory t))))))
    (unless (file-directory-p root)
      (user-error "Output root is not a directory: %s" root))
    root))

(defun org-generate--read-variables (pos)
  "Return supplied or prompted Mustache values for the template at POS."
  (or org-generate-mustache-info
      (org-generate--hash-table-from-alist
       (mapcar (lambda (var)
                 (cons (if (eq mustache-key-type 'keyword)
                           (intern (concat ":" var))
                         var)
                       (read-string (format "%s: " var))))
               (delete-dups (org-entry-get-multivalued-property
                             pos "org-generate-variable"))))))

(defun org-generate--run (heading directory interactivep)
  "Generate from HEADING, using DIRECTORY as the initial root prompt location.
If INTERACTIVEP is non-nil, confirm overwrites and display the output in Dired."
  (let* ((pos (org-element-property :begin heading))
         (root (org-generate--root pos directory))
         (before (org-entry-get-multivalued-property pos "org-generate-before-hook"))
         (after (org-entry-get-multivalued-property pos "org-generate-after-hook"))
         (default-directory root)
         (org-generate-mustache-info (org-generate--read-variables pos)))
    (dolist (hook before)
      (funcall (intern hook)))
    (org-generate-1 t heading interactivep)
    (dolist (hook after)
      (funcall (intern hook)))
    (when interactivep
      (dired root))))

(defun org-generate--read-target (prompt candidates)
  "Read a template name using PROMPT and CANDIDATES."
  (unless candidates
    (user-error "No templates found in %s" org-generate-file))
  (completing-read prompt candidates nil t))

(defun org-generate--with-literal-template (function)
  "Call FUNCTION in a fresh Org buffer with the current template text."
  (let* ((template (expand-file-name org-generate-file))
         (visiting (get-file-buffer template)))
    (with-temp-buffer
      (setq default-directory (file-name-directory template))
      (if visiting
          (insert (with-current-buffer visiting
                    (save-restriction
                      (widen)
                      (buffer-substring-no-properties (point-min) (point-max)))))
        (insert-file-contents template))
      (let ((org-inhibit-startup t))
        (delay-mode-hooks (org-mode)))
      (funcall function))))

(defun org-generate--literal-plan (target)
  "Return (ROOT . OUTPUTS) for the literal Org template named TARGET."
  (let ((prompt-directory default-directory))
    (org-generate--with-literal-template
     (lambda ()
       (let* ((heading (org-generate--select-heading target))
              (pos (org-element-property :begin heading))
              (root (org-generate--root pos prompt-directory))
              (directory (file-name-as-directory (file-truename root)))
              (default-directory directory)
              (org-generate-mustache-info (org-generate--read-variables pos))
              (outputs (org-generate--collect-outputs t heading directory)))
         (dolist (output outputs)
           (org-generate--check-output (car output) directory (null (cdr output))))
         (cons directory outputs))))))

;;;###autoload
(defun org-generate-plan (target)
  "Return the literal output plan for template TARGET without writing files.
Each entry is (ABSOLUTE-PATH . CONTENTS); nil contents denote a directory.
Existing regular files are allowed in the plan.  Invalid paths signal errors.
This function does not run Org export or generation hooks."
  (cdr (org-generate--literal-plan target)))

;;;###autoload
(defun org-generate-preview (target)
  "Preview the paths from the literal Org template TARGET.
Do not run Org export or generation hooks, or write files."
  (interactive
   (list (org-generate--read-target
          "Preview: "
          (org-generate--with-literal-template #'org-generate--template-names))))
  (let* ((plan (org-generate--literal-plan target))
         (directory (car plan))
         (outputs (cdr plan)))
    (with-help-window "*Org Generate Preview*"
      (princ (format "Template: %s\nOutput root: %s\n\n" target directory))
      (princ "Literal Org preview (export and generation hooks are skipped).\n\n")
      (if outputs
          (dolist (output outputs)
            (let* ((file (car output))
                   (name (file-relative-name file directory)))
              (princ (format "%-17s %s\n"
                             (cond ((null (cdr output)) "Directory")
                                   ((file-exists-p file) "Would overwrite")
                                   (t "New file"))
                             (if (cdr output) name (file-name-as-directory name))))))
        (princ "No output headings found.\n")))))

;;;###autoload
(defun org-generate (target)
  "Generate files using the Org template named TARGET.
When invoked interactively, confirm each overwrite and skip declined files.
When called from Lisp, signal `file-already-exists' for existing files."
  (interactive (list (org-generate--read-target "Generate: " (org-generate-candidate))))
  (let ((directory default-directory)
        (interactivep (called-interactively-p 'any)))
    (with-current-buffer (org-generate-file-buffer)
      (save-restriction
        (widen)
        (let ((heading (org-generate--select-heading target)))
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
