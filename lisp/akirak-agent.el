;;; akirak-agent.el --- Common infrastructure for agents -*- lexical-binding: t -*-

;; Copyright (C) 2026 Akira Komamura

;; Author: Akira Komamura <akira.komamura@gmail.com>
;; Version: 0.1
;; URL: https://github.com/akirak/emacs-config

;; This file is not part of GNU Emacs.

;;; License:

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This library provides generic support for coding agents.

;;; Code:

(require 'akirak-transient)
(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'vc-git)

(defcustom akirak-agent-skills-dir ".agents/skills"
  "Default relative path for a project-local skill directory."
  :type '(choice string
                 (repeat string))
  :group 'akirak)

(defcustom akirak-agent-global-skills-dir "~/.agents/skills/"
  ""
  :type 'directory
  :group 'akirak)

(defcustom akirak-agent-plugins-dir "~/.config/agents/plugins"
  "Directory containing plugins shared by coding agents."
  :type 'directory
  :group 'akirak)

(defun akirak-agent-plugin-dirs ()
  "Return the plugin directories in `akirak-agent-plugins-dir'."
  (let ((dir (expand-file-name akirak-agent-plugins-dir))
        result)
    (when (file-directory-p dir)
      (dolist (file (directory-files dir t directory-files-no-dot-files-regexp))
        (when (file-directory-p file)
          (push file result))))
    (nreverse result)))

(defun akirak-agent--plugin-description (plugin-dir)
  "Return the description of the plugin in PLUGIN-DIR."
  (let ((manifest (expand-file-name ".claude-plugin/plugin.json" plugin-dir)))
    (when (file-readable-p manifest)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents manifest)
          (let ((description (alist-get 'description
                                        (json-parse-buffer :object-type 'alist))))
            (and (stringp description) description)))))))

(defclass akirak-agent-plugin-dirs-variable (akirak-transient-variable)
  ((multi-value :initform 'repeat)
   (prompt :initarg :prompt :initform "Select plugins: "))
  "Transient infix for selecting multiple agent plugin directories.")

(cl-defmethod transient-infix-read ((obj akirak-agent-plugin-dirs-variable))
  (let* ((plugindir (expand-file-name akirak-agent-plugins-dir))
         (dirs (akirak-agent-plugin-dirs))
         (names (mapcar #'file-name-nondirectory dirs))
         (descriptions (mapcar (lambda (dir)
                                 (cons (file-name-nondirectory dir)
                                       (akirak-agent--plugin-description dir)))
                               dirs))
         (initial (when-let* ((value (oref obj value)))
                    (mapconcat (lambda (dir)
                                 (file-name-nondirectory
                                  (directory-file-name dir)))
                               value ","))))
    (unless dirs
      (user-error "No plugins found in %s" plugindir))
    (cl-labels
        ((annotator (candidate)
           (when-let* ((description (cdr (assoc candidate descriptions))))
             (concat " " description)))
         (completion (string pred action)
           (if (eq action 'metadata)
               (cons 'metadata
                     (list (cons 'category 'agent-plugin)
                           (cons 'annotation-function #'annotator)))
             (complete-with-action action names string pred))))
      (mapcar (lambda (name)
                (expand-file-name name plugindir))
              (completing-read-multiple (oref obj prompt)
                                        #'completion nil t initial)))))

(cl-defmethod transient-infix-value ((obj akirak-agent-plugin-dirs-variable))
  (when-let* ((dirs (oref obj value)))
    (mapcan (lambda (dir)
              (list "--plugin-dir" dir))
            dirs)))

(cl-defmethod transient-format-value ((obj akirak-agent-plugin-dirs-variable))
  (concat
   (propertize "[" 'face 'transient-inactive-value)
   (propertize
    (mapconcat (lambda (dir)
                 (file-name-nondirectory (directory-file-name dir)))
               (oref obj value)
               ",")
    'face 'transient-value)
   (propertize "]" 'face 'transient-inactive-value)))

(defun akirak-agent--yaml-unquote (value)
  "Return VALUE with the quotes of a quoted YAML scalar removed."
  (cond
   ((string-match "\\`\"\\(.*\\)\"\\'" value)
    (thread-last (match-string 1 value)
      (string-replace "\\\"" "\"")
      (string-replace "\\\\" "\\")))
   ((string-match "\\`'\\(.*\\)'\\'" value)
    (string-replace "''" "'" (match-string 1 value)))
   (t value)))

(defun akirak-agent-parse-yaml-header ()
  "Parse YAML front matter in the current buffer into an alist.

The function expects the buffer to begin with a Markdown-style front
matter block delimited by lines containing only `---'.  Each non-empty
line inside the block must be a simple `key: value' pair.  Values that
are wrapped in single or double quotes are unquoted.  The returned
alist uses interned symbols as keys."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward
           "\\`---[ \t]*\n\\(\\(?:.*\n\\)*?\\)---[ \t]*\\(?:\n\\|\\'\\)"
           nil t)
      (let (alist)
        (dolist (line (split-string (match-string 1) "\n" t))
          (when (string-match "\\`\\([^:#[:space:]][^:]*\\):[ \t]*\\(.*\\)\\'" line)
            (push (cons (intern (match-string 1 line))
                        (akirak-agent--yaml-unquote (match-string 2 line)))
                  alist)))
        (nreverse alist)))))

(defun akirak-agent--skill-metadata (skills-dir)
  "Return metadata for a skill in SKILL-DIR."
  (let ((skill-file (file-name-concat skills-dir "SKILL.md")))
    (when (file-readable-p skill-file)
      (with-temp-buffer
        (insert-file-contents skill-file)
        (akirak-agent-parse-yaml-header)))))

(cl-defun akirak-agent--skills (root-dir &optional skills-dir
                                         &key extra-skills-dir)
  "Return skills in PROJECT-ROOT using CONVENTIONS.

Each element is of the form (NAME . METADATA)."
  (let ((skills-dirs (ensure-list (or skills-dir akirak-agent-skills-dir)))
        (cwd (if (string-prefix-p (expand-file-name (file-name-as-directory root-dir))
                                  (expand-file-name default-directory))
                 default-directory
               root-dir))
        (extra-skills-dir (or extra-skills-dir
                              akirak-agent-global-skills-dir))
        result)
    (catch 'find-dir
      (while t
        (dolist (absdir (mapcar `(lambda (relative)
                                   (file-name-concat ,cwd relative))
                                skills-dirs))
          (when (file-directory-p absdir)
            (setq result (append result (akirak-agent--skills-in-dir absdir)))))
        (when (file-equal-p cwd root-dir)
          (throw 'find-dir t))
        (setq cwd (file-name-parent-directory cwd))))
    (when (and extra-skills-dir
               (file-directory-p extra-skills-dir))
      (setq result (append result (akirak-agent--skills-in-dir extra-skills-dir))))
    result))

(defun akirak-agent--skills-in-dir (skills-dir)
  (let (results)
    (dolist (skill-dir (directory-files skills-dir 'full "^[A-Za-z0-9]" 'nosort))
      (when (file-exists-p (file-name-concat skill-dir "SKILL.md"))
        (push (let* ((metadata (akirak-agent--skill-metadata skill-dir))
                     (name (or (alist-get 'name metadata)
                               (file-name-base skill-dir))))
                (cons name metadata))
              results)))
    results))

(cl-defun akirak-agent-complete-skill (prompt &optional root-dir &key skills-dir)
  "Complete a skill name in PROJECT-ROOT with PROMPT.

CONVENTIONS controls the relative path to the skills directory.  It may
be nil, a relative path string, or a list of relative path components."
  (let* ((root-dir (or root-dir (vc-git-root default-directory)))
         (skills (akirak-agent--skills root-dir skills-dir))
         (candidates (mapcar #'car skills)))
    (unless candidates
      (user-error "No skills found in %s" root-dir))
    (cl-labels
        ((annotator (candidate)
           (if-let* ((metadata (assoc candidate skills))
                     (description (alist-get 'description (cdr metadata))))
               (concat " " description)
             ""))
         (completion (string pred action)
           (if (eq action 'metadata)
               (cons 'metadata
                     (list (cons 'category 'agent-skill)
                           (cons 'annotation-function #'annotator)))
             (complete-with-action action candidates string pred))))
      (completing-read prompt #'completion nil t))))

(defun akirak-agent--default-skills-directory ()
  "Return the default directory for project-local skills."
  (let ((root (or (vc-git-root default-directory)
                  (expand-file-name default-directory))))
    (apply #'file-name-concat root (ensure-list akirak-agent-skills-dir))))

(defun akirak-agent--yaml-quote (string)
  "Return STRING as a double-quoted YAML scalar."
  (format "\"%s\""
          (thread-last string
            (string-replace "\\" "\\\\")
            (string-replace "\"" "\\\""))))

(defun akirak-agent--skill-title (name)
  "Return a display title derived from skill NAME."
  (capitalize (replace-regexp-in-string "[-_.]+" " " name)))

;;;###autoload
(defun akirak-agent-init-skill (directory name description short-description)
  "Initialize a new agent skill in DIRECTORY.

The skill is created as DIRECTORY/NAME, holding SKILL.md with a YAML
front matter block and an `agents/openai.yaml' manifest for Codex.  NAME
must be a slug, because it becomes both the directory name and the name
that agents use to invoke the skill.  SHORT-DESCRIPTION is an imperative
phrase, such as `Initialize Dependabot for a repository'.  When it is
empty, a title derived from NAME is used instead, and the manifest
prompt invokes the skill without a clause.

Return the created skill directory."
  (interactive
   (let* ((directory (read-directory-name
                      "Skills directory: "
                      (akirak-agent--default-skills-directory)))
          (name (string-trim (read-string "Skill name: ")))
          (description (string-trim (read-string "Description: ")))
          (short-description (string-trim (read-string "Short description: "))))
     (list directory name description short-description)))
  (unless (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9._-]*\\'" name)
    (user-error "Invalid skill name %s: use letters, digits, dots, dashes, and underscores"
                name))
  (when (string-empty-p description)
    (user-error "A skill needs a description, because agents select skills by it"))
  (let* ((skill-dir (file-name-concat (expand-file-name directory) name))
         (skill-file (file-name-concat skill-dir "SKILL.md"))
         (title (akirak-agent--skill-title name))
         (given-short-description (string-trim short-description))
         (short-description (if (string-empty-p given-short-description)
                                title
                              given-short-description))
         (clause (string-remove-suffix "." given-short-description))
         (default-prompt (if (string-empty-p clause)
                             (format "Use $%s." name)
                           (format "Use $%s to %s%s."
                                   name
                                   (downcase (substring clause 0 1))
                                   (substring clause 1))))
         (copyright (format "Copyright (C) %s %s"
                            (format-time-string "%Y")
                            (if (string-empty-p user-full-name)
                                (getenv "USER")
                              user-full-name))))
    (when (file-exists-p skill-dir)
      (user-error "Skill directory already exists: %s" skill-dir))
    (make-directory (file-name-concat skill-dir "agents") t)
    ;; REUSE-IgnoreStart
    (with-temp-file skill-file
      (insert (format (concat "---\n"
                              "name: %s\n"
                              "description: %s\n"
                              "metadata:\n"
                              "  short-description: %s\n"
                              "---\n\n")
                      name
                      (akirak-agent--yaml-quote description)
                      (akirak-agent--yaml-quote short-description))
              (format "<!-- %s\nSPDX-License-Identifier: GPL-3.0-or-later\n-->\n\n"
                      copyright)
              (format "# %s\n\n## Workflow\n\n1. \n" title)))
    (with-temp-file (file-name-concat skill-dir "agents" "openai.yaml")
      (insert (format (concat "# %s\n"
                              "# SPDX-License-Identifier: GPL-3.0-or-later\n"
                              "interface:\n"
                              "  display_name: %s\n"
                              "  short_description: %s\n"
                              "  default_prompt: %s\n"
                              "\n"
                              "policy:\n"
                              "  allow_implicit_invocation: true\n")
                      copyright
                      (akirak-agent--yaml-quote title)
                      (akirak-agent--yaml-quote short-description)
                      (akirak-agent--yaml-quote default-prompt))))
    ;; REUSE-IgnoreEnd
    (find-file skill-file)
    (goto-char (point-max))
    (forward-line -1)
    (end-of-line)
    (message "Created skill %s" skill-dir)
    skill-dir))

(provide 'akirak-agent)
;;; akirak-agent.el ends here
