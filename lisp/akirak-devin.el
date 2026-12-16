;;; akirak-devin.el --- Integration with Devin CLI -*- lexical-binding: t -*-

;; Copyright (C) 2026 Akira Komamura

;; Author: Akira Komamura <akira.komamura@gmail.com>
;; Version: 0.1
;; URL: https://github.com/akirak/emacs-config
;; SPDX-License-Identifier: GPL-3.0-or-later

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

;; Integration with the Devin CLI coding agent.

;;; Code:

(require 'akirak-agent)
(require 'akirak-shell)

(defcustom akirak-devin-executable "devin"
  "Path to the devin executable."
  :type 'file)

(defvar akirak-devin-directory nil)

(defvar akirak-devin-plugins nil)

(transient-define-infix akirak-devin-set-plugins ()
  :class 'akirak-agent-plugin-dirs-variable
  :variable 'akirak-devin-plugins
  :description "Plugins")

;;;###autoload (autoload 'akirak-devin-transient "akirak-devin" nil 'interactive)
(transient-define-prefix akirak-devin-transient ()
  "Start a Devin session in the current project."
  ["Options"
   ("-P" akirak-devin-set-plugins)]
  ["Interactive sessions"
   ("d" "Open interactive shell" akirak-devin-open-shell)]
  (interactive)
  (setq akirak-devin-directory (akirak-shell-project-directory))
  (transient-setup 'akirak-devin-transient))

(cl-defun akirak-devin-open-shell (&key subcommand args)
  (interactive)
  (let ((root akirak-devin-directory))
    (akirak-shell-eat-new
     :dir root
     :command (append (list akirak-devin-executable)
                      (ensure-list subcommand)
                      (transient-args 'akirak-devin-transient)
                      args))))

(defun akirak-devin-buffer-status (buffer)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))

      (if (string-match-p (rx bol "↑↓ select · ↵ confirm · esc cancel")
                          (buffer-substring-no-properties
                           (line-beginning-position 1)
                           (line-end-position 1)))
          'prompt
        (pcase (buffer-substring-no-properties
                (line-beginning-position -4)
                (line-end-position -4))
          ((rx "% remaining")
           'fresh)
          ((rx bol " Changes are unstaged and uncommitted.")
           'done)
          ((guard (string-match-p
                   (rx bol "❭ Ask Devin to build features, fix bugs, or work")
                   (buffer-substring-no-properties
                    (line-beginning-position -1)
                    (line-end-position -1))))
           'done))))))

(provide 'akirak-devin)
;;; akirak-devin.el ends here
