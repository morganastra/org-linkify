;;; org-linkify.el --- Intelligently create Org-mode links from text and URLs -*- lexical-binding: t -*-

;; Copyright (C) 2023-2026 Morgan Astra

;; Author: Morgan Astra <morganastra@proton.me>

;; Version: 1.0.0
;; Homepage: https://github.com/morganastra/org-linkify
;; Package-Requires: ((emacs "25.1") (org "9.0"))
;; Keywords: org-mode, links, convenience

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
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

;; Insert Org-mode links intelligently.

;; Bind to a key and invoke on some text you would like to linkify
;; When called on a region containing text and a URL, creates a link with
;; the text as description and the URL as target.
;; When called on text without a URL, prompts for a URL.
;; When called on just a URL, uses the last path element as description.

;;; Code:

(require 'org)
(require 'url-parse)

;;;###autoload
(defun org-linkify-dwim ()
  "Insert an Org-mode link intelligently.
When called on a region containing text and a URL, create a link with
the text as description and the URL as target.
When called on text without a URL, prompt for a URL.
When called on just a URL, use the last path element as description."
  (interactive)
  (let* ((region-active (use-region-p))
         (beg (if region-active (region-beginning) (line-beginning-position)))
         (end (if region-active (region-end) (line-end-position)))
         (text (string-trim (buffer-substring-no-properties beg end)))
         (url (org-linkify-dwim--extract-url text))
         description)

    (cond
     ;; Empty input = nothing to do
     ((string-empty-p text)
      (message "org-linkify-dwim: No text found in region or line")
      nil)

     (t
      (cond
       ;; URL is in text
       (url
        (setq text (org-linkify-dwim--remove-url text url))
        (setq description (if (string-empty-p text)
                              (org-linkify-dwim--last-path-element url)
                            text)))

       ;; No URL found, prompt for one
       (t
        (setq description text)
        (setq url (read-string "URL: "))))

      ;; Insert the link
      (delete-region beg end)
      (insert (format "[[%s][%s]]" url description))))))

(defun org-linkify-dwim--extract-url (text)
  "Extract first URL from TEXT.
Returns the URL string or nil if no URL found.
Supports protocols: http, https, ftp, file, mailto, news."
  (let ((url-regexp
         (concat
          "\\b\\(https?\\|ftp\\|file\\|mailto\\|news\\):"
          "\\(?:\\/\\/[-a-zA-Z0-9@:%._\\+~#=]\\{1,256\\}\\.[a-zA-Z]\\{2,6\\}\\|"
          "[-a-zA-Z0-9@:%._\\+~#=]\\)"
          "*\\(?:\\/[-a-zA-Z0-9@:%_\\+.~#?&//=]*\\)?\\b")))
    (when (string-match url-regexp text)
      (match-string 0 text))))

(defun org-linkify-dwim--remove-url (text url)
  "Remove URL from TEXT and clean up whitespace.
Also handles quoted strings by removing the quotes.
Multiple consecutive spaces after URL removal are normalized to a single space."
  (let ((result (string-trim
                 (replace-regexp-in-string
                  (regexp-quote url)
                  ""
                  text))))
    ;; Normalize whitespace: replace multiple spaces/tabs with single space
    (setq result (replace-regexp-in-string "[ \t]+" " " result))
    ;; Remove surrounding quotes if they exist
    (if (and (>= (length result) 2)
             (string= (substring result 0 1) "\"")
             (string= (substring result -1) "\""))
        (substring result 1 -1)
      result)))

(defun org-linkify-dwim--last-path-element (url)
  "Extract last non-empty path element from URL.
If no path element found, return the URL itself."
  (let* ((parsed-url (url-generic-parse-url url))
         (path (url-filename parsed-url)))
    (if (and path (> (length path) 0))
        (let* ((cleaned-path (if (string-match "[?#]" path)
                                 (substring path 0 (match-beginning 0))
                               path))
               (elements (split-string cleaned-path "/" t)))
          (if elements
              (car (last elements))
            url))
      url)))

(provide 'org-linkify)

;;; org-linkify.el ends here
