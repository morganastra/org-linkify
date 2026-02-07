;; test-org-linkify.el --- Intelligently create Org-mode links from text and URLs -*- lexical-binding: t -*-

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

;; ERT tests for org-linkify-dwim functionality

;;; Code:

(require 'ert)
(require 'org)
(require 'url-parse)

(load-file "./org-linkify.el")

(ert-deftest test-org-linkify-dwim-extract-url ()
  "Test URL extraction from text."
  (should (string= (org-linkify-dwim--extract-url "https://example.com")
                   "https://example.com"))
  (should (string= (org-linkify-dwim--extract-url "Visit http://site.org/path")
                   "http://site.org/path"))
  (should (string= (org-linkify-dwim--extract-url "Text ftp://host/file.txt more")
                   "ftp://host/file.txt"))
  (should (string= (org-linkify-dwim--extract-url "mailto:user@example.com")
                   "mailto:user@example.com"))
  (should (string= (org-linkify-dwim--extract-url "news:group.name")
                   "news:group.name"))
  (should (string= (org-linkify-dwim--extract-url "file:///home/user/file")
                   "file:///home/user/file"))
  (should (string= (org-linkify-dwim--extract-url "Visit https://example.com and http://other.org")
                   "https://example.com"))
  (should (null (org-linkify-dwim--extract-url "Just plain text")))
  (should (null (org-linkify-dwim--extract-url "example.com"))) ; No scheme
  (should (null (org-linkify-dwim--extract-url ""))))

(ert-deftest test-org-linkify-dwim-remove-url ()
  "Test URL removal from text."
  (should (string= (org-linkify-dwim--remove-url
                    "Title https://example.com" "https://example.com")
                   "Title"))
  (should (string= (org-linkify-dwim--remove-url
                    "https://example.com Title" "https://example.com")
                   "Title"))
  (should (string= (org-linkify-dwim--remove-url
                    "\"Quoted Title\" https://example.com" "https://example.com")
                   "Quoted Title"))
  (should (string= (org-linkify-dwim--remove-url
                    "https://example.com \"Quoted Title\"" "https://example.com")
                   "Quoted Title"))
  (should (string= (org-linkify-dwim--remove-url
                    "Text before http://site.org text after" "http://site.org")
                   "Text before text after"))
  (should (string= (org-linkify-dwim--remove-url
                    "https://example.com" "https://example.com")
                   ""))
  (should (string= (org-linkify-dwim--remove-url
                    "   Extra spaces   https://site.com   " "https://site.com")
                   "Extra spaces"))
  (should (string= (org-linkify-dwim--remove-url
                    "\"Title\"" "https://example.com")
                   "Title")))

(ert-deftest test-org-linkify-dwim-last-path-element ()
  "Test extraction of last path element from URL."
  (should (string= (org-linkify-dwim--last-path-element
                    "https://example.com/path/to/file.txt")
                   "file.txt"))
  (should (string= (org-linkify-dwim--last-path-element
                    "https://www.seangoedecke.com/how-i-estimate-work/")
                   "how-i-estimate-work"))
  (should (string= (org-linkify-dwim--last-path-element
                    "https://example.com/")
                   "https://example.com/")) ; No path element
  (should (string= (org-linkify-dwim--last-path-element
                    "https://example.com")
                   "https://example.com")) ; No path
  (should (string= (org-linkify-dwim--last-path-element
                    "http://site.org/path/with/trailing/slash/")
                   "slash"))
  (should (string= (org-linkify-dwim--last-path-element
                    "ftp://server/dir/file.tar.gz")
                   "file.tar.gz"))
  (should (string= (org-linkify-dwim--last-path-element
                    "file:///home/user/document.pdf")
                   "document.pdf")))

(ert-deftest test-org-linkify-dwim-last-path-element-strip ()
  "Strip query params and fragments from last path element"
  (should (string= (org-linkify-dwim--last-path-element
                    "https://example.com/path#fragment")
                   "path"))
  (should (string= (org-linkify-dwim--last-path-element
                    "https://example.com/path?query=param")
                   "path")))

(ert-deftest test-org-linkify-dwim-mailto ()
  "Test extraction of email address as description from mailto"
  (should (string= (org-linkify-dwim--last-path-element
                    "mailto:user@example.com")
                   "user@example.com")))

(defmacro with-org-test-buffer (&rest body)
  "Create a temporary Org buffer and execute BODY."
  `(with-temp-buffer
     (org-mode)
     ,@body))

(defmacro with-mock-input (input &rest body)
  "Mock `read-string' to return INPUT during BODY execution."
  `(cl-letf (((symbol-function 'read-string)
              (lambda (&rest _args) ,input)))
     ,@body))

(defmacro with-region (start end &rest body)
  "Set region from START to END and execute BODY."
  `(progn
     (goto-char ,start)
     (push-mark ,end t t)
     ,@body))

(ert-deftest test-org-linkify-dwim-integration-url-first ()
  "Test main function with URL first in line."
  (with-org-test-buffer
   (insert "https://example.com Title text\n")
   (goto-char (point-min))
   (org-linkify-dwim)
   (should (string= (buffer-string) "[[https://example.com][Title text]]\n"))))

(ert-deftest test-org-linkify-dwim-integration-url-last ()
  "Test main function with URL last in line."
  (with-org-test-buffer
   (insert "Title text https://example.com\n")
   (goto-char (point-min))
   (org-linkify-dwim)
   (should (string= (buffer-string) "[[https://example.com][Title text]]\n"))))

(ert-deftest test-org-linkify-dwim-integration-quoted-text ()
  "Test main function with quoted text description."
  (with-org-test-buffer
   (insert "\"How I estimate work\" https://example.com/article\n")
   (goto-char (point-min))
   (org-linkify-dwim)
   (should (string= (buffer-string)
                    "[[https://example.com/article][How I estimate work]]\n"))))

(ert-deftest test-org-linkify-dwim-integration-only-url ()
  "Test main function with only URL (no description)."
  (with-org-test-buffer
   (insert "https://example.com/path/to/document.pdf\n")
   (goto-char (point-min))
   (org-linkify-dwim)
   (should (string= (buffer-string)
                    "[[https://example.com/path/to/document.pdf][document.pdf]]\n"))))

(ert-deftest test-org-linkify-dwim-integration-no-url-prompt ()
  "Test main function with no URL (should prompt)."
  (with-org-test-buffer
   (insert "Link description\n")
   (goto-char (point-min))
   (with-mock-input "https://prompted.url"
                    (org-linkify-dwim))
   (should (string= (buffer-string)
                    "[[https://prompted.url][Link description]]\n"))))

(ert-deftest test-org-linkify-dwim-integration-empty-line ()
  "Test main function on empty line."
  (with-org-test-buffer
   (insert "\n")
   (goto-char (point-min))
   (let ((message-log-max t)
         (message-output nil))
     (org-linkify-dwim)
     (should (string-match-p
              "org-linkify-dwim: No text found in region or line"
              (with-current-buffer "*Messages*"
                (buffer-string)))))
   (should (string= (buffer-string) "\n")))) ; Buffer unchanged

(ert-deftest test-org-linkify-dwim-integration-whitespace-only ()
  "Test main function on whitespace-only line."
  (with-org-test-buffer
   (insert "   \t  \n")
   (goto-char (point-min))
   (let ((message-log-max t)
         (message-output nil))
     (org-linkify-dwim)
     (should (string-match-p
              "org-linkify-dwim: No text found in region or line"
              (with-current-buffer "*Messages*"
                (buffer-string)))))
   (should (string= (buffer-string) "   \t  \n")))) ; Buffer unchanged

(ert-deftest test-org-linkify-dwim-integration-with-region ()
  "Test main function with active region."
  (with-org-test-buffer
   (insert "First line\nSecond line with https://example.com URL\nThird line\n")
   (goto-char (point-min))
   (forward-line 1) ; Move to second line
   (let ((start (line-beginning-position))
         (end (line-end-position)))
     ;; Set the region correctly
     (goto-char start)
     (set-mark end)
     (activate-mark)
     (org-linkify-dwim))
   (should (string= (buffer-string)
                    "First line\n[[https://example.com][Second line with URL]]\nThird line\n"))))

(ert-deftest test-org-linkify-dwim-integration-region-multiline ()
  "Test main function with multiline region containing URL and text."
  (with-org-test-buffer
   (insert "Important article\nhttps://example.com/article\nBy author\n")
   (with-region (point-min) (line-end-position 2)
                (org-linkify-dwim))
   (should (string= (buffer-string)
                    "[[https://example.com/article][Important article]]\nBy author\n"))))

(ert-deftest test-org-linkify-dwim-integration-region-only-url ()
  "Test main function with region containing only URL."
  (with-org-test-buffer
   (insert "https://example.com/deep/path/to/resource.html  ")
   (with-region (point-min) (point-max)
                (org-linkify-dwim))
   (should (string= (buffer-string)
                    "[[https://example.com/deep/path/to/resource.html][resource.html]]"))))

(ert-deftest test-org-linkify-dwim-integration-preserves-point ()
  "Test that point is positioned after inserted link."
  (with-org-test-buffer
   (insert "Some text https://example.com more text\n")
   (goto-char 15) ; Position in middle of text
   (org-linkify-dwim)
   (should (= (point) 45))
   (should (looking-at "$"))))

(ert-deftest test-org-linkify-dwim-integration-multiple-urls ()
  "Test behavior with multiple URLs in text (should use first)."
  (with-org-test-buffer
   (insert "Text http://first.org and https://second.com\n")
   (goto-char (point-min))
   (org-linkify-dwim)
   ;; Multiple spaces are now normalized to single space
   (should (string= (buffer-string)
                    "[[http://first.org][Text and https://second.com]]\n"))))

(ert-deftest test-org-linkify-dwim-integration-https-url ()
  "Test with HTTPS URL."
  (with-org-test-buffer
   (insert "Secure site https://secure.example.com/login\n")
   (goto-char (point-min))
   (org-linkify-dwim)
   (should (string= (buffer-string)
                    "[[https://secure.example.com/login][Secure site]]\n"))))

(ert-deftest test-org-linkify-dwim-integration-ftp-url ()
  "Test with FTP URL."
  (with-org-test-buffer
   (insert "Download ftp://server.com/file.zip\n")
   (goto-char (point-min))
   (org-linkify-dwim)
   (should (string= (buffer-string)
                    "[[ftp://server.com/file.zip][Download]]\n"))))

(ert-deftest test-org-linkify-dwim-integration-complex-url ()
  "Test with complex URL containing query parameters and fragments."
  (with-org-test-buffer
   (insert "Page https://example.com/page?param=value#section\n")
   (goto-char (point-min))
   (org-linkify-dwim)
   (should (string= (buffer-string)
                    "[[https://example.com/page?param=value#section][Page]]\n"))))

(ert-deftest test-org-linkify-dwim-integration-url-with-port ()
  "Test with URL containing port number."
  (with-org-test-buffer
   (insert "Local server http://localhost:8080/app\n")
   (goto-char (point-min))
   (org-linkify-dwim)
   (should (string= (buffer-string)
                    "[[http://localhost:8080/app][Local server]]\n"))))

(defun run-org-linkify-tests ()
  "Run all org-linkify-dwim tests."
  (interactive)
  (ert "test-org-linkify-dwim-"))

(provide 'test-org-linkify)

;;; test-org-linkify.el ends here
