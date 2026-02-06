;; org-linkify.el

(require 'org)
(require 'url-parse)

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
Returns the URL string or nil if no URL found."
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
Also handles quoted strings by removing the quotes."
  (let ((result (string-trim
                 (replace-regexp-in-string
                  (regexp-quote url)
                  ""
                  text))))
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
         (path (url-filename parsed-url))
         (scheme (url-type parsed-url)))
    (if (and path (> (length path) 0))
        (let* ((cleaned-path (if (string-match "[?#]" path)
                                 (substring path 0 (match-beginning 0))
                               path))
               (elements (split-string cleaned-path "/" t)))
          (if elements
              (car (last elements))
            url))
      url)))
