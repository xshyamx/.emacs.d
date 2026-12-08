;;; interview-email.el --- Generate interview feedback email  -*- lexical-binding: t; -*-

;; Author: shyam

;; Generate interview feedback email from the `daily-notes' file

;;; Code:

(defun interview-email--write-html (filename candidate content)
  "Generate the letter HTML content in FILENAME"
  (with-temp-buffer
    (insert "#+EXPORT_FILE_NAME: " filename "\n")
    (insert "#+html: <!doctype html>\n\n")
    (insert "#+html: <style> body "
	    "{font-family: sans-serif; font-size: 12pt;}"
	    "</style>\n\n")
    (insert "Hi,\n\nPlease find below my observations "
	    "from my discussion with ")
    (insert "*" candidate "*\n\n")
    (insert content)
    (goto-char (point-min))
    (when (re-search-forward
	   (rx bol (+ "*") (+ space) (*? any) ":noexport:")
	   nil t)
      (delete-region (match-beginning 0) (point-max))
      (forward-line -2))
    (when (re-search-forward
	   (rx bol "- " (group (? "Not ") "Recommended"))
	   nil t)
      (replace-match "- *\\1*"))
    (goto-char (point-max))
    (insert "\n\nRegards,\n\nShyam")
    (org-mode)
    (org-html-export-to-html nil nil nil t nil)
    (browse-url filename)))

(defun interview-email ()
  "Generate email content from interview notes in org mode"
  (interactive)
  (save-excursion
    ;; move to the previous heading if not at a heading
    (unless (org-at-heading-p)
      (org-previous-visible-heading 1))
    (let* ((el (org-element-at-point))
	   (pel (org-element-property :parent el)))
      (if (and
	   (eq 'headline (org-element-type el))
	   (string= "Interviews" (org-element-property :title pel)))
	  (interview-email--write-html
	   (make-temp-file "org-export" nil ".html")
	   (org-element-property :title el)
	   (buffer-substring-no-properties
	    (org-element-property :contents-begin el)
	    (org-element-property :contents-end el)))
	(user-error "Not under an \"Interviews\" heading")))))

(keymap-set org-mode-map "C-c e" #'interview-email)

(provide 'interview-email)
;;; interview-email.el
