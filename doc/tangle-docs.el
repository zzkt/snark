;;; tangle-docs.el --- tangle janet examples -*- lexical-binding: t; -*-

;;; Commentary:
;;   Every doc/*.org and doc/topics/*.org in the library has a tangle target
;;   This file is used to generate janet files from the docs via 'jpm run docs'

;;; Code:
(require 'org)

(setq-default comment-start "#")

(defconst tangle-docs--out "doc/examples.janet")
(defconst tangle-docs--dir "doc/examples")

(defun tangle-docs--sources ()
  (cons "doc/overview.org"
        (directory-files "doc/topics" t "\\.org\\'")))

(let ((written nil))
  (make-directory tangle-docs--dir t)
  (dolist (old (directory-files tangle-docs--dir t "\\.janet\\'"))
    (delete-file old))
  (dolist (source (tangle-docs--sources))
    (unless (file-exists-p source)
      (error "tangle-docs: missing %s" source))
    (with-current-buffer (find-file-noselect source)
      (setq written (append written (org-babel-tangle)))
      (kill-buffer)))
  (unless written
    (error "tangle-docs: no examples tangled"))
  (with-temp-file tangle-docs--out
    (dolist (file written)
      (insert (format "\n# --- %s ---\n\n" (file-relative-name file)))
      (insert-file-contents file))))

(provide 'tangle-docs)
;;; tangle-docs.el ends here
