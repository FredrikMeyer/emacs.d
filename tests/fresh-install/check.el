;;; check.el --- Check a fresh Emacs startup -*- lexical-binding: t; -*-

(let ((warnings (get-buffer "*Warnings*")))
  (cond
   (init-file-had-error
    (error "The init file failed to load"))
   ((and warnings
         (with-current-buffer warnings
           (goto-char (point-min))
           (re-search-forward "Error (" nil t)))
    (error "Emacs reported startup errors:\n%s"
           (with-current-buffer warnings (buffer-string))))
   ((not after-init-time)
    (error "Emacs did not finish initialization"))
   (t (message "Fresh Emacs startup succeeded"))))
