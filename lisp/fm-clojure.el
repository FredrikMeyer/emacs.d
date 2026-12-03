;;; fm-clojure.el --- Clojure -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:


(use-package flycheck-clj-kondo
  :ensure t
  :after (flycheck))


(defun clerk-show ()
    (interactive)
    (when-let*
        ((filename
          (buffer-file-name)))
      (save-buffer)
      (cider-interactive-eval
       (concat "(nextjournal.clerk/show! \"" filename "\")"))))

;; key bindings and code colorization for Clojure
;; https://github.com/clojure-emacs/clojure-mode
(use-package clojure-mode
  :ensure t
  :ensure-system-package clojure
  :mode "\\.edn$"
  :mode "\\.boot$"
  :mode ("\\.cljs.*$" . clojurescript-mode)
  :mode "\\.clj$"
  :hook ((clojure-mode . subword-mode) ;; For Java class names
         (clojure-mode . electric-indent-mode)
         (clojure-mode . smartparens-strict-mode)
         (clojure-mode . cider-mode)
         (clojure-mode . lsp)
         )
  :bind (:map clojure-mode-map
              ("<M-return>" . 'clerk-show)
              ("C-c u" . 'cider-user-ns)))

(use-package flycheck-clj-kondo
  :after clojure-mode)

  ;; Enable paredit for Clojure
  ;; (add-hook 'clojure-mode-hook 'enable-paredit-mode))


;; extra syntax highlighting for clojure
(use-package clojure-mode-extra-font-locking
  :after clojure-mode
  :ensure t)

;; Integration with a Clojure REPL
;; https://github.com/clojure-emacs/cider
(use-package cider
  :ensure t
  :bind (:map cider-mode-map (("C-c f" . 'cider-format-buffer)
                              ("C-c u" . 'cider-user-ns)))
  :hook ((cider-mode . eldoc-mode)
         )
  :config
  ;; go right to the REPL buffer when it's finished connecting
  (setq cider-repl-pop-to-buffer-on-connect 'display-only)

  ;; When there's a cider error, show its buffer and switch to it
  (setq cider-show-error-buffer t)
  (setq cider-auto-select-error-buffer t)

  ;; Wrap when navigating history.
  (setq cider-repl-wrap-history t)

  ;; https://github.com/clojure-emacs/enrich-classpath
  (setq cider-enrich-classpath t)

  ;; Where to store the cider history.
  (setq cider-repl-history-file "~/.emacs.d/cider-history")

  ;; Don't prompt and don't save
  (setq cider-save-file-on-load nil)

  (setq cider-repl-require-ns-on-set 't)

  (setq cider-enable-nrepl-jvmti-agent 't)
  (setq cider-injected-nrepl-version "1.7.0")

  (defun cider-start-http-server ()
    (interactive)
    (cider-load-current-buffer)
    (let ((ns (cider-current-ns)))
      (cider-repl-set-ns ns)
      (cider-interactive-eval (format "(println '(def server (%s/start))) (println 'server)" ns))
      (cider-interactive-eval (format "(def server (%s/start)) (println server)" ns))))

  (defun cider-refresh ()
    (interactive)
    (cider-interactive-eval (format "(user/reset)")))

  (defun cider-user-ns ()
    (interactive)
    (cider-repl-set-ns "user"))
  (define-key clojure-mode-map (kbd "C-c C-v") 'cider-start-http-server)
  (define-key clojure-mode-map (kbd "C-M-r") 'cider-refresh)
  ;; (define-key clojure-mode-map (kbd "C-c u") 'cider-user-ns)
  ;; (define-key cider-mode-map (kbd "C-c u") 'cider-user-ns)

  (defun run-sketch ()
    (interactive)
    (cider-interactive-eval "(require 'template.dynamic)(reset! template.dynamic/draw-width w)(reset! template.dynamic/draw-height h)(template.dynamic/sketch #'setup #'draw)"))

  (keymap-set cider-mode-map "C-c C-å" 'run-sketch)

  (add-hook 'before-save-hook 'cider-format-buffer t t)
  )

(defun my-clojure-mode-hook ()
  (clj-refactor-mode 1)
  (yas-minor-mode 1)
  (cljr-add-keybindings-with-prefix "C-c C-r"))

(use-package clj-refactor
  :ensure t
  :after yasnippet
  :hook (clojure-mode . #'my-clojure-mode-hook)
  )

(use-package clojure-snippets
  :after clojure-mode
  :ensure t)

(provide 'fm-clojure)
;;; fm-clojure.el ends here
