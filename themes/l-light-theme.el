;;; l-light-theme.el --- Custom light theme extracted from local config -*- lexical-binding: t; -*-

;;; Commentary:
;; Extracted face and color settings from early-init.el, init.el, and init-builtin.el.

;;; Code:

(deftheme l-light
  "Custom light theme extracted from local Emacs configuration.")

(let ((class '((class color) (min-colors 89)))
      (bg (or (bound-and-true-p l:theme:default-background-color) "grey94"))
      (fg (or (bound-and-true-p l:theme:default-foreground-color) "black"))
      (fringe-bg (or (bound-and-true-p l:theme:default-fringe-color) "gainsboro"))
      (modeline-box (or (bound-and-true-p l:theme:default-modeline-color) "#a1afc9"))
      (bar-bg "grey75")
      (tab-current-bg "grey85")
      (tab-current-box "#f5f500")
      (ws-fg "lightgray"))
  (custom-theme-set-faces
   'l-light
   `(default ((,class :background ,bg :foreground ,fg)))
   `(fringe ((,class :background ,fringe-bg)))
   `(mode-line ((,class :background ,bar-bg :foreground ,fg
                        :box (:line-width -1 :color ,modeline-box))))
   `(mode-line-active ((,class :inherit mode-line
                               :box (:line-width -1 :color ,modeline-box))))
   `(tab-bar ((,class :inherit variable-pitch
                      :foreground ,fg :background ,bar-bg
                      :underline (:color foreground-color :style line :position t))))
   `(tab-line-tab ((,class :inherit tab-line
                           :box (:line-width -1 :color ,bar-bg))))
   `(tab-line-tab-current ((,class :inherit tab-line-tab
                                   :background ,tab-current-bg
                                   :box (:line-width -1 :color ,tab-current-box)
                                   :weight heavy)))
   `(tab-line-tab-modified ((,class :inherit font-lock-doc-face
                                    :underline (:style line))))
   `(whitespace-space ((,class :background ,bg :foreground ,ws-fg)))))

;;;###autoload
(when (and (boundp 'custom-theme-load-path) load-file-name)
  (add-to-list 'custom-theme-load-path
               (file-name-as-directory (file-name-directory load-file-name))))

(provide-theme 'l-light)

;;; l-light-theme.el ends here
