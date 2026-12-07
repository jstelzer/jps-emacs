;;; jps-bash.el --- bash.el: write Lisp, emit Bash -*- lexical-binding: t -*-
;;; Commentary:
;; bash.el (github.com/jstelzer/neverlight-bash.el) compiles S-expressions
;; into standalone, ShellCheck-clean Bash.  The package is named `bash',
;; after bash.el, not after the repository.
;;
;; .bel files open in `bash-source-mode':
;;   C-c C-c  show the compiled output
;;   C-c C-r  compile and run
;;   C-c C-k  compile to foo.sh, executable
;;
;; Org Babel blocks use the language `bash-el':
;;   #+begin_src bash-el :var name="Kat"
;;     (echo "Hello," ($ name))
;;   #+end_src
;;; Code:

(require 'use-package)

(use-package bash
  :straight (:type git :host github :repo "jstelzer/neverlight-bash.el" :protocol ssh)
  :mode ("\\.bel\\'" . bash-source-mode)
  :commands (bash-compile-buffer bash-run-buffer bash-compile-file))

;; Same repo as `bash'; straight already put it on the load-path.
(use-package ob-bash-el
  :straight nil
  :after org
  :config
  (org-babel-do-load-languages 'org-babel-load-languages '((bash-el . t))))

(provide 'jps-bash)
;;; jps-bash.el ends here
