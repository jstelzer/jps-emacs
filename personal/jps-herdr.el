;;; jps-herdr.el --- Herdr: agents and terminals in herdr-core -*- lexical-binding: t -*-
;;; Commentary:
;; herdr-mode (github.com/jstelzer/neverlight-herdr.el, private) talks to
;; herdr-core (`hc'), which runs the terminals and agents the Herdr app
;; and phone app show.  The package is named `herdr-mode', after its
;; files, not after the repository.
;;
;;   C-c H H  M-x herdr: spaces, tabs and agents, live (C-u: another host)
;;   C-c H r  send the region to an agent
;;   C-c H s  send a line to an agent
;;   C-c H v  read an agent's screen and history
;;   C-c H a  attach to a terminal live (hc attach; ctrl+\ detaches)
;;
;; In the *herdr* buffer: RET read, s send, k keys, i interrupt, a attach.
;; Needs `hc' on PATH (exec-path-from-shell brings in ~/.local/bin).
;;; Code:

(require 'use-package)

(use-package herdr-mode
  :straight (herdr-mode :type git :host github :repo "jstelzer/neverlight-herdr.el"
                        :protocol ssh :files ("herdr.el" "herdr-mode.el"))
  :commands (herdr herdr-send-region herdr-send herdr-read-terminal herdr-attach)
  :init
  (defvar-keymap jps-herdr-map
    :doc "Herdr commands, under C-c H."
    "H" #'herdr
    "r" #'herdr-send-region
    "s" #'herdr-send
    "v" #'herdr-read-terminal
    "a" #'herdr-attach)
  (keymap-global-set "C-c H" jps-herdr-map))

(provide 'jps-herdr)
;;; jps-herdr.el ends here
