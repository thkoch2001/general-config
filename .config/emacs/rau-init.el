;;; -*- lexical-binding: t; -*-

(require 'cl-lib)

;; A running server can help a lot to debug startup issues from the console
(server-start)

(defun thk-get-desktop-buffer ()
  (let ((b (get-buffer-create "*desktop*")))
    (with-current-buffer b
      (unless (local-variable-p 'thk-desktop-buffer-initialized)
        (setq-local thk-desktop-buffer-initialized t)
        (setq-local cursor-type nil)
        (mode-line-invisible-mode 1)))
    b))

(defun thk-bury ()
  (interactive)
  (if (string= "*desktop*" (buffer-name))
      (tab-close)
    (switch-to-buffer (thk-get-desktop-buffer))
    (delete-other-windows)))

;(add-to-list 'default-frame-alist '(alpha-background . 0))

(defun thk-desktop-on ()
  (set-frame-parameter (selected-frame) 'alpha-background 0))

(defun thk-desktop-off ()
  (set-frame-parameter (selected-frame) 'alpha-background 100))

(defun thk-desktop (&rest _args)
  (if (and
       (= 1 (count-windows))
       (string= "*desktop*" (buffer-name)))
      (thk-desktop-on)
    (thk-desktop-off)))

(add-hook 'window-configuration-change-hook 'thk-desktop)
(add-hook 'window-selection-change-functions 'thk-desktop) ; for minibuffer

; https://www.masteringemacs.org/article/mastering-key-bindings-emacs
; info: elisp ->  command loop  -> input events  -> function keys

(defun thk-on-rau-ready ()
  (start-process "start rau-emacs-started.target" nil "systemctl" "--user" "start" "rau-emacs-started.target")
  (cl-flet
      ((run (key cmd &rest args)
         (keymap-global-set key `(lambda () (interactive) ,(append (list 'call-process cmd nil nil nil) args)))
         key)
       (set (key f) (keymap-global-set key f) key))
    (rau-bind-keys
     `((;; keys for tab-bar-mode and window management
        ,(set "s-<tab>" #'next-multiframe-window)
        ,(set "S-s-<iso-lefttab>" #'previous-window-any-frame)
        ;; TODO: move tabs to other frames with  tab-bar-move-tab-to-frame
        ,(set "s-<prior>" #'tab-previous)
        ,(set "s-<next>" #'tab-next)
        ,(set "C-s-<prior>" #'tab-bar-move-tab-backward)
        ,(set "C-s-<next>" #'tab-bar-move-tab)
        ,(set "s-<backspace>" #'thk-bury)
        ;; these are automatically bound by tab-bar-mode
        "s-0" "s-1" "s-2" "s-3" "s-4" "s-5" "s-6" "s-7" "s-8" "s-9"
        )
       (
        :needs-focus :layout 0
        "M-o" ; ace-window, bound in use-package
        ,(set "s-h" help-map)
        ,(set "s-p" #'xdg-launcher-run-app)
        ,(set "s-u" #'universal-argument)
        ,(set "s-x" ctl-x-map)
        ,(set "s-X" #'execute-extended-command)
        )
       (
        :layout 0
        ,(run "s-c" "copyq" "show")
        ,(set "s-d" (lambda () (interactive) (message nil)))
        ,(set "s-f" #'rau-toggle-fullscreen)
        ,(run "s-l" "sh" "-c" "swaylock && sleep 3 && systemctl --user --signal SIGUSR1 kill swayidle.service")
        ,(run "s-P" "systemd-run" "--user" "--quiet" "--property=ExitType=cgroup" "fuzzel" "--log-level=info")
        ,(set "s-t" #'tab-bar-new-tab)
        ,(run "s-w" "systemctl" "--user" "kill" "--signal=SIGUSR1" "waybar.service")
        )
       (
        :allow-when-locked
        ,(run "<XF86MonBrightnessUp>" "brightnessctl" "set" "4%+")
        ,(run "<XF86MonBrightnessDown>" "brightnessctl" "set" "4%-")
        ,(run "S-<XF86MonBrightnessUp>" "brightnessctl" "set" "1%+")
        ,(run "S-<XF86MonBrightnessDown>" "brightnessctl" "set" "1%-")
        ,(run "<AudioMute>" "wpctl" "set-mute" "@DEFAULT_SINK@" "toggle")
        ,(run "<AudioMicMute>" "wpctl" "set-mute" "@DEFAULT_AUDIO_SOURCE@" "toggle")
        ,(run "<AudioRaiseVolume>" "wpctl" "set-volume" "@DEFAULT_SINK@" "0.1+")
        ,(run "<AudioLowerVolume>" "wpctl" "set-volume" "@DEFAULT_SINK@" "0.1-")
        )
       ,(set "s-<return>" #'term-sessions-new)
       ,(set "S-s-<return>" #'term-sessions-list)
       ,(set "s-SPC" #'rau-focus-last-floating)
       ))))

(defun thk-init-rau-mode ()
  (setq cursor-type nil)
  (mode-line-invisible-mode 1))

(use-package rau
  :load-path "/home/thk/git/rau"
  ;;:vc (:url "https://github.com/thkoch2001/rau.git"
  ;;     :rev :newest)
  :demand t
  :custom
  (initial-buffer-choice #'thk-get-desktop-buffer)
  (tab-bar-select-tab-modifiers '(super))
  (rau-backend-init-file
   (expand-file-name "rau-be-init.el" (file-name-directory user-init-file)))
  (rau-menu-bar-height 24)
  (rau-tool-bar-height 42)
  :hook
  (rau-ready . thk-on-rau-ready)
  (rau-mode . thk-init-rau-mode)
  :config
  ;; open rau buffers fullscreen
  (add-to-list 'display-buffer-alist '((derived-mode . rau-mode)
                                       display-buffer-full-frame))
  (let ((appender
         (lgr-set-layout
          (lgr-appender-journald)
          (lgr-layout-format
           :format "%g: %m"))))
    (let ((lgr (lgr-get-logger "rau")))
      (lgr-add-appender lgr appender)
      (lgr-set-threshold lgr lgr-level-warn)
      ))

  ;; Make ace-window.el numbering predictable from left to right
  (defun thk-rau-frame-position (frame)
    (frame-parameter frame 'rau--frame-position))
  (advice-add 'frame-position :override #'thk-rau-frame-position)

  (rau-enable))

(use-package xdg-launcher
  :vc (:url "https://github.com/emacs-exwm/xdg-launcher"
            :rev "b4910f4666e979a1cf26a7fc5b2d28b574cfbc96"))

;; (setq multiple-terminals-merge-keyboards t)
;; (toggle-debug-on-error)
