;;; early-init.el -*- lexical-binding: t -*-
;;; Code:

(setq gc-cons-threshold most-positive-fixnum) ; no garbage collection during startup
(setq default-frame-alist
      '((font . "Aporetic Sans Mono-12")
        (background-color . "#1e1e2e")
        (foreground-color . "#bac2de")
        (fullscreen . maximized)
        (undecorated . t)
        (menu-bar-lines . 0)
        (tool-bar-lines . 0)
        (vertical-scroll-bars . nil)
        (horizontal-scroll-bars . nil)
        (right-divider-width . 1)
        (bottom-divider-width . 1)))

(setq frame-inhibit-implied-resize t      ; changing font or fringes never resizes the window; niri controls size
      frame-resize-pixelwise t)           ; fill the niri tile exactly, not in whole characters
(setq pgtk-wait-for-event-timeout 0.001)  ; stops completion popups and doc boxes from lagging on Wayland

(setq inhibit-startup-screen t
      initial-scratch-message nil
      initial-major-mode 'fundamental-mode) ;*scratch* doesn't load elisp-mode at startup

;;; early-init.el ends here
