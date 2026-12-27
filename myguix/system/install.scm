;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2019 Alex Griffin <a@ajgrf.com>
;;; Copyright © 2019 Pierre Neidhardt <mail@ambrevar.xyz>
;;; Copyright © 2022 Jonathan Brielmaier <jonathan.brielmaier@web.de>
;;; Copyright © 2024 Hilton Chain <hako@ultrarare.space>
;;; Copyright © 2024, 2026 Ayan Das <bvits@riseup.net>

;; Build an installation image from the repository root with:
;;
;;   guix system image -t iso9660 -L . myguix/system/install.scm
;;
;; When INSTALLATION_OS_CHANNELS names a channels file, such as the output of
;; 'guix describe -f channels', the image's 'guix' is built for exactly those
;; channels.  Installing with it then reuses the kernel and firmware on the
;; image instead of building them again.

(define-module (myguix system install)
  #:use-module ((gnu packages base) #:select (libc-utf8-locales-for-target))
  #:use-module (gnu packages curl)
  #:use-module ((gnu packages guile) #:select (guile-3.0))
  #:use-module (gnu packages package-management)
  #:use-module ((gnu packages texinfo) #:select (texinfo))
  #:use-module (gnu packages tmux)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages vim)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services ssh)
  #:use-module (gnu system)
  #:use-module (gnu system install)
  #:use-module (gnu system keyboard)
  #:use-module ((gnu system locale) #:select (%default-locale-libcs))
  #:use-module (guix channels)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module ((guix scripts pull) #:select (channel-list))
  #:use-module (guix utils)
  #:use-module (ice-9 match)
  #:use-module (myguix packages linux)
  #:export (%myguix-channels
            myguix-installation-os))

(define %myguix-channels
  (list (channel
          (name 'myguix)
          (url "https://github.com/b-vitamins/myguix.git")
          (branch "master")
          (introduction
           (make-channel-introduction
            "85d58b09dc71e9dc9834b666b658f79d2e212d65"
            (openpgp-fingerprint
             "883B CA6B D275 A5F2 673C  C5DD 2AD3 2FC0 2A50 01F7"))))))

(define installation-guix
  ;; The 'guix' of the image and of the systems it installs.  Building it for
  ;; specific channels takes long, so do it for the image only.
  (let ((channels (or (and=> (getenv "INSTALLATION_OS_CHANNELS")
                             (lambda (file)
                               (channel-list `((channel-file . ,file)))))
                      (append %default-channels %myguix-channels))))
    (package
      (inherit (guix-for-channels channels))
      ;; The installer needs these.
      (propagated-inputs (package-propagated-inputs guix)))))

(define installation-os-base
  (make-installation-os #:efi-only? (target-aarch64?)))

(define (console-fonts-without-tty1 fonts)
  ;; kmscon runs the installer on tty1.  Setting a console font there races
  ;; with kmscon, which can lose its VT and leave a dead screen.
  (filter (match-lambda
            (("tty1" . _) #f)
            (_ #t))
          fonts))

(define (remove-service-types types services)
  (filter (lambda (service)
            (not (memq (service-kind service) types)))
          services))

(define myguix-installation-os
  (operating-system
    (inherit installation-os-base)
    (kernel linux)
    (firmware (cons installer-firmware
                    (operating-system-firmware installation-os-base)))
    (keyboard-layout (keyboard-layout "us" "altgr-intl"
                                      #:model "thinkpad"
                                      #:options '("ctrl:nocaps"
                                                  "altwin:swap_alt_win")))
    (packages (append (list curl git neovim tmux)
                      (operating-system-packages installation-os-base)))
    (services
     (append
      (list (simple-service 'myguix-channels guix-service-type
                            (guix-extension
                             (channels %myguix-channels)))

            ;; Example configurations, replacing those of Guix.
            (simple-service 'configuration-templates etc-service-type
                            `(("configuration"
                               ,(local-file "examples" #:recursive? #t))))

            ;; Keep what an installation needs most on the image, so that it
            ;; is not built or downloaded again.
            (service gc-root-service-type
                     (append (list linux installer-firmware
                                   (libc-utf8-locales-for-target)
                                   texinfo guile-3.0)
                             %default-locale-libcs)))
      (modify-services
          ;; Drop the services replaced above.
          (remove-service-types
           (list (@@ (gnu system install) configuration-template-service-type)
                 gc-root-service-type)
           (parameterize ((current-guix-package installation-guix))
             (operating-system-user-services installation-os-base)))
        (console-font-service-type fonts =>
                                   (console-fonts-without-tty1 fonts))
        ;; 'herd start ssh-daemon' allows logging in as root with mileva's
        ;; key, for remote installations.
        (openssh-service-type config =>
                              (openssh-configuration
                               (inherit config)
                               (authorized-keys
                                `(("root" ,(local-file "keys/mileva.pub")))))))))))

myguix-installation-os
