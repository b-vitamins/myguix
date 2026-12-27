;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2022, 2024 Hilton Chain <hako@ultrarare.space>
;;; Copyright © 2024 Ayan Das <bvits@riseup.net>

(define-module (myguix services nvidia)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services dbus)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system pam)
  #:use-module (myguix packages nvidia)
  #:export (nvidia-configuration nvidia-configuration?
                                 nvidia-configuration-record?
                                 nvidia-service-type))

(define-record-type* <nvidia-configuration> nvidia-configuration
                     make-nvidia-configuration
  nvidia-configuration?
  (driver nvidia-configuration-driver
          (default nvda)) ;file-like
  (firmware nvidia-configuration-firmware
            (default nvidia-firmware)) ;file-like
  (module nvidia-configuration-module
          (default nvidia-module)) ;file-like
  (powerd nvidia-configuration-powerd
          (default #f)) ;boolean
  (mutter-primary? nvidia-configuration-mutter-primary?
                   (default #f)) ;boolean
  (non-admin-profiling? nvidia-configuration-non-admin-profiling?
                        (default #t)))

;; Keep driver discovery separate from merged profiles, whose other libraries
;; can override the RUNPATHs of unrelated applications such as Node.js.
(define (nvidia-session-environment config)
  `(("LD_LIBRARY_PATH" . ,(file-append (nvidia-configuration-driver config)
                                     "/lib"))))

(define (nvidia-profile-configuration config)
  (list
   `("profile.d/nvidia.sh"
     ,(mixed-text-file
       "nvidia-profile.sh"
       "# Use driver libraries, not every library in a merged Guix profile.
_guix_nvidia_path='" (file-append (nvidia-configuration-driver config) "/lib") "'
_guix_nvidia_remaining=${LD_LIBRARY_PATH-}
while [ -n \"$_guix_nvidia_remaining\" ]; do
    case $_guix_nvidia_remaining in
        *:*)
            _guix_nvidia_entry=${_guix_nvidia_remaining%%:*}
            _guix_nvidia_remaining=${_guix_nvidia_remaining#*:}
            ;;
        *)
            _guix_nvidia_entry=$_guix_nvidia_remaining
            _guix_nvidia_remaining=
            ;;
    esac
    [ -n \"$_guix_nvidia_entry\" ] || continue
    case $_guix_nvidia_entry in
        */lib|*/lib64)
            if [ -f \"$_guix_nvidia_entry/../manifest\" ]; then
                continue
            fi
            ;;
    esac
    case :$_guix_nvidia_path: in
        *:\"$_guix_nvidia_entry\":*) continue ;;
    esac
    _guix_nvidia_path=$_guix_nvidia_path:$_guix_nvidia_entry
done
export LD_LIBRARY_PATH=$_guix_nvidia_path
unset _guix_nvidia_path _guix_nvidia_remaining _guix_nvidia_entry
"))))

(define (nvidia-modprobe-configuration config)
  (if (nvidia-configuration-non-admin-profiling? config)
      (list `("modprobe.d/nvidia.conf"
              ,(plain-file
                "nvidia.conf"
                "options nvidia NVreg_RestrictProfilingToAdminUsers=0\n")))
      '()))

(define %nvidia-mutter-primary-gpu-udev-rule
  (udev-rule
   "61-mutter-nvidia-primary-gpu.rules"
   (string-append
    "# Prefer NVIDIA as Mutter's primary GPU on hybrid systems.\n"
    "SUBSYSTEM==\"drm\", KERNEL==\"card[0-9]*\", SUBSYSTEMS==\"pci\", "
    "ATTRS{vendor}==\"0x10de\", TAG+=\"mutter-device-preferred-primary\"\n")))

(define (nvidia-udev-rules config)
  (cons (nvidia-configuration-driver config)
        (if (nvidia-configuration-mutter-primary? config)
            (list %nvidia-mutter-primary-gpu-udev-rule)
            '())))

(define (nvidia-shepherd-service config)
  (let* ((nvidia-driver (nvidia-configuration-driver config))
         (nvidia-smi (file-append nvidia-driver "/bin/nvidia-smi"))
         (nvidia-powerd (file-append nvidia-driver "/bin/nvidia-powerd")))
    (append
     (list
      (shepherd-service
       (documentation "Prepare system environment for NVIDIA driver.")
       (provision '(nvidia))
       (requirement '(udev))
       (modules '(((guix build utils)
                   #:select (invoke/quiet))
                  ((rnrs io ports)
                   #:select (get-line))))
       (start #~(lambda _
                  (let ((modprobe
                         (call-with-input-file
                             "/proc/sys/kernel/modprobe"
                           get-line)))
                    ;; Ensure the NVIDIA DRM/KMS module is available before
                    ;; display managers (e.g. GDM) start, so monitors
                    ;; connected to the dGPU remain active.
                    (false-if-exception
                     (invoke/quiet modprobe "--" "nvidia_drm"))

                    ;; Load UVM for CUDA userspace; ignore errors on systems
                    ;; without it.
                    (false-if-exception
                     (invoke/quiet modprobe "--" "nvidia_uvm"))

                    (false-if-exception
                     (invoke/quiet #$nvidia-smi)))))
       (stop #~(const #f))))
     (if (nvidia-configuration-powerd config)
         (list
          (shepherd-service
           (documentation "NVIDIA Dynamic Boost support.")
           (provision '(nvidia-powerd))
           (requirement '(user-processes))
           ;; Unsupported platforms fail immediately; retrying is pointless.
           (respawn? #f)
           (start
            #~(make-forkexec-constructor
               (list #$nvidia-powerd)))
           (stop #~(make-kill-destructor))))
         '()))))

(define nvidia-service-type
  (service-type (name 'nvidia)
                (extensions (list (service-extension
                                   shepherd-root-service-type
                                   nvidia-shepherd-service)
                                  (service-extension profile-service-type
                                                     (compose list
                                                      nvidia-configuration-driver))
                                  (service-extension dbus-root-service-type
                                                     (compose list
                                                      nvidia-configuration-driver))
                                  (service-extension udev-service-type
                                                     nvidia-udev-rules)
                                  (service-extension firmware-service-type
                                                     (compose list
                                                      nvidia-configuration-firmware))
                                  (service-extension etc-service-type
                                                     (lambda (config)
                                                       (append
                                                        (nvidia-modprobe-configuration
                                                         config)
                                                        (nvidia-profile-configuration
                                                         config))))
                                  (service-extension session-environment-service-type
                                                     nvidia-session-environment)
                                  (service-extension
                                   linux-loadable-module-service-type
                                   (compose list nvidia-configuration-module))
                                  ;; Start before other user processes,
                                  ;; necessary for some display managers.
                                  (service-extension user-processes-service-type
                                                     (const '(nvidia)))))
                (default-value (nvidia-configuration))
                (description "Prepare system environment for NVIDIA driver.")))
