;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (myguix services containers)
  #:use-module (gnu services)
  #:use-module ((gnu services containers) #:prefix upstream:)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:export (oci-service-type oci-shepherd-exec-guard))

(define shepherd-service-actions
  (@@ (gnu services shepherd) shepherd-service-actions))

(define oci-shepherd-exec-guard
  (computed-file
   "oci-shepherd-exec-guard.scm"
   #~(copy-file #$(local-file "aux-files/oci-shepherd-exec-guard")
                #$output)))

(define (fork-oci-action procedure)
  ;; Shepherd 1.0's exec-command replaces its caller, including PID 1.
  (and procedure
       #~(let ((exec-command fork+exec-command))
           #$procedure)))

(define (fork-oci-shepherd-actions service)
  (shepherd-service
    (inherit service)
    (stop (fork-oci-action (shepherd-service-stop service)))
    (actions
     (map (lambda (action)
            (shepherd-action
              (inherit action)
              (procedure (fork-oci-action (shepherd-action-procedure action)))))
          (shepherd-service-actions service)))))

(define oci-service-type
  (service-type
    (inherit upstream:oci-service-type)
    (extensions
     (map (lambda (extension)
            (if (eq? (service-extension-target extension)
                     shepherd-root-service-type)
                (service-extension
                 shepherd-root-service-type
                 (lambda (config)
                   (map fork-oci-shepherd-actions
                        ((service-extension-compute extension) config))))
                extension))
          (service-type-extensions upstream:oci-service-type)))))
