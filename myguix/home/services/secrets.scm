;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Ayan Das <bvits@riseup.net>

(define-module (myguix home services secrets)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module ((gnu packages golang-crypto) #:select (age))
  #:use-module ((gnu packages password-utils) #:select (sops))
  #:use-module (gnu services)
  #:use-module (gnu services configuration)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module (myguix services secrets)
  #:use-module (srfi srfi-1)
  #:re-export (sops-secret
               sops-secret?
               sops-secret-name
               sops-secret-shepherd-name)
  #:export (home-sops-secrets-configuration
            home-sops-secrets-configuration?
            home-sops-secrets-configuration-fields
            home-sops-secrets-configuration-sops
            home-sops-secrets-configuration-age-key-file
            home-sops-secrets-configuration-secrets
            home-sops-secrets-service-type))

;;; Commentary:
;;;
;;; The Guix Home counterpart of 'sops-secrets-service-type': the same
;;; 'sops-secret' records, decrypted with your own age key into
;;; $XDG_RUNTIME_DIR/secrets, a tmpfs, by the one-shot services
;;; 'sops-secret-NAME' of your Shepherd.  Owners do not apply; the files are
;;; yours, with the declared mode.
;;;
;;; Code:

(define-maybe/no-serialization string)

(define-configuration/no-serialization home-sops-secrets-configuration
  (sops
   (file-like sops)
   "The sops package used to decrypt secrets.")
  (age-key-file
   (maybe-string)
   "Your age identity.  When unset, it is the file sops itself uses by
default, @file{$XDG_CONFIG_HOME/sops/age/keys.txt}.  It is never created for
you; make it once with @command{age-keygen -o} and keep a backup.")
  (secrets
   (list-of-sops-secrets '())
   "The @code{sops-secret} records to install."
   (sanitizer sanitize-sops-secrets)))

(define (home-sops-secrets-shepherd-services config)
  (match-record config <home-sops-secrets-configuration>
    (sops age-key-file secrets)
    (map (lambda (secret)
           (sops-secret-shepherd-service
            secret
            (sops-secret-install-program
             secret
             #:sops sops
             #:key-file (if (maybe-value-set? age-key-file)
                            age-key-file
                            #~(user-age-key-file))
             #:directory #~(user-secrets-directory)
             #:home? #t)))
         secrets)))

(define (home-sops-secrets-activation config)
  (let ((names (map sops-secret-name
                    (home-sops-secrets-configuration-secrets config))))
    (with-imported-modules (secrets-build-modules)
      #~(begin
          (use-modules (myguix build secrets))

          ;; Remove secrets that are no longer declared.
          (catch #t
            (lambda ()
              (prune-secrets (user-secrets-directory) '#$names))
            (lambda args
              (format (current-error-port)
                      "warning: could not remove old secrets: ~s~%"
                      args)))))))

(define home-sops-secrets-service-type
  (service-type
   (name 'home-sops-secrets)
   (extensions
    (list (service-extension home-shepherd-service-type
                             home-sops-secrets-shepherd-services)
          (service-extension home-activation-service-type
                             home-sops-secrets-activation)
          (service-extension home-profile-service-type
                             (lambda (config)
                               (list (home-sops-secrets-configuration-sops
                                      config)
                                     age)))))
   (compose concatenate)
   (extend (lambda (config secrets)
             (home-sops-secrets-configuration
              (inherit config)
              (secrets (append (home-sops-secrets-configuration-secrets
                                config)
                               secrets)))))
   (default-value (home-sops-secrets-configuration))
   (description
    "Decrypt sops-encrypted secrets with your age key and install them in
@file{$XDG_RUNTIME_DIR/secrets}, a tmpfs, each one by a one-shot Shepherd
service @code{sops-secret-@var{name}} that services using it should
require.")))

;;; secrets.scm ends here
