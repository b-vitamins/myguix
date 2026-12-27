;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Ayan Das <bvits@riseup.net>

(define-module (myguix services secrets)
  #:use-module ((gnu packages golang-crypto) #:select (age))
  #:use-module ((gnu packages password-utils) #:select (sops))
  #:use-module (gnu services)
  #:use-module ((gnu services base) #:select (file-system-service-type))
  #:use-module (gnu services configuration)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system file-systems)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (guix modules)
  #:use-module (guix records)
  #:use-module (ice-9 match)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:export (sops-secret
            sops-secret?
            sops-secret-fields
            sops-secret-name
            sops-secret-file
            sops-secret-key
            sops-secret-user
            sops-secret-group
            sops-secret-mode
            sops-secret-target
            sops-secret-shepherd-name

            %secrets-directory

            sops-secrets-configuration
            sops-secrets-configuration?
            sops-secrets-configuration-fields
            sops-secrets-configuration-sops
            sops-secrets-configuration-age
            sops-secrets-configuration-age-key-file
            sops-secrets-configuration-generate-key?
            sops-secrets-configuration-secrets
            sops-secrets-service-type

            ;; Shared with (myguix home services secrets).
            list-of-sops-secrets?
            sanitize-sops-secrets
            secrets-build-modules
            sops-secret-install-program
            sops-secret-shepherd-service))

;;; Commentary:
;;;
;;; Runtime secrets with sops and age, the way Guix services treat secrets:
;;; they never enter the store in clear text, and services that need one are
;;; given a file name outside the store.
;;;
;;; Each secret is a sops-encrypted file that stays on the machine, outside
;;; the store and outside any Git repository, for instance in
;;; /etc/sops/secrets; the configuration names it by its absolute file name.
;;; Encrypted files must not go to a public repository: its history cannot be
;;; taken back, and a key that leaks later would reveal every past version.
;;; A file-like object, such as 'local-file', also works for a private
;;; configuration, in which case the encrypted file enters the store.
;;;
;;; At boot, on every reconfigure, and whenever a service requiring it starts,
;;; the one-shot Shepherd service 'sops-secret-NAME' decrypts the secret with
;;; the machine's age key and installs it as /run/secrets/NAME, a RAM file
;;; system, with the declared owner and mode.  A service using the secret
;;; refers to that file name and lists 'sops-secret-NAME' among its Shepherd
;;; requirements, so a secret that cannot be decrypted only keeps the
;;; services requiring it from starting.
;;;
;;; The machine's age key is created at activation if it does not exist, like
;;; SSH host keys and the Guix signing key, and is never replaced.  Its public
;;; key, written next to it with the '.pub' extension, goes into the
;;; recipients of the encrypted files, for instance in /etc/sops/.sops.yaml.
;;;
;;; After an encrypted file changes, 'herd restart' the services using it:
;;; restarting them installs the new value first.
;;;
;;; Code:


;;;
;;; Secrets.
;;;

(define %secrets-directory
  ;; Where the system service installs secrets.  It is a ramfs: its contents
  ;; live in memory only and are never swapped out.
  "/run/secrets")

(define (sanitize-secret-name value)
  (if (and (string? value)
           (string-match "^[A-Za-z0-9_][A-Za-z0-9._-]*$" value))
      value
      (raise (formatted-message
              (G_ "invalid secret name ~s: use letters, digits, '.', '_' \
and '-', and do not start with '.' or '-'")
              value))))

(define (string-or-file-like? value)
  (or (string? value)
      (file-like? value)))

(define (sanitize-secret-file value)
  (match value
    ((? file-like?) value)
    ((? string?)
     (if (absolute-file-name? value)
         value
         (raise (formatted-message
                 (G_ "secret file name ~s must be absolute, such as \
\"/etc/sops/secrets/host.yaml\"")
                 value))))
    (_
     (raise (formatted-message
             (G_ "secret file must be an absolute file name, such as \
\"/etc/sops/secrets/host.yaml\", or a file-like object, but ~s was given")
             value)))))

(define (sops-key? value)
  (and (pair? value)
       (list? value)
       (every (lambda (component)
                (or (string? component)
                    (and (exact-integer? component)
                         (>= component 0))))
              value)))

(define-maybe/no-serialization sops-key)

(define (sanitize-secret-key value)
  (if (or (not (maybe-value-set? value))
          (sops-key? value))
      value
      (raise (formatted-message
              (G_ "secret key must be a non-empty list of strings and \
non-negative integers, such as '(\"db\" \"password\"), but ~s was given")
              value))))

(define (sanitize-secret-mode value)
  (cond ((not (and (exact-integer? value) (<= 0 value #o777)))
         (raise (formatted-message
                 (G_ "secret mode must be an integer from #o000 to #o777, \
but ~s was given")
                 value)))
        ((not (zero? (logand value #o007)))
         (raise (formatted-message
                 (G_ "secret mode #o~a gives every user access to the \
secret; use a mode such as #o400 or #o440")
                 (number->string value 8))))
        (else value)))

(define-configuration/no-serialization sops-secret
  (name
   (string)
   "Name of the secret.  The system service installs it as
@file{/run/secrets/@var{name}} and Guix Home as
@file{$XDG_RUNTIME_DIR/secrets/@var{name}}; in both cases, it is installed by
the one-shot Shepherd service @code{sops-secret-@var{name}}."
   (sanitizer sanitize-secret-name))
  (file
   (string-or-file-like)
   "The sops-encrypted file containing the secret: usually its absolute name
on the machine, such as @code{\"/etc/sops/secrets/host.yaml\"}, so that it
enters neither the store nor any Git repository.  A file-like object, such as
@code{local-file}, also works for a private configuration; its encrypted form
then enters the store.  Do not keep encrypted secrets in a public repository.
As when encrypting, sops picks the format from the file name extension:
@file{.yaml}, @file{.json}, @file{.env}, @file{.ini}, and anything else for
binary files."
   (sanitizer sanitize-secret-file))
  (key
   (maybe-sops-key)
   "The path of a single value to install from a structured file, such as
@code{'(\"db\" \"password\")}, where strings are keys and integers are list
indices.  When unset, the whole decrypted file is installed."
   (sanitizer sanitize-secret-key))
  (user
   (string "root")
   "The owner of the installed file.  Guix Home ignores it.")
  (group
   (string "root")
   "The group of the installed file.  Guix Home ignores it.")
  (mode
   (integer #o400)
   "The permissions of the installed file.  Modes that give other users
access are rejected."
   (sanitizer sanitize-secret-mode)))

(define (sops-secret-target secret)
  "Return the file name where the system service installs SECRET."
  (string-append %secrets-directory "/" (sops-secret-name secret)))

(define (sops-secret-shepherd-name secret)
  "Return the name of the Shepherd service that installs SECRET.  Services
reading SECRET should list it among their requirements."
  (symbol-append 'sops-secret- (string->symbol (sops-secret-name secret))))

(define (sops-key->string key)
  "Return KEY, a list of strings and integers, in the syntax of
@command{sops decrypt --extract}, such as @code{[\"list\"][0]}."
  (string-concatenate
   (map (match-lambda
          ((? string? component)
           (string-append "[" (object->string component) "]"))
          ((? integer? index)
           (string-append "[" (number->string index) "]")))
        key)))

(define list-of-sops-secrets?
  (list-of sops-secret?))

(define (sanitize-sops-secrets secrets)
  "Return SECRETS without repetitions, raising an error if two different
secrets have the same name."
  (let loop ((secrets (delete-duplicates secrets eq?))
             (seen '()))
    (match secrets
      (() (reverse seen))
      ((secret . rest)
       (let ((name (sops-secret-name secret)))
         (when (find (lambda (other)
                       (string=? name (sops-secret-name other)))
                     seen)
           (raise (formatted-message
                   (G_ "two different secrets are named ~s")
                   name)))
         (loop rest (cons secret seen)))))))


;;;
;;; Code run on the target machine.
;;;

(define (secrets-build-modules)
  "Return the closure of (myguix build secrets), for 'with-imported-modules'."
  (source-module-closure '((myguix build secrets))
                         #:select? (lambda (name)
                                     (or (guix-module-name? name)
                                         (equal? name
                                                 '(myguix build secrets))))))

(define* (sops-secret-install-program secret #:key sops key-file
                                      public-key-file
                                      (directory %secrets-directory)
                                      home?)
  "Return a program that installs SECRET in DIRECTORY, decrypting it with
SOPS and the age identities in KEY-FILE.  KEY-FILE and DIRECTORY may be
gexps evaluated by the program.  When HOME? is true, the program creates
DIRECTORY as needed and does not change the file's owner."
  (let ((key (sops-secret-key secret)))
    (program-file
     (string-append "sops-secret-" (sops-secret-name secret))
     (with-imported-modules (secrets-build-modules)
       #~(begin
           (use-modules (myguix build secrets))

           (exit
            (install-secret #:name #$(sops-secret-name secret)
                            #:sops #$(file-append sops "/bin/sops")
                            #:source #$(sops-secret-file secret)
                            #:extract #$(and (maybe-value-set? key)
                                             (sops-key->string key))
                            #:directory #$directory
                            #:create-directory? #$home?
                            #:key-file #$key-file
                            #:public-key-file #$public-key-file
                            #:user #$(and (not home?)
                                          (sops-secret-user secret))
                            #:group #$(and (not home?)
                                           (sops-secret-group secret))
                            #:mode #$(sops-secret-mode secret))))))))

(define* (sops-secret-shepherd-service secret program
                                       #:key (requirement '()))
  "Return a one-shot Shepherd service that runs PROGRAM to install SECRET."
  (shepherd-service
   (documentation (string-append "Install the secret '"
                                 (sops-secret-name secret) "'."))
   (provision (list (sops-secret-shepherd-name secret)))
   (requirement requirement)
   (one-shot? #t)
   (start #~(lambda _
              (zero? (spawn-command (list #$program)))))))


;;;
;;; System service.
;;;

(define-configuration/no-serialization sops-secrets-configuration
  (sops
   (file-like sops)
   "The sops package used to decrypt secrets.")
  (age
   (file-like age)
   "The age package, whose @command{age-keygen} creates the machine's key.")
  (age-key-file
   (string "/etc/sops/age.key")
   "The machine's age identity, readable by root only.  Its public key is
written next to it with the @file{.pub} extension: add it to the recipients of
the encrypted files, for instance in @file{/etc/sops/.sops.yaml}, then run
@command{sops updatekeys} on them.")
  (generate-key?
   (boolean #t)
   "Whether to create @code{age-key-file} at activation when it does not
exist.  An existing key is never replaced.")
  (secrets
   (list-of-sops-secrets '())
   "The @code{sops-secret} records to install."
   (sanitizer sanitize-sops-secrets)))

(define (public-key-file key-file)
  "Return the name of the public key file that goes with KEY-FILE."
  (string-append (if (string-suffix? ".key" key-file)
                     (string-drop-right key-file 4)
                     key-file)
                 ".pub"))

(define %secrets-file-system
  (file-system
    (device "none")
    (mount-point %secrets-directory)
    (type "ramfs")
    (flags '(no-suid no-dev no-exec))
    (options "mode=0751")
    (check? #f)
    (create-mount-point? #t)
    ;; A failure must not keep the machine from booting; secrets are then
    ;; not installed, because the directory is not a RAM file system.
    (mount-may-fail? #t)))

(define (sops-secrets-shepherd-services config)
  (match-record config <sops-secrets-configuration>
    (sops age-key-file secrets)
    (map (lambda (secret)
           (sops-secret-shepherd-service
            secret
            (sops-secret-install-program
             secret
             #:sops sops
             #:key-file age-key-file
             #:public-key-file (public-key-file age-key-file))
            ;; Wait for every file system: /run/secrets, and any other that
            ;; holds encrypted files.
            #:requirement '(file-systems)))
         secrets)))

(define (sops-secrets-activation config)
  (match-record config <sops-secrets-configuration>
    (age age-key-file generate-key? secrets)
    (with-imported-modules (secrets-build-modules)
      #~(begin
          (use-modules (myguix build secrets))

          ;; Never let a failure here interrupt activation.
          (when #$generate-key?
            (catch #t
              (lambda ()
                (ensure-age-key #$age-key-file
                                #:age-keygen #$(file-append age
                                                            "/bin/age-keygen")
                                #:public-key-file
                                #$(public-key-file age-key-file)))
              (lambda args
                (format (current-error-port)
                        "warning: could not create age key ~a: ~s~%"
                        #$age-key-file args))))

          ;; Remove secrets that are no longer declared.
          (catch #t
            (lambda ()
              (prune-secrets #$%secrets-directory
                             '#$(map sops-secret-name secrets)))
            (lambda args
              (format (current-error-port)
                      "warning: could not remove old secrets: ~s~%"
                      args)))))))

(define sops-secrets-service-type
  (service-type
   (name 'sops-secrets)
   (extensions
    (list (service-extension shepherd-root-service-type
                             sops-secrets-shepherd-services)
          (service-extension activation-service-type
                             sops-secrets-activation)
          (service-extension file-system-service-type
                             (const (list %secrets-file-system)))
          (service-extension profile-service-type
                             (lambda (config)
                               (list (sops-secrets-configuration-sops config)
                                     (sops-secrets-configuration-age
                                      config))))))
   (compose concatenate)
   (extend (lambda (config secrets)
             (sops-secrets-configuration
              (inherit config)
              (secrets (append (sops-secrets-configuration-secrets config)
                               secrets)))))
   (default-value (sops-secrets-configuration))
   (description
    "Decrypt sops-encrypted secrets with the machine's age key and install
them in @file{/run/secrets}, a RAM file system, with the declared owner and
permissions.  Each secret is installed by a one-shot Shepherd service,
@code{sops-secret-@var{name}}, that services using it should require.  The
age key is created at activation if it does not exist.  Other services can
extend this one with more secrets.")))

;;; secrets.scm ends here
