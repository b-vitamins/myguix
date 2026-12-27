;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Ayan Das <bvits@riseup.net>

(define-module (myguix tests secrets)
  #:use-module (gnu tests)
  #:use-module ((gnu packages golang-crypto) #:select (age))
  #:use-module ((gnu packages password-utils) #:select (sops))
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system)
  #:use-module (gnu system shadow)
  #:use-module (gnu system vm)
  #:use-module (guix gexp)
  #:use-module (guix scripts system reconfigure)
  #:use-module (myguix services secrets)
  #:export (%test-sops-secrets-key
            %test-sops-secrets))

;;; Commentary:
;;;
;;; System tests for 'sops-secrets-service-type'.  Run them with:
;;;
;;;   guix build -L . -e '(@ (myguix tests secrets) %test-sops-secrets-key)'
;;;   guix build -L . -e '(@ (myguix tests secrets) %test-sops-secrets)'
;;;
;;; The age identities and encrypted files they use are made when the tests
;;; are built, so no key material is kept in the repository.
;;;
;;; Code:


;;;
;;; Fixtures.
;;;

(define (age-identity name)
  "Return a throwaway age identity, generated when the test is built."
  (computed-file name
                 #~(unless (zero? (system* #$(file-append age "/bin/age-keygen")
                                           "-o" #$output))
                     (exit 1))))

(define %machine-key (age-identity "sops-test-machine-key"))
(define %other-key (age-identity "sops-test-other-key"))

(define (encrypted-file name content key)
  "Return a file called NAME containing CONTENT encrypted with sops for the age
identity KEY.  The extension of NAME tells sops the format of CONTENT."
  (computed-file
   name
   (with-imported-modules '((guix build utils))
     #~(begin
         (use-modules (guix build utils)
                      (ice-9 popen)
                      (ice-9 rdelim))

         (let* ((pipe (open-pipe* OPEN_READ
                                  #$(file-append age "/bin/age-keygen")
                                  "-y" #$key))
                (recipient (read-line pipe)))
           (close-pipe pipe)
           (setenv "HOME" (getcwd))
           (call-with-output-file #$name
             (lambda (port)
               (display #$content port)))
           (invoke #$(file-append sops "/bin/sops") "encrypt"
                   "--age" recipient "--output" #$output #$name))))))

(define %database-v1
  (encrypted-file "database.yaml"
                  "db:\n  password: hunter2\nlist:\n  - zero\n  - one\n"
                  %machine-key))

(define %database-v2
  (encrypted-file "database.yaml"
                  "db:\n  password: rotated\nlist:\n  - zero\n  - one\n"
                  %machine-key))

(define %environment
  (encrypted-file "app.env" "USER=alice\nPASSWORD=s3cret\n" %machine-key))

(define %certificate-text
  "-----BEGIN TEST-----\nAAAA\n-----END TEST-----\n")

(define %certificate
  (encrypted-file "certificate.pem" %certificate-text %machine-key))

(define %foreign
  ;; Encrypted for another machine only.
  (encrypted-file "foreign.yaml" "token: nope\n" %other-key))

(define %install-test-key
  ;; Install %MACHINE-KEY as the machine's key, which the service would
  ;; otherwise create, and put an encrypted file in /etc/sops/secrets, as an
  ;; administrator would.
  (simple-service 'install-test-age-key activation-service-type
                  #~(begin
                      (unless (file-exists? "/etc/sops")
                        (mkdir "/etc/sops"))
                      (copy-file #$%machine-key "/etc/sops/age.key")
                      (chmod "/etc/sops/age.key" #o400)
                      (unless (file-exists? "/etc/sops/secrets")
                        (mkdir "/etc/sops/secrets" #o700))
                      (unless (file-exists?
                               "/etc/sops/secrets/database.yaml")
                        (copy-file #$%database-v1
                                   "/etc/sops/secrets/database.yaml")))))

(define %alice
  (user-account
   (name "alice")
   (group "users")
   (home-directory "/home/alice")))

(define (secrets-operating-system secrets consumers)
  (marionette-operating-system
   (operating-system
     (inherit (simple-operating-system
               (service sops-secrets-service-type
                        (sops-secrets-configuration
                         (generate-key? #f)
                         (secrets secrets)))
               %install-test-key
               (simple-service 'secret-consumers shepherd-root-service-type
                               consumers)))
     (users (cons %alice %base-user-accounts)))
   #:imported-modules '((gnu services herd)
                        (guix combinators))))

(define (shepherd-service-files os)
  "Return the Shepherd service files of OS, as 'guix system reconfigure' would
load them."
  (map shepherd-service-file
       (shepherd-configuration-services
        (service-value
         (fold-services (operating-system-services os)
                        #:target-type shepherd-root-service-type)))))

(define %read-mount-type
  ;; Expression returning the type of the file system mounted on
  ;; /run/secrets, or #f.
  '(begin
     (use-modules (ice-9 match)
                  (ice-9 rdelim))
     (call-with-input-file "/proc/self/mounts"
       (lambda (port)
         (let loop ((type #f))
           (match (read-line port)
             ((? eof-object?) type)
             (line
              (match (string-tokenize line)
                ((_ "/run/secrets" type _ ...) (loop type))
                (_ (loop type))))))))))


;;;
;;; Enrolling a machine.
;;;

(define (run-sops-secrets-key-test)
  (define os
    (marionette-operating-system
     (simple-operating-system (service sops-secrets-service-type))
     #:imported-modules '((gnu services herd)
                          (guix combinators))))

  (define vm
    (virtual-machine
     (operating-system os)
     (memory-size 512)))

  (define test
    (with-imported-modules '((gnu build marionette))
      #~(begin
          (use-modules (gnu build marionette)
                       (srfi srfi-64))

          (define marionette
            (make-marionette (list #$vm)))

          (test-runner-current (system-test-runner #$output))
          (test-begin "sops-secrets-key")

          (test-assert "secrets file system is mounted"
            (marionette-eval
             '(begin
                (use-modules (gnu services herd))
                (wait-for-service 'file-system-/run/secrets)
                #t)
             marionette))

          (test-equal "/run/secrets is a ramfs"
            "ramfs"
            (marionette-eval '#$%read-mount-type marionette))

          (test-equal "/run/secrets permissions"
            #o751
            (marionette-eval '(stat:perms (stat "/run/secrets")) marionette))

          (test-equal "machine key belongs to root, mode 400"
            (list 0 0 #o400)
            (marionette-eval
             '(let ((st (stat "/etc/sops/age.key")))
                (list (stat:uid st) (stat:gid st) (stat:perms st)))
             marionette))

          (test-assert "public key matches the machine key"
            (marionette-eval
             '(begin
                (use-modules (ice-9 popen)
                             (ice-9 textual-ports))
                (let* ((pipe (open-pipe* OPEN_READ
                                         "/run/current-system/profile/bin/age-keygen"
                                         "-y" "/etc/sops/age.key"))
                       (expected (get-string-all pipe)))
                  (close-pipe pipe)
                  (and (string-prefix? "age1" expected)
                       (string=? expected
                                 (call-with-input-file "/etc/sops/age.pub"
                                   get-string-all))
                       (= #o444 (stat:perms (stat "/etc/sops/age.pub"))))))
             marionette))

          (test-assert "sops and age are in the system profile"
            (marionette-eval
             '(and (file-exists? "/run/current-system/profile/bin/sops")
                   (file-exists? "/run/current-system/profile/bin/age"))
             marionette))

          (test-assert "activation keeps the existing key"
            (marionette-eval
             '(begin
                (use-modules (ice-9 textual-ports))
                (let ((before (call-with-input-file "/etc/sops/age.key"
                                get-string-all)))
                  (primitive-load "/run/current-system/activate")
                  (string=? before
                            (call-with-input-file "/etc/sops/age.key"
                              get-string-all))))
             marionette))

          (test-end))))

  (gexp->derivation "sops-secrets-key-test" test))

(define %test-sops-secrets-key
  (system-test
   (name "sops-secrets-key")
   (description "Check that the sops secrets service creates the machine's
age key once, keeps it, and mounts the RAM file system for secrets.")
   (value (run-sops-secrets-key-test))))


;;;
;;; Installing, using, and replacing secrets.
;;;

(define (run-sops-secrets-test)
  (define (common-secrets database)
    (list (sops-secret
           (name "value")
           (file database)
           (key '("db" "password"))
           (group "users")
           (mode #o440))
          (sops-secret
           (name "indexed")
           (file database)
           (key '("list" 1)))
          (sops-secret
           (name "certificate")
           (file %certificate))
          ;; The recommended form: an encrypted file kept on the machine.
          (sops-secret
           (name "from-path")
           (file "/etc/sops/secrets/database.yaml")
           (key '("db" "password")))))

  (define secret-consumer
    ;; Copy the secret it requires when it starts.
    (shepherd-service
     (provision '(secret-consumer))
     (requirement '(sops-secret-value))
     (start #~(lambda _
                (copy-file "/run/secrets/value" "/tmp/consumer-saw")
                #t))
     (stop #~(const #f))
     (respawn? #f)))

  (define broken-consumer
    (shepherd-service
     (provision '(broken-consumer))
     (requirement '(sops-secret-broken))
     (auto-start? #f)
     (start #~(const #t))
     (stop #~(const #f))
     (respawn? #f)))

  (define os
    (secrets-operating-system
     (cons* (sops-secret
             (name "whole")
             (file %environment)
             (user "alice"))
            (sops-secret
             (name "broken")
             (file %foreign))
            (sops-secret
             (name "missing")
             (file "/etc/sops/secrets/missing.yaml"))
            (common-secrets %database-v1))
     (list secret-consumer broken-consumer)))

  (define new-os
    ;; What OS is reconfigured to: one value changes, and the secrets "whole"
    ;; and "broken" are no longer declared.
    (secrets-operating-system (common-secrets %database-v2)
                              (list secret-consumer)))

  (define vm
    (virtual-machine
     (operating-system os)
     (memory-size 512)))

  (define test
    (with-imported-modules '((gnu build marionette))
      #~(begin
          (use-modules (gnu build marionette)
                       (srfi srfi-64))

          (define marionette
            (make-marionette (list #$vm)))

          (define (read-file file)
            (marionette-eval
             `(begin
                (use-modules (ice-9 textual-ports))
                (and (file-exists? ,file)
                     (call-with-input-file ,file get-string-all)))
             marionette))

          (define (log-contains? text)
            ;; Wait for TEXT to appear in the system log.
            (marionette-eval
             `(begin
                (use-modules (ice-9 textual-ports))
                (let loop ((tries 0))
                  (cond ((and (file-exists? "/var/log/messages")
                              (string-contains
                               (call-with-input-file "/var/log/messages"
                                 get-string-all)
                               ,text))
                         #t)
                        ((< tries 30)
                         (sleep 1)
                         (loop (+ tries 1)))
                        (else #f))))
             marionette))

          (define (running-services)
            (marionette-eval
             '(begin
                (use-modules (gnu services herd)
                             (srfi srfi-1))
                (map live-service-canonical-name
                     (filter live-service-running (current-services))))
             marionette))

          (test-runner-current (system-test-runner #$output))
          (test-begin "sops-secrets")

          (test-assert "service requiring a secret starts"
            (marionette-eval
             '(begin
                (use-modules (gnu services herd))
                (wait-for-service 'secret-consumer #:timeout 60)
                #t)
             marionette))

          (test-equal "/run/secrets is a ramfs"
            "ramfs"
            (marionette-eval '#$%read-mount-type marionette))

          (test-equal "whole file"
            "USER=alice\nPASSWORD=s3cret\n"
            (read-file "/run/secrets/whole"))

          (test-equal "whole file: owner, group, and mode"
            (list #t 0 #o400)
            (marionette-eval
             '(let ((st (stat "/run/secrets/whole")))
                (list (= (stat:uid st) (passwd:uid (getpwnam "alice")))
                      (stat:gid st)
                      (stat:perms st)))
             marionette))

          (test-equal "single value"
            "hunter2"
            (read-file "/run/secrets/value"))

          (test-equal "single value: owner, group, and mode"
            (list 0 #t #o440)
            (marionette-eval
             '(let ((st (stat "/run/secrets/value")))
                (list (stat:uid st)
                      (= (stat:gid st) (group:gid (getgrnam "users")))
                      (stat:perms st)))
             marionette))

          (test-equal "list element"
            "one"
            (read-file "/run/secrets/indexed"))

          (test-equal "binary file"
            #$%certificate-text
            (read-file "/run/secrets/certificate"))

          (test-equal "consumer read the secret"
            "hunter2"
            (read-file "/tmp/consumer-saw"))

          (test-equal "secret from a file on the machine"
            "hunter2"
            (read-file "/run/secrets/from-path"))

          (test-equal "edited file is installed when the service restarts"
            "rotated"
            (begin
              ;; Replace the encrypted file, as 'sops edit' would.
              (marionette-eval
               '(begin
                  (use-modules (gnu services herd))
                  (copy-file #$%database-v2
                             "/etc/sops/secrets/database.yaml")
                  (start-service 'sops-secret-from-path))
               marionette)
              (read-file "/run/secrets/from-path")))

          (test-assert "secret whose file is missing is not installed"
            (not (read-file "/run/secrets/missing")))

          (test-assert "the log names the missing file"
            (log-contains? "secret 'missing': encrypted file \
/etc/sops/secrets/missing.yaml does not exist"))

          (test-assert "secret for another machine is not installed"
            (not (read-file "/run/secrets/broken")))

          (test-assert "the log explains how to fix it"
            (log-contains? "secret 'broken': if that file is not encrypted \
for this machine"))

          (test-assert "its consumer does not start"
            (begin
              (marionette-eval
               '(begin
                  (use-modules (gnu services herd))
                  (false-if-exception (start-service 'broken-consumer)))
               marionette)
              (not (memq 'broken-consumer (running-services)))))

          (test-assert "other services are unaffected"
            (let ((running (running-services)))
              (and (memq 'user-processes running)
                   (memq 'secret-consumer running))))

          ;; Do what 'guix system reconfigure' does: switch to NEW-OS, which
          ;; runs its activation, then load its services and start those
          ;; that are not running.
          (test-assert "switch to the new system"
            (marionette-eval '(primitive-load #$(switch-system-program new-os))
                             marionette))

          (test-assert "load the new services"
            (marionette-eval
             '(primitive-load
               #$(upgrade-services-program
                  (shepherd-service-files new-os)
                  '(sops-secret-value sops-secret-indexed
                                      sops-secret-certificate
                                      sops-secret-from-path)
                  '(sops-secret-whole sops-secret-broken
                                      sops-secret-missing broken-consumer)
                  '()))
             marionette))

          (test-equal "changed secret is replaced"
            "rotated"
            (read-file "/run/secrets/value"))

          (test-assert "secret no longer declared is removed"
            (not (read-file "/run/secrets/whole")))

          (test-equal "edited file on the machine survives reconfigure"
            "rotated"
            (read-file "/run/secrets/from-path"))

          (test-equal "restarted consumer reads the new value"
            "rotated"
            (begin
              (marionette-eval
               '(begin
                  (use-modules (gnu services herd))
                  (restart-service 'secret-consumer))
               marionette)
              (read-file "/tmp/consumer-saw")))

          ;; Without the RAM file system, nothing is written to disk.
          (test-assert "secrets are not written to disk"
            (marionette-eval
             '(begin
                (use-modules (gnu services herd)
                             (ice-9 ftw))
                (and (zero? (system* "/run/current-system/profile/bin/umount"
                                     "/run/secrets"))
                     (begin
                       (false-if-exception (start-service 'sops-secret-value))
                       (equal? '("." "..") (scandir "/run/secrets")))))
             marionette))

          (test-assert "the log says why"
            (log-contains? "secret 'value': refusing to write to \
/run/secrets, which is not a RAM file system"))

          ;; Show what the services logged, for whoever reads the test log.
          (display
           (marionette-eval
            '(begin
               (use-modules (ice-9 rdelim))
               (call-with-input-file "/var/log/messages"
                 (lambda (port)
                   (let loop ((lines '()))
                     (let ((line (read-line port)))
                       (cond ((eof-object? line)
                              (string-join (reverse lines) "\n" 'suffix))
                             ((or (string-contains line "secret '")
                                  (string-contains line "undeclared secret"))
                              (loop (cons line lines)))
                             (else (loop lines))))))))
            marionette))

          (test-end))))

  (gexp->derivation "sops-secrets-test" test))

(define %test-sops-secrets
  (system-test
   (name "sops-secrets")
   (description "Check that sops secrets, from files on the machine or in the
store, are installed in RAM with the declared owner and mode, that services
wait for them, that a secret that cannot be decrypted only affects its
consumers, that edited files are picked up, and that reconfiguring replaces and
removes secrets.")
   (value (run-sops-secrets-test))))

;;; secrets.scm ends here
