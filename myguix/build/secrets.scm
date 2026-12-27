;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Ayan Das <bvits@riseup.net>

(define-module (myguix build secrets)
  #:use-module (guix build syscalls)
  #:use-module (guix build utils)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 match)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:export (ram-backed-directory?
            user-secrets-directory
            user-age-key-file
            install-secret
            prune-secrets
            ensure-age-key))

;;; Commentary:
;;;
;;; Code run on the target machine for (myguix services secrets) and
;;; (myguix home services secrets): installing one decrypted secret, removing
;;; secrets that are no longer declared, and creating the machine's age key.
;;; None of it runs when a configuration is evaluated, and plaintext only
;;; ever goes to a RAM file system.
;;;
;;; Code:

(define %ramfs-magic #x858458f6)
(define %tmpfs-magic #x01021994)

(define (ram-backed-directory? directory)
  "Return true if DIRECTORY is on a file system that keeps its contents in
memory only, ramfs or tmpfs."
  (match (false-if-exception (statfs directory))
    (#f #f)
    (fs (and (memv (file-system-type fs)
                   (list %ramfs-magic %tmpfs-magic))
             #t))))

(define (home-directory)
  (or (getenv "HOME")
      (passwd:dir (getpwuid (getuid)))))

(define (user-secrets-directory)
  "Return the directory where Guix Home installs the user's secrets."
  (string-append (or (getenv "XDG_RUNTIME_DIR")
                     (string-append "/run/user/"
                                    (number->string (getuid))))
                 "/secrets"))

(define (user-age-key-file)
  "Return the age identity file that sops itself reads by default."
  (string-append (or (getenv "XDG_CONFIG_HOME")
                     (string-append (home-directory) "/.config"))
                 "/sops/age/keys.txt"))

(define (report fmt . args)
  (apply format (current-error-port) fmt args)
  (newline (current-error-port)))

(define (exception->string key args)
  (match args
    ((_ (? string? message) (? list? arguments) . _)
     (apply format #f message arguments))
    (_ (format #f "~a: ~s" key args))))

(define* (install-secret #:key name sops source extract directory
                         key-file public-key-file
                         user group (mode #o400) create-directory?)
  "Decrypt SOURCE, a file encrypted with SOPS, using the age identities in
KEY-FILE, and install the plaintext as DIRECTORY/NAME with MODE.  When USER
and GROUP are true and we are root, the file belongs to them.  When EXTRACT is
a string such as \"[\\\"db\\\"][\\\"password\\\"]\", install only that value.

The secret is first written to a private temporary file next to its target
and then renamed over it, so readers see either the previous secret or the new
one.  Nothing is written unless DIRECTORY is a RAM file system.  Return #t on
success; on failure, report why, leave any previous secret in place, and
return #f."
  (define target (string-append directory "/" name))

  (define (fail fmt . args)
    (apply report (string-append "secret '~a': " fmt) name args)
    #f)

  (define (owner)
    ;; Return the UID and GID to give the secret, or #f.
    (and user group (zero? (getuid))
         (cons (passwd:uid (getpwnam user))
               (group:gid (getgrnam group)))))

  (define (decrypt port)
    ;; Run sops with an empty environment apart from the key file, so it
    ;; cannot prompt for a passphrase or fall back to another identity.
    (let* ((input (open-input-file "/dev/null"))
           (pid (spawn sops
                       `("sops" "decrypt"
                         ,@(if extract (list "--extract" extract) '())
                         ,source)
                       #:environment (list (string-append "SOPS_AGE_KEY_FILE="
                                                          key-file))
                       #:input input
                       #:output port))
           (status (cdr (waitpid pid))))
      (close-port input)
      (or (status:exit-val status) 1)))

  (define (install)
    (let* ((ids (owner))
           (port (mkstemp (string-append directory "/." name "-XXXXXX")))
           (temporary (port-filename port)))
      (catch #t
        (lambda ()
          (let ((status (decrypt port)))
            (close-port port)
            (cond ((zero? status)
                   (when ids
                     (chown temporary (car ids) (cdr ids)))
                   (chmod temporary mode)
                   (rename-file temporary target)
                   (format #t "secret '~a' installed as ~a~%" name target)
                   #t)
                  (else
                   (delete-file temporary)
                   (fail "sops could not decrypt ~a" source)
                   (report "secret '~a': if that file is not encrypted for \
this machine, add this machine's public key~a to its recipients, for example \
in .sops.yaml followed by 'sops updatekeys', and reconfigure."
                           name
                           (if (and public-key-file
                                    (file-exists? public-key-file))
                               (string-append " (" public-key-file ")")
                               (string-append " ('age-keygen -y " key-file
                                              "')")))
                   #f))))
        (lambda (key . args)
          (false-if-exception (close-port port))
          (false-if-exception (delete-file temporary))
          (fail "~a" (exception->string key args))))))

  (when (and create-directory? (not (file-exists? directory)))
    (mkdir directory #o700))

  (cond ((not (file-exists? directory))
         (fail "~a does not exist" directory))
        ((not (ram-backed-directory? directory))
         (fail "refusing to write to ~a, which is not a RAM file system"
               directory))
        ((not (file-exists? key-file))
         (fail "age key ~a does not exist" key-file))
        ((not (file-exists? source))
         (fail "encrypted file ~a does not exist" source))
        ((and user group (zero? (getuid))
              (not (false-if-exception (getpwnam user))))
         (fail "user '~a' does not exist" user))
        ((and user group (zero? (getuid))
              (not (false-if-exception (getgrnam group))))
         (fail "group '~a' does not exist" group))
        (else
         (install))))

(define (prune-secrets directory names)
  "Delete the files in DIRECTORY whose name is not in NAMES: secrets that are
no longer declared and temporary files left by an interrupted installation.
Do nothing unless DIRECTORY is a RAM file system."
  (when (and (file-exists? directory)
             (ram-backed-directory? directory))
    (for-each (lambda (file)
                (unless (member file names)
                  (let ((file-name (string-append directory "/" file)))
                    (catch 'system-error
                      (lambda ()
                        (delete-file file-name)
                        (format #t "removed undeclared secret ~a~%"
                                file-name))
                      (lambda args
                        (report "warning: could not remove ~a: ~a" file-name
                                (strerror (system-error-errno args))))))))
              (or (scandir directory
                           (lambda (file)
                             (not (member file '("." "..")))))
                  '()))))

(define (age-public-key age-keygen key-file)
  "Return the public key of the age identity in KEY-FILE."
  (let* ((pipe (open-pipe* OPEN_READ age-keygen "-y" key-file))
         (public-key (get-string-all pipe)))
    (unless (zero? (status:exit-val (close-pipe pipe)))
      (error "age-keygen could not read" key-file))
    public-key))

(define* (ensure-age-key key-file #:key age-keygen public-key-file)
  "Create the age identity KEY-FILE with AGE-KEYGEN unless it already exists,
readable by root only, and write its public key to PUBLIC-KEY-FILE.  An
existing key is never replaced."
  (unless (file-exists? key-file)
    (mkdir-p (dirname key-file))
    (let ((previous (umask #o077)))
      (dynamic-wind
        (const #t)
        (lambda ()
          (invoke age-keygen "-o" key-file))
        (lambda ()
          (umask previous))))
    (chmod key-file #o400)
    (format #t "created age key ~a~%" key-file))

  (when public-key-file
    (let ((public-key (age-public-key age-keygen key-file)))
      (unless (equal? public-key
                      (false-if-exception
                       (call-with-input-file public-key-file get-string-all)))
        (let ((new (string-append public-key-file ".new")))
          (call-with-output-file new
            (lambda (port)
              (display public-key port)))
          (chmod new #o444)
          (rename-file new public-key-file))))))

;;; secrets.scm ends here
