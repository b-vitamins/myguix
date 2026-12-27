;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2024-2026 Ayan Das <bvits@riseup.net>

(define-module (myguix services oci-containers)
  #:use-module (gnu services)
  #:use-module (gnu services configuration)
  #:use-module (gnu services containers)
  #:use-module (guix diagnostics)
  #:use-module (guix gexp)
  #:use-module (guix i18n)
  #:use-module (myguix services secrets)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-34)
  #:re-export (oci-service-type)
  #:export (oci-grobid-configuration
            oci-grobid-configuration?
            oci-grobid-configuration-fields
            oci-grobid-configuration->oci-container-configuration
            oci-grobid-service-type

            oci-meilisearch-configuration
            oci-meilisearch-configuration?
            oci-meilisearch-configuration-fields
            oci-meilisearch-configuration->oci-container-configuration
            oci-meilisearch-service-type

            oci-minio-configuration
            oci-minio-configuration?
            oci-minio-configuration-fields
            oci-minio-configuration->oci-container-configuration
            oci-minio-service-type

            oci-neo4j-configuration
            oci-neo4j-configuration?
            oci-neo4j-configuration-fields
            oci-neo4j-configuration->oci-container-configuration
            oci-neo4j-service-type

            oci-qdrant-configuration
            oci-qdrant-configuration?
            oci-qdrant-configuration-fields
            oci-qdrant-configuration->oci-container-configuration
            oci-qdrant-service-type))

;;; Commentary:
;;;
;;; Services running applications in OCI containers, on top of
;;; 'oci-service-type'.  Each one has a configuration record and creates the
;;; directories its container keeps data in.
;;;
;;; Applications that require authentication take their credentials as an
;;; environment file outside the store: a 'sops-secret', which the service
;;; adds to 'sops-secrets-service-type' and waits for, or the absolute name of
;;; a file provisioned some other way.  Docker or Podman read it when the
;;; container starts, so credentials never enter the store.  Containers share
;;; the host network and, by default, listen on the loopback interface only.
;;;
;;; Code:


;;;
;;; Shared definitions.
;;;

(define (credentials? value)
  (or (sops-secret? value)
      (string? value)))

(define (sanitize-credentials value)
  (cond ((sops-secret? value) value)
        ((and (string? value) (absolute-file-name? value)) value)
        (else
         (raise (formatted-message
                 (G_ "container credentials must be a 'sops-secret' or the \
absolute name of an environment file, but ~s was given")
                 value)))))

(define (credentials-file credentials)
  "Return the name of the environment file holding CREDENTIALS."
  (if (sops-secret? credentials)
      (sops-secret-target credentials)
      credentials))

(define (credentials-requirement credentials)
  "Return the Shepherd services providing CREDENTIALS."
  (if (sops-secret? credentials)
      (list (sops-secret-shepherd-name credentials))
      '()))

(define (credentials-secrets credentials)
  "Return the secrets to add to 'sops-secrets-service-type' for CREDENTIALS."
  (if (sops-secret? credentials)
      (list credentials)
      '()))

(define (environment-variables? value)
  (and (list? value)
       (every (lambda (variable)
                (and (pair? variable)
                     (string? (car variable))
                     (string? (cdr variable))))
              value)))

(define (data-directories-activation directories)
  "Return an activation gexp creating DIRECTORIES."
  (with-imported-modules '((guix build utils))
    #~(begin
        (use-modules (guix build utils))
        (for-each mkdir-p '#$directories))))

(define* (container-service-type name compute
                                 #:key credentials directories
                                 default description)
  "Return a service type called NAME whose value is turned into an
<oci-container-configuration> by COMPUTE.  CREDENTIALS and DIRECTORIES are
procedures returning the credentials and the data directories of a value."
  (service-type
   (name name)
   (extensions
    (append
     (list (service-extension oci-service-type
                              (lambda (config)
                                (oci-extension
                                 (containers (list (compute config)))))))
     (if credentials
         (list (service-extension sops-secrets-service-type
                                  (compose credentials-secrets credentials)))
         '())
     (if directories
         (list (service-extension activation-service-type
                                  (compose data-directories-activation
                                           directories)))
         '())))
   (default-value default)
   (description description)))


;;;
;;; GROBID.
;;;

(define-configuration/no-serialization oci-grobid-configuration
  (image
   (string "grobid/grobid:0.9.0-full")
   "The GROBID image.  GROBID listens on port 8070 of all interfaces.")
  (environment
   (environment-variables '())
   "Extra environment variables for the container, as pairs of strings.")
  (extra-arguments
   (list-of-strings '())
   "Extra arguments for @command{docker run}, such as GPU options.")
  (auto-start?
   (boolean #t)
   "Whether to start the container at boot.")
  (requirement
   (list-of-symbols '())
   "Extra Shepherd services to wait for."))

(define (oci-grobid-configuration->oci-container-configuration config)
  (oci-container-configuration
   (provision "oci-grobid")
   (image (oci-grobid-configuration-image config))
   (network "host")
   (environment (oci-grobid-configuration-environment config))
   (extra-arguments (oci-grobid-configuration-extra-arguments config))
   (auto-start? (oci-grobid-configuration-auto-start? config))
   (requirement (oci-grobid-configuration-requirement config))))

(define oci-grobid-service-type
  (container-service-type
   'oci-grobid
   oci-grobid-configuration->oci-container-configuration
   #:default (oci-grobid-configuration)
   #:description "Run GROBID, which extracts structured data from scholarly
documents, in an OCI container."))


;;;
;;; Meilisearch.
;;;

(define-configuration/no-serialization oci-meilisearch-configuration
  (image
   (string "getmeili/meilisearch:v1.37.0")
   "The Meilisearch image.")
  (address
   (string "127.0.0.1")
   "The address Meilisearch listens on.")
  (port
   (integer 7700)
   "The port Meilisearch listens on.")
  (data-directory
   (string "/var/lib/meilisearch/meili_data")
   "The host directory holding the database.")
  (credentials
   (credentials)
   "An environment file defining @env{MEILI_MASTER_KEY}: a @code{sops-secret},
or the absolute name of a file outside the store."
   (sanitizer sanitize-credentials))
  (environment
   (environment-variables '())
   "Extra environment variables for the container, as pairs of strings.")
  (extra-arguments
   (list-of-strings '())
   "Extra arguments for @command{docker run}.")
  (auto-start?
   (boolean #t)
   "Whether to start the container at boot.")
  (requirement
   (list-of-symbols '())
   "Extra Shepherd services to wait for."))

(define (oci-meilisearch-configuration->oci-container-configuration config)
  (let ((credentials (oci-meilisearch-configuration-credentials config)))
    (oci-container-configuration
     (provision "oci-meilisearch")
     (image (oci-meilisearch-configuration-image config))
     (network "host")
     (volumes `((,(oci-meilisearch-configuration-data-directory config)
                 . "/meili_data")))
     (environment
      (append `(("MEILI_HTTP_ADDR"
                 . ,(string-append (oci-meilisearch-configuration-address config)
                                   ":"
                                   (number->string
                                    (oci-meilisearch-configuration-port config))))
                ("MEILI_NO_ANALYTICS" . "true"))
              (oci-meilisearch-configuration-environment config)))
     (extra-arguments
      (append (list "--env-file" (credentials-file credentials))
              (oci-meilisearch-configuration-extra-arguments config)))
     (auto-start? (oci-meilisearch-configuration-auto-start? config))
     (requirement
      (append (credentials-requirement credentials)
              (oci-meilisearch-configuration-requirement config))))))

(define oci-meilisearch-service-type
  (container-service-type
   'oci-meilisearch
   oci-meilisearch-configuration->oci-container-configuration
   #:credentials oci-meilisearch-configuration-credentials
   #:directories (lambda (config)
                   (list (oci-meilisearch-configuration-data-directory
                          config)))
   #:description "Run the Meilisearch search engine in an OCI container."))


;;;
;;; MinIO.
;;;

(define-configuration/no-serialization oci-minio-configuration
  (image
   (string "minio/minio:RELEASE.2025-09-07T16-13-09Z")
   "The MinIO image.")
  (address
   (string "127.0.0.1")
   "The address the S3 API and the web console listen on.")
  (port
   (integer 9000)
   "The port of the S3 API.")
  (console-port
   (integer 9001)
   "The port of the web console.")
  (data-directory
   (string "/var/lib/minio/data")
   "The host directory holding the objects.")
  (credentials
   (credentials)
   "An environment file defining @env{MINIO_ROOT_USER} and
@env{MINIO_ROOT_PASSWORD}: a @code{sops-secret}, or the absolute name of a
file outside the store."
   (sanitizer sanitize-credentials))
  (environment
   (environment-variables '())
   "Extra environment variables for the container, as pairs of strings.")
  (extra-arguments
   (list-of-strings '())
   "Extra arguments for @command{docker run}.")
  (auto-start?
   (boolean #t)
   "Whether to start the container at boot.")
  (requirement
   (list-of-symbols '())
   "Extra Shepherd services to wait for."))

(define (oci-minio-configuration->oci-container-configuration config)
  (let ((credentials (oci-minio-configuration-credentials config))
        (address (oci-minio-configuration-address config)))
    (define (listen port)
      (string-append address ":" (number->string port)))

    (oci-container-configuration
     (provision "oci-minio")
     (image (oci-minio-configuration-image config))
     (network "host")
     (volumes `((,(oci-minio-configuration-data-directory config) . "/data")))
     (command
      (list "server" "/data"
            "--address" (listen (oci-minio-configuration-port config))
            "--console-address"
            (listen (oci-minio-configuration-console-port config))))
     (environment (oci-minio-configuration-environment config))
     (extra-arguments
      (append (list "--env-file" (credentials-file credentials))
              (oci-minio-configuration-extra-arguments config)))
     (auto-start? (oci-minio-configuration-auto-start? config))
     (requirement
      (append (credentials-requirement credentials)
              (oci-minio-configuration-requirement config))))))

(define oci-minio-service-type
  (container-service-type
   'oci-minio
   oci-minio-configuration->oci-container-configuration
   #:credentials oci-minio-configuration-credentials
   #:directories (lambda (config)
                   (list (oci-minio-configuration-data-directory config)))
   #:description "Run the MinIO object store in an OCI container."))


;;;
;;; Neo4j.
;;;

(define-configuration/no-serialization oci-neo4j-configuration
  (image
   (string "docker.io/library/neo4j:5.26.21-community")
   "The Neo4j image.")
  (address
   (string "127.0.0.1")
   "The address Neo4j listens on, for HTTP on port 7474 and Bolt on port
7687.")
  (data-directory
   (string "/var/lib/neo4j")
   "The host directory holding the @file{data}, @file{logs}, @file{import},
and @file{plugins} directories of Neo4j.")
  (credentials
   (credentials)
   "An environment file defining @env{NEO4J_AUTH}, as in
@samp{NEO4J_AUTH=neo4j/@var{password}}: a @code{sops-secret}, or the absolute
name of a file outside the store."
   (sanitizer sanitize-credentials))
  (plugins
   (list-of-strings '())
   "Plugins to install when the container starts, such as @code{\"apoc\"} and
@code{\"graph-data-science\"}.")
  (environment
   (environment-variables '())
   "Extra environment variables for the container, as pairs of strings, for
instance to size the heap with @env{NEO4J_server_memory_heap_max__size}.")
  (extra-arguments
   (list-of-strings '())
   "Extra arguments for @command{docker run}.")
  (auto-start?
   (boolean #t)
   "Whether to start the container at boot.")
  (requirement
   (list-of-symbols '())
   "Extra Shepherd services to wait for."))

(define (neo4j-directories config)
  (let ((directory (oci-neo4j-configuration-data-directory config)))
    (map (lambda (name)
           (string-append directory "/" name))
         '("data" "logs" "import" "plugins"))))

(define (oci-neo4j-configuration->oci-container-configuration config)
  (let ((credentials (oci-neo4j-configuration-credentials config))
        (plugins (oci-neo4j-configuration-plugins config)))
    (oci-container-configuration
     (provision "oci-neo4j")
     (image (oci-neo4j-configuration-image config))
     (network "host")
     (volumes (map cons
                   (neo4j-directories config)
                   '("/data" "/logs" "/var/lib/neo4j/import" "/plugins")))
     (environment
      (append `(("NEO4J_server_default__listen__address"
                 . ,(oci-neo4j-configuration-address config)))
              (if (null? plugins)
                  '()
                  `(("NEO4J_PLUGINS"
                     . ,(string-append
                         "["
                         (string-join (map object->string plugins) ",")
                         "]"))))
              (oci-neo4j-configuration-environment config)))
     (extra-arguments
      (append (list "--env-file" (credentials-file credentials)
                    "--ulimit" "nofile=262144:262144")
              (oci-neo4j-configuration-extra-arguments config)))
     (auto-start? (oci-neo4j-configuration-auto-start? config))
     (requirement
      (append (credentials-requirement credentials)
              (oci-neo4j-configuration-requirement config))))))

(define oci-neo4j-service-type
  (container-service-type
   'oci-neo4j
   oci-neo4j-configuration->oci-container-configuration
   #:credentials oci-neo4j-configuration-credentials
   #:directories neo4j-directories
   #:description "Run the Neo4j graph database in an OCI container."))


;;;
;;; Qdrant.
;;;

(define-configuration/no-serialization oci-qdrant-configuration
  (image
   (string "qdrant/qdrant:v1.17.0")
   "The Qdrant image.  For GPU indexing, use a @samp{-gpu-nvidia} image
along with @code{extra-arguments} such as @code{'(\"--runtime=nvidia\"
\"--gpus\" \"all\")} and the environment variable
@env{QDRANT__GPU__INDEXING}.")
  (address
   (string "127.0.0.1")
   "The address Qdrant listens on, for REST on port 6333 and gRPC on port
6334.")
  (data-directory
   (string "/var/lib/qdrant/data")
   "The host directory holding the collections.")
  (credentials
   (credentials)
   "An environment file defining @env{QDRANT__SERVICE__API_KEY}: a
@code{sops-secret}, or the absolute name of a file outside the store."
   (sanitizer sanitize-credentials))
  (environment
   (environment-variables '())
   "Extra environment variables for the container, as pairs of strings.")
  (extra-arguments
   (list-of-strings '())
   "Extra arguments for @command{docker run}.")
  (auto-start?
   (boolean #t)
   "Whether to start the container at boot.")
  (requirement
   (list-of-symbols '())
   "Extra Shepherd services to wait for."))

(define (oci-qdrant-configuration->oci-container-configuration config)
  (let ((credentials (oci-qdrant-configuration-credentials config)))
    (oci-container-configuration
     (provision "oci-qdrant")
     (image (oci-qdrant-configuration-image config))
     (network "host")
     (volumes `((,(oci-qdrant-configuration-data-directory config)
                 . "/qdrant/storage")))
     (environment
      (append `(("QDRANT__SERVICE__HOST"
                 . ,(oci-qdrant-configuration-address config)))
              (oci-qdrant-configuration-environment config)))
     (extra-arguments
      (append (list "--env-file" (credentials-file credentials)
                    "--ulimit" "nofile=500000:500000")
              (oci-qdrant-configuration-extra-arguments config)))
     (auto-start? (oci-qdrant-configuration-auto-start? config))
     (requirement
      (append (credentials-requirement credentials)
              (oci-qdrant-configuration-requirement config))))))

(define oci-qdrant-service-type
  (container-service-type
   'oci-qdrant
   oci-qdrant-configuration->oci-container-configuration
   #:credentials oci-qdrant-configuration-credentials
   #:directories (lambda (config)
                   (list (oci-qdrant-configuration-data-directory config)))
   #:description "Run the Qdrant vector database in an OCI container."))

;;; oci-containers.scm ends here
