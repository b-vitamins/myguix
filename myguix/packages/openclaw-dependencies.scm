;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (myguix packages openclaw-dependencies)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (guix build-system node)
  #:use-module (guix build-system copy)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (srfi srfi-1)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages xorg)
  #:use-module (gnu packages xdisorg))

;; Resolve shared versions only when an input thunk is forced, so loading
;; this module before node-pqrs does not create an eager module cycle.
(define (existing-node symbol)
  (module-ref (resolve-interface '(myguix packages node-pqrs)) symbol))

(define node-split2-4.2.0
  (package
    (name "node-split2")
    (version "4.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/split2" "/-/split2-"
                           version ".tgz"))
       (sha256
        (base32 "0m5z4zgfpwh4b65a457m3ymr4zbm35kbdbx8rmnzzi9g0iziw1p0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/mcollina/split2")
    (synopsis "split a Text Stream into a Line Stream, using Stream 3")
    (description "Split a Text Stream into a Line Stream, using Stream 3.")
    (license license:isc)))

(define node-pgpass-1.0.5
  (package
    (name "node-pgpass")
    (version "1.0.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pgpass" "/-/pgpass-"
                           version ".tgz"))
       (sha256
        (base32 "15w5dm57yk2g96cgzribnqsay3rz1x8c8nqbc3yhlhw6c6alqygz"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-split2-4.2.0))
    (home-page "https://github.com/hoegaarden/pgpass")
    (synopsis "Module for reading .pgpass")
    (description "Module for reading .pgpass.")
    (license license:expat)))

(define node-pg-pool-3.14.0
  (package
    (name "node-pg-pool")
    (version "3.14.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pg-pool" "/-/pg-pool-"
                           version ".tgz"))
       (sha256
        (base32 "06p7dj62kqapringifw62d20g2gw3v8w7j8kjc2slplxq0lqf2qb"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/brianc/node-postgres/tree/master/packages/pg-pool")
    (synopsis "Connection pool for node-postgres")
    (description "Connection pool for node-postgres.")
    (license license:expat)))

(define node-pg-cloudflare-1.4.1
  (package
    (name "node-pg-cloudflare")
    (version "1.4.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pg-cloudflare"
                           "/-/pg-cloudflare-" version ".tgz"))
       (sha256
        (base32 "1k1qxw8p8ysk65mdmayzli4n8wjxrih8zh6hpi2x51g8fl3i8fvs"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/brianc/node-postgres")
    (synopsis
     (string-append "socket implementation that can run on Cloudflare Workers using "
                    "native TCP connections."))
    (description
     "This package provides a socket implementation that can run on Cloudflare Workers
using native TCP connections.")
    (license license:expat)))

(define node-pg-connection-string-2.14.1
  (package
    (name "node-pg-connection-string")
    (version "2.14.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pg-connection-string"
                           "/-/pg-connection-string-" version ".tgz"))
       (sha256
        (base32 "1zzsbp3vg2nb2dy39939pckpzx577c3p915pdsvdhwf926brvxi2"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page
     (string-append "https://github.com/brianc/node-postgres/tree/master/packages/"
                    "pg-connection-string"))
    (synopsis "Functions for dealing with a PostgreSQL connection string")
    (description
     "This package provides functions for dealing with a @code{PostgreSQL} connection
string.")
    (license license:expat)))

(define node-pg-8.23.1
  (package
    (name "node-pg")
    (version "8.23.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pg" "/-/pg-" version
                           ".tgz"))
       (sha256
        (base32 "1rvxgppybsxr6508xrwipcvsgva824lrcqfrzc17qpy2ap3rjy8d"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-pg-connection-string-2.14.1
                  node-pg-cloudflare-1.4.1
                  node-pg-protocol-1.16.1
                  node-pg-types-2.2.0
                  node-pg-pool-3.14.0
                  node-pgpass-1.0.5))
    (home-page "https://github.com/brianc/node-postgres")
    (synopsis "PostgreSQL client - pure javascript & libpq with the same API")
    (description
     "@code{PostgreSQL} client - pure javascript & libpq with the same API.")
    (license license:expat)))

(define node-ws-8.22.0
  (package
    (name "node-ws")
    (version "8.22.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/ws" "/-/ws-" version
                           ".tgz"))
       (sha256
        (base32 "1j5bwyagz7a0vk0j61ikkfq15ah10ppm0gviqvxfh771nac3g6ya"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/websockets/ws")
    (synopsis
     (string-append "Simple to use, blazing fast and thoroughly tested websocket client "
                    "and server for Node.js"))
    (description
     "Simple to use, blazing fast and thoroughly tested websocket client and server for
Node.js.")
    (license license:expat)))

(define node-glob-13.0.7
  (package
    (name "node-glob")
    (version "13.0.7")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/glob" "/-/glob-"
                           version ".tgz"))
       (sha256
        (base32 "1m2z0sycw1a8aj1ic37867z86maw34q0jp9n4yf9vh31paa2jd2q"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-path-scurry-2.0.2)
                  node-minimatch-10.2.6
                  (existing-node 'node-minipass-7.1.3)))
    (home-page "https://github.com/isaacs/node-glob")
    (synopsis
     "the most correct and second fastest glob implementation in JavaScript")
    (description
     "The most correct and second fastest glob implementation in @code{JavaScript}.")
    (license license:blue-oak1.0.0)))

(define node-archy-1.0.0
  (package
    (name "node-archy")
    (version "1.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/archy" "/-/archy-"
                           version ".tgz"))
       (sha256
        (base32 "09hc6zazmw2gipca15hwhbny39xk3pia5zcvv0fg378xy60ajn8n"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/substack/node-archy")
    (synopsis "render nested hierarchies `npm ls` style with unicode pipes")
    (description
     "Render nested hierarchies @code{npm ls} style with unicode pipes.")
    (license license:expat)))

(define node-cidr-regex-7.1.2
  (package
    (name "node-cidr-regex")
    (version "7.1.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/cidr-regex"
                           "/-/cidr-regex-" version ".tgz"))
       (sha256
        (base32 "00sz9xxbgc02nd7dpcgrxzcc028055n19mnc5z5mi199ib33y1i6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://www.npmjs.com/package/node-cidr-regex")
    (synopsis
     (string-append "Regular expression for matching IP addresses in CIDR notation and "
                    "bare IP addresses"))
    (description
     "Regular expression for matching IP addresses in CIDR notation and bare IP
addresses.")
    (license license:bsd-2)))

(define node-is-cidr-7.0.3
  (package
    (name "node-is-cidr")
    (version "7.0.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/is-cidr" "/-/is-cidr-"
                           version ".tgz"))
       (sha256
        (base32 "1kld79s7nv51vjrd48xnyb13a3q72ygi6rzcmclg62nja9xmdyq9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-cidr-regex-7.1.2))
    (home-page "https://www.npmjs.com/package/node-is-cidr")
    (synopsis "Check if a string is an IP address in CIDR notation")
    (description "Check if a string is an IP address in CIDR notation.")
    (license license:bsd-2)))

(define node-libnpmorg-9.0.0
  (package
    (name "node-libnpmorg")
    (version "9.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmorg"
                           "/-/libnpmorg-" version ".tgz"))
       (sha256
        (base32 "10zj4vja1j4i377wjd89dnadl2c4ii2ddngks4gaxgnyykiah6gk"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npm-registry-fetch-20.0.2 node-aproba-2.1.0))
    (home-page "https://npmjs.com/package/libnpmorg")
    (synopsis "Programmatic api for `npm org` commands")
    (description "Programmatic api for @code{npm org} commands.")
    (license license:isc)))

(define node-binary-extensions-3.2.0
  (package
    (name "node-binary-extensions")
    (version "3.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/binary-extensions"
                           "/-/binary-extensions-" version ".tgz"))
       (sha256
        (base32 "0qffsng228l18djk2c6c8l20f92i5pl21nmm0dqny76c2ks5sakh"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/binary-extensions")
    (synopsis "List of binary file extensions")
    (description "List of binary file extensions.")
    (license license:expat)))

(define node-libnpmdiff-9.0.5
  (package
    (name "node-libnpmdiff")
    (version "9.0.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmdiff"
                           "/-/libnpmdiff-" version ".tgz"))
       (sha256
        (base32 "0x4np94qn9zsf3axhpkhcrisajdbiv49pjy1hakryid7pab4s54b"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-installed-package-contents-5.0.0
                  node-binary-extensions-3.2.0
                  node-npmcli-arborist-10.0.5
                  node-npm-package-arg-14.0.0
                  node-minimatch-10.2.6
                  node-pacote-22.0.1
                  (existing-node 'node-diff-8.0.4)
                  node-tar-7.5.24))
    (home-page "https://github.com/npm/cli")
    (synopsis "The registry diff")
    (description "The registry diff.")
    (license license:isc)))

(define node-libnpmexec-11.0.6
  (package
    (name "node-libnpmexec")
    (version "11.0.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmexec"
                           "/-/libnpmexec-" version ".tgz"))
       (sha256
        (base32 "1bm64rq1w0c85wj199ljz1mxqdpl0hwnsf6i2izc3nn4cg09y3ls"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-package-json-8.0.1
                  node-npmcli-run-script-11.0.1
                  node-gar-promise-retry-1.0.3
                  node-npmcli-arborist-10.0.5
                  node-npm-package-arg-14.0.0
                  node-walk-up-path-4.0.0
                  node-signal-exit-4.1.0
                  node-proc-log-7.0.0
                  node-ci-info-4.5.0
                  node-semver-7.8.6
                  node-pacote-22.0.1
                  node-read-6.0.0))
    (home-page "https://github.com/npm/cli")
    (synopsis "npm exec (npx) programmatic API")
    (description "@code{npm} exec (npx) programmatic API.")
    (license license:isc)))

(define node-libnpmfund-8.0.5
  (package
    (name "node-libnpmfund")
    (version "8.0.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmfund"
                           "/-/libnpmfund-" version ".tgz"))
       (sha256
        (base32 "1dk3jckkvb4s6yzh1kxnnff03kld2i2y6cc3cxhnqicjpjafk3ka"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-arborist-10.0.5))
    (home-page "https://github.com/npm/cli")
    (synopsis "Programmatic API for npm fund")
    (description "Programmatic API for npm fund.")
    (license license:isc)))

(define node-libnpmpack-10.0.5
  (package
    (name "node-libnpmpack")
    (version "10.0.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmpack"
                           "/-/libnpmpack-" version ".tgz"))
       (sha256
        (base32 "10qx83q5bjsldhdzwxfrnxcs0jn4777a1j743fa8wwyg6jcjn587"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-run-script-11.0.1 node-npmcli-arborist-10.0.5
                  node-npm-package-arg-14.0.0 node-pacote-22.0.1))
    (home-page "https://npmjs.com/package/libnpmpack")
    (synopsis "Programmatic API for the bits behind npm pack")
    (description "Programmatic API for the bits behind npm pack.")
    (license license:isc)))

(define node-aproba-2.1.0
  (package
    (name "node-aproba")
    (version "2.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/aproba" "/-/aproba-"
                           version ".tgz"))
       (sha256
        (base32 "03pslral8c5f6vhgpdjid9jr2kh51zrkg0dyzv6k6z5ym11l07yz"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/iarna/aproba")
    (synopsis
     "ridiculously light-weight argument validator (now browser friendly)")
    (description
     "This package provides a ridiculously light-weight argument validator (now browser
friendly).")
    (license license:isc)))

(define node-libnpmteam-9.0.0
  (package
    (name "node-libnpmteam")
    (version "9.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmteam"
                           "/-/libnpmteam-" version ".tgz"))
       (sha256
        (base32 "0pq8snkxkvry09yvvh4jm5shiycp9ink4ggxnpdjz4rfrr2s3m47"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npm-registry-fetch-20.0.2 node-aproba-2.1.0))
    (home-page "https://npmjs.com/package/libnpmteam")
    (synopsis "npm Team management APIs")
    (description "@code{npm} Team management APIs.")
    (license license:isc)))

(define node-text-table-0.2.0
  (package
    (name "node-text-table")
    (version "0.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/text-table"
                           "/-/text-table-" version ".tgz"))
       (sha256
        (base32 "0wn7i0zl0yi4j9hccnfiin9p77w5vlqlk2812ycp60q69iqgd0yq"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/substack/text-table")
    (synopsis "borderless text tables with alignment")
    (description "Borderless text tables with alignment.")
    (license license:expat)))

(define node-npm-profile-13.0.2
  (package
    (name "node-npm-profile")
    (version "13.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-profile"
                           "/-/npm-profile-" version ".tgz"))
       (sha256
        (base32 "02njh2n98rndd0i8gl4ljdp0qi88lq0ibc9jcb3ynkxqx3nkvxrg"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npm-registry-fetch-20.0.2 node-proc-log-7.0.0))
    (home-page "https://github.com/npm/npm-profile")
    (synopsis "Library for updating an npmjs.com profile")
    (description "Library for updating an npmjs.com profile.")
    (license license:isc)))

(define node-libnpmaccess-11.0.0
  (package
    (name "node-libnpmaccess")
    (version "11.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmaccess"
                           "/-/libnpmaccess-" version ".tgz"))
       (sha256
        (base32 "0xwgxxfngyjga3zz1p2i0y3yrpxsfbcwdfzdn2a708iiinngldim"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npm-registry-fetch-20.0.2 node-npm-package-arg-14.0.0))
    (home-page "https://npmjs.com/package/libnpmaccess")
    (synopsis "programmatic library for `npm access` commands")
    (description "Programmatic library for @code{npm access} commands.")
    (license license:isc)))

(define node-libnpmsearch-10.0.0
  (package
    (name "node-libnpmsearch")
    (version "10.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmsearch"
                           "/-/libnpmsearch-" version ".tgz"))
       (sha256
        (base32 "02mblifrbmq7ddlarv4q1xym8ca8qyv0wjaqp0zh4nqriab7pbhg"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npm-registry-fetch-20.0.2))
    (home-page "https://npmjs.com/package/libnpmsearch")
    (synopsis
     "Programmatic API for searching in npm and compatible registries")
    (description
     "Programmatic API for searching in npm and compatible registries.")
    (license license:isc)))

(define node-libnpmpublish-12.0.1
  (package
    (name "node-libnpmpublish")
    (version "12.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmpublish"
                           "/-/libnpmpublish-" version ".tgz"))
       (sha256
        (base32 "1rwxx5fcbz4hsp20441587riazgxjlpq4p1cxbmvmlimdxjyiyy3"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-package-json-8.0.1
                  node-npm-registry-fetch-20.0.2
                  node-npm-package-arg-14.0.0
                  node-sigstore-5.0.1
                  node-proc-log-7.0.0
                  node-ci-info-4.5.0
                  node-semver-7.8.6
                  node-ssri-14.0.0))
    (home-page "https://npmjs.com/package/libnpmpublish")
    (synopsis "Programmatic API for the bits behind npm publish and unpublish")
    (description
     "Programmatic API for the bits behind npm publish and unpublish.")
    (license license:isc)))

(define node-libnpmversion-9.0.0
  (package
    (name "node-libnpmversion")
    (version "9.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/libnpmversion"
                           "/-/libnpmversion-" version ".tgz"))
       (sha256
        (base32 "05pc5aibj7ix9ff5rkrabg1i3ldq43ys3vz1pj4gcx17l9zm399h"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-json-parse-even-better-errors-6.0.0
                  node-npmcli-run-script-11.0.1 node-npmcli-git-8.0.0
                  node-proc-log-7.0.0 node-semver-7.8.6))
    (home-page "https://github.com/npm/cli")
    (synopsis "library to do the things that 'npm version' does")
    (description "Library to do the things that npm version does.")
    (license license:isc)))

(define node-ci-info-4.5.0
  (package
    (name "node-ci-info")
    (version "4.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/ci-info" "/-/ci-info-"
                           version ".tgz"))
       (sha256
        (base32 "0d4h5wg290jwvw8xjzbfhpngxvwwmbixs5i1dclrsnzfgkm6sn5l"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/watson/ci-info")
    (synopsis
     "Get details about the current Continuous Integration environment")
    (description
     "Get details about the current Continuous Integration environment.")
    (license license:expat)))

(define node-npmcli-config-11.2.1
  (package
    (name "node-npmcli-config")
    (version "11.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/config"
                           "/-/config-" version ".tgz"))
       (sha256
        (base32 "0nqdjvzr7v2zphsk9skwwd29yhjcikf7x37k9413z8pk8x57pwv1"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-map-workspaces-6.0.1
                  node-npmcli-package-json-8.0.1
                  node-walk-up-path-4.0.0
                  node-proc-log-7.0.0
                  node-ci-info-4.5.0
                  node-semver-7.8.6
                  node-nopt-10.0.1
                  node-ini-7.0.0))
    (home-page "https://github.com/npm/cli")
    (synopsis "Configuration management for the npm cli")
    (description "Configuration management for the npm cli.")
    (license license:isc)))

(define node-supports-color-10.2.2
  (package
    (name "node-supports-color")
    (version "10.2.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/supports-color"
                           "/-/supports-color-" version ".tgz"))
       (sha256
        (base32 "1ds6wczss9vi0swx4wsxky7blw3h65n9ymqbailprz0y1mk97x5d"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/chalk/supports-color")
    (synopsis "Detect whether a terminal supports color")
    (description "Detect whether a terminal supports color.")
    (license license:expat)))

(define node-qrcode-terminal-0.12.0
  (package
    (name "node-qrcode-terminal")
    (version "0.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/qrcode-terminal"
                           "/-/qrcode-terminal-" version ".tgz"))
       (sha256
        (base32 "01m7l02y43lnpnh5mwi1crj0731ll87fjc7rlckxa2yqw3260qis"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/gtanner/qrcode-terminal")
    (synopsis "QRCodes, in the terminal")
    (description "QRCodes, in the terminal.")
    (license license:asl2.0)))

(define node-proggy-4.0.0
  (package
    (name "node-proggy")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/proggy" "/-/proggy-"
                           version ".tgz"))
       (sha256
        (base32 "10qvfzv8agrb418hn63j5ka1jaf1dn0nb86psci4pilaqhx30cd0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/proggy")
    (synopsis "Progress bar updates at a distance")
    (description "Progress bar updates at a distance.")
    (license license:isc)))

(define node-cmd-shim-9.0.2
  (package
    (name "node-cmd-shim")
    (version "9.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/cmd-shim"
                           "/-/cmd-shim-" version ".tgz"))
       (sha256
        (base32 "0nd97i34m9ds4dklgqgdp5jzw4liqzyx0mml3rvn5qh22ha4zpck"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/cmd-shim")
    (synopsis "Used in npm for command line application support")
    (description "Used in npm for command line application support.")
    (license license:isc)))

(define node-read-cmd-shim-7.0.1
  (package
    (name "node-read-cmd-shim")
    (version "7.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/read-cmd-shim"
                           "/-/read-cmd-shim-" version ".tgz"))
       (sha256
        (base32 "1sn7vqd75lrgx2094qg8kc0b9qbzy0ayym567vv1qjyaaw9apr0z"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/read-cmd-shim")
    (synopsis
     (string-append "Figure out what a cmd-shim is pointing at. This acts as the "
                    "equivalent of fs.readlink"))
    (description
     "Figure out what a cmd-shim is pointing at.  This acts as the equivalent of
fs.readlink.")
    (license license:isc)))

(define node-write-file-atomic-8.0.0
  (package
    (name "node-write-file-atomic")
    (version "8.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/write-file-atomic"
                           "/-/write-file-atomic-" version ".tgz"))
       (sha256
        (base32 "0s9wn8135ccprd5g9qvcw9rh09664szhdnhq5nwl6v00aknb6znl"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-signal-exit-4.1.0))
    (home-page "https://github.com/npm/write-file-atomic")
    (synopsis "Write files in an atomic fashion w/configurable ownership")
    (description "Write files in an atomic fashion w/configurable ownership.")
    (license license:isc)))

(define node-bin-links-7.0.1
  (package
    (name "node-bin-links")
    (version "7.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/bin-links"
                           "/-/bin-links-" version ".tgz"))
       (sha256
        (base32 "1mmgmlqjpfg23x25p3adb0mla253q9x6b67i0l9i5jhn8i2cynbn"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npm-normalize-package-bin-6.0.0
                  node-write-file-atomic-8.0.0 node-read-cmd-shim-7.0.1
                  node-proc-log-7.0.0 node-cmd-shim-9.0.2))
    (home-page "https://github.com/npm/bin-links")
    (synopsis "JavaScript package binary linker")
    (description "@code{JavaScript} package binary linker.")
    (license license:isc)))

(define node-treeverse-3.0.0
  (package
    (name "node-treeverse")
    (version "3.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/treeverse"
                           "/-/treeverse-" version ".tgz"))
       (sha256
        (base32 "15ab7k1qqs16rj0l170na8lwsm46c52m395wv6jiyysfndj49h9s"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/treeverse")
    (synopsis
     (string-append "Walk any kind of tree structure depth- or breadth-first. Supports "
                    "promises and advanced map-reduce operations with a very small API"))
    (description
     "Walk any kind of tree structure depth- or breadth-first.  Supports promises and
advanced map-reduce operations with a very small API.")
    (license license:isc)))

(define node-walk-up-path-4.0.0
  (package
    (name "node-walk-up-path")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/walk-up-path"
                           "/-/walk-up-path-" version ".tgz"))
       (sha256
        (base32 "1rmp7fdjk594vaq89q1m0mgqmwsz86g4ki3s5phpzryk9qai5qcd"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/isaacs/walk-up-path")
    (synopsis
     (string-append "Given a path string, return a generator that walks up the path, "
                    "emitting each dirname"))
    (description
     "Given a path string, return a generator that walks up the path, emitting each
dirname.")
    (license license:isc)))

(define node-postcss-selector-parser-7.2.1
  (package
    (name "node-postcss-selector-parser")
    (version "7.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/postcss-selector-parser"
             "/-/postcss-selector-parser-" version ".tgz"))
       (sha256
        (base32 "0mj9b2w65bd6fiv4n7xanak6s0y5pfp1858vpx6cx3zhvkb8qksc"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-util-deprecate-1.0.2)))
    (home-page "https://github.com/postcss/postcss-selector-parser")
    (synopsis
     "Selector parser with built in methods for working with selector strings")
    (description
     "Selector parser with built in methods for working with selector strings.")
    (license license:expat)))

(define node-npmcli-query-5.0.0
  (package
    (name "node-npmcli-query")
    (version "5.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/query"
                           "/-/query-" version ".tgz"))
       (sha256
        (base32 "0knblhdmvzbb9xhy8l37pqkbyrg3kmssvjz07wj3bxcp9f7zy463"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-postcss-selector-parser-7.2.1))
    (home-page "https://github.com/npm/query")
    (synopsis "npm query parser and tools")
    (description "@code{npm} query parser and tools.")
    (license license:isc)))

(define node-promise-call-limit-3.0.2
  (package
    (name "node-promise-call-limit")
    (version "3.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/promise-call-limit"
                           "/-/promise-call-limit-" version ".tgz"))
       (sha256
        (base32 "08wabw1lpfrwhyshc8y4y063abcq2vrymgjy1dkdd16l9mrd2yw9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/isaacs/promise-call-limit")
    (synopsis
     (string-append "Call an array of promise-returning functions, restricting "
                    "concurrency to a specified limit"))
    (description
     "Call an array of promise-returning functions, restricting concurrency to a
specified limit.")
    (license license:isc)))

(define node-json-stringify-nice-1.1.4
  (package
    (name "node-json-stringify-nice")
    (version "1.1.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/json-stringify-nice"
                           "/-/json-stringify-nice-" version ".tgz"))
       (sha256
        (base32 "1h98x1gmdkwxl1pr3f8fgag0jq3hvjx7sc4y54xjmhva6zmyw9pj"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/isaacs/json-stringify-nice")
    (synopsis
     (string-append "Stringify an object sorting scalars before objects, and defaulting "
                    "to 2-space indent"))
    (description
     "Stringify an object sorting scalars before objects, and defaulting to 2-space
indent.")
    (license license:isc)))

(define node-common-ancestor-path-2.0.0
  (package
    (name "node-common-ancestor-path")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/common-ancestor-path"
                           "/-/common-ancestor-path-" version ".tgz"))
       (sha256
        (base32 "06fp6vpcgq9yk9xghz5wpzj6a0fn3kimmlhyzmlynwylm49y7bkx"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/isaacs/common-ancestor-path")
    (synopsis "Find the common ancestor of 2 or more paths on Windows or Unix")
    (description
     "Find the common ancestor of 2 or more paths on Windows or Unix.")
    (license license:blue-oak1.0.0)))

(define node-promise-all-reject-late-1.0.1
  (package
    (name "node-promise-all-reject-late")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/promise-all-reject-late"
             "/-/promise-all-reject-late-" version ".tgz"))
       (sha256
        (base32 "1vjrj9zpdb48h3n0hwc935iywjqv6hc7mbcmxm4cn74nhgyl2ymm"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://www.npmjs.com/package/node-promise-all-reject-late")
    (synopsis
     "Like Promise.all, but save rejections until all promises are resolved")
    (description
     "Like Promise.all, but save rejections until all promises are resolved.")
    (license license:isc)))

(define node-npmcli-arborist-10.0.5
  (package
    (name "node-npmcli-arborist")
    (version "10.0.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/arborist"
                           "/-/arborist-" version ".tgz"))
       (sha256
        (base32 "0bwsvq118nk9mwss4z4w2ns0pz73cqha213snvl5hwgwlcxx5sya"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-installed-package-contents-5.0.0
                  node-isaacs-string-locale-compare-1.1.0
                  node-npmcli-metavuln-calculator-10.0.0
                  node-validate-npm-package-name-8.0.0
                  node-npmcli-name-from-folder-5.0.0
                  node-promise-all-reject-late-1.0.1
                  node-npmcli-map-workspaces-6.0.1
                  node-common-ancestor-path-2.0.0
                  node-npmcli-package-json-8.0.1
                  node-parse-conflict-json-6.0.0
                  node-json-stringify-nice-1.1.4
                  node-promise-call-limit-3.0.2
                  node-npm-registry-fetch-20.0.2
                  node-npm-install-checks-9.0.0
                  node-npmcli-run-script-11.0.1
                  node-gar-promise-retry-1.0.3
                  node-npm-pick-manifest-12.0.0
                  node-npmcli-node-gyp-6.0.0
                  node-npm-package-arg-14.0.0
                  node-hosted-git-info-10.1.1
                  node-npmcli-redact-5.0.0
                  node-npmcli-query-5.0.0
                  node-walk-up-path-4.0.0
                  node-npmcli-fs-6.0.0
                  node-treeverse-3.0.0
                  node-minimatch-10.2.6
                  node-lru-cache-11.5.3
                  node-bin-links-7.0.1
                  node-proc-log-7.0.0
                  node-cacache-21.0.2
                  node-semver-7.8.6
                  node-proggy-4.0.0
                  node-pacote-22.0.1
                  node-ssri-14.0.0
                  node-nopt-10.0.1
                  (existing-node 'node-diff-8.0.4)))
    (home-page "https://github.com/npm/cli")
    (synopsis "Manage node_modules trees")
    (description "Manage node_modules trees.")
    (license license:isc)))

(define node-npm-audit-report-8.0.0
  (package
    (name "node-npm-audit-report")
    (version "8.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-audit-report"
                           "/-/npm-audit-report-" version ".tgz"))
       (sha256
        (base32 "1w8gs2b0cnyhrzxg3hfyi79d5bw80kg27qj0dby2arymgg2qxd89"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/npm-audit-report")
    (synopsis
     (string-append "Given a response from the npm security api, render it into a "
                    "variety of security reports"))
    (description
     "Given a response from the npm security api, render it into a variety of security
reports.")
    (license license:isc)))

(define node-mute-stream-4.0.0
  (package
    (name "node-mute-stream")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/mute-stream"
                           "/-/mute-stream-" version ".tgz"))
       (sha256
        (base32 "1s4jdbjj22jqw4zy02505ln6a9bjygibni8i74ih0056jydqfnlz"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/mute-stream")
    (synopsis "Bytes go in, but they don't come out (when muted)")
    (description "Bytes go in, but they don't come out (when muted).")
    (license license:isc)))

(define node-read-6.0.0
  (package
    (name "node-read")
    (version "6.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/read" "/-/read-"
                           version ".tgz"))
       (sha256
        (base32 "0wr5yz5cbkf74i8dgvizw14z3xj0wiqq2zgh1c73wwn6i2dgv7wi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-mute-stream-4.0.0))
    (home-page "https://github.com/npm/read")
    (synopsis "read(1) for node programs")
    (description "@code{read(1)} for node programs.")
    (license license:isc)))

(define node-promzard-4.0.0
  (package
    (name "node-promzard")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/promzard"
                           "/-/promzard-" version ".tgz"))
       (sha256
        (base32 "028437j8r6yzmqxj612hgxgn0glafchknnjmrx51rr6ybv50v6hk"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-read-6.0.0))
    (home-page "https://github.com/npm/promzard")
    (synopsis "prompting wizardly")
    (description "Prompting wizardly.")
    (license license:isc)))

(define node-init-package-json-9.0.1
  (package
    (name "node-init-package-json")
    (version "9.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/init-package-json"
                           "/-/init-package-json-" version ".tgz"))
       (sha256
        (base32 "06jmlrgviibmjfjqxv7aq22j9alw5br1mjca4h3nh10l84vv0bn5"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-validate-npm-package-name-8.0.0
                  node-npmcli-package-json-8.0.1
                  node-npm-package-arg-14.0.0
                  node-promzard-4.0.0
                  node-semver-7.8.6
                  node-read-6.0.0))
    (home-page "https://github.com/npm/init-package-json")
    (synopsis "node module to get your node module started")
    (description
     "This package provides a node module to get your node module started.")
    (license license:isc)))

(define node-npm-user-validate-5.0.0
  (package
    (name "node-npm-user-validate")
    (version "5.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-user-validate"
                           "/-/npm-user-validate-" version ".tgz"))
       (sha256
        (base32 "0nr7bxwj3vxkfpa3pyh6k0i1szgdyncpkvvw0blvrbxb0jmsf93c"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/npm-user-validate")
    (synopsis "User validations for npm")
    (description "User validations for npm.")
    (license license:bsd-2)))

(define node-tiny-relative-date-2.0.2
  (package
    (name "node-tiny-relative-date")
    (version "2.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/tiny-relative-date"
                           "/-/tiny-relative-date-" version ".tgz"))
       (sha256
        (base32 "0jkrsy1jiq6s6r8v36g61bdagx7zmip4dspndih2l4z6fhm4hh59"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/wildlyinaccurate/relative-date")
    (synopsis "Tiny function that provides relative, human-readable dates")
    (description "Tiny function that provides relative, human-readable dates.")
    (license license:expat)))

(define node-just-diff-6.0.2
  (package
    (name "node-just-diff")
    (version "6.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/just-diff"
                           "/-/just-diff-" version ".tgz"))
       (sha256
        (base32 "0lm3bw14d9c48l91vv3lpsyg7nq95wmlm578n6k1266pxyyig37y"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/angus-c/just")
    (synopsis
     (string-append "Return an object representing the diffs between two objects. "
                    "Supports jsonPatch protocol"))
    (description
     "Return an object representing the diffs between two objects.  Supports
@code{jsonPatch} protocol.")
    (license license:expat)))

(define node-just-diff-apply-5.5.0
  (package
    (name "node-just-diff-apply")
    (version "5.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/just-diff-apply"
                           "/-/just-diff-apply-" version ".tgz"))
       (sha256
        (base32 "07rbih8yhlrlxq3g1li64ykqs6wmp614yvv73p0hh6p0d022fx3w"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/angus-c/just")
    (synopsis
     "Apply a diff to an object. Optionally supports jsonPatch protocol")
    (description
     "Apply a diff to an object.  Optionally supports @code{jsonPatch} protocol.")
    (license license:expat)))

(define node-parse-conflict-json-6.0.0
  (package
    (name "node-parse-conflict-json")
    (version "6.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/parse-conflict-json"
                           "/-/parse-conflict-json-" version ".tgz"))
       (sha256
        (base32 "1ifh8j9274iw6a3ckd51vgf38nfjqah2xqbad0gb0ynrwpv8lycp"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-json-parse-even-better-errors-6.0.0
                  node-just-diff-apply-5.5.0 node-just-diff-6.0.2))
    (home-page "https://github.com/npm/parse-conflict-json")
    (synopsis
     "Parse a JSON string that has git merge conflicts, resolving if possible")
    (description
     "Parse a JSON string that has git merge conflicts, resolving if possible.")
    (license license:isc)))

(define node-npmcli-name-from-folder-5.0.0
  (package
    (name "node-npmcli-name-from-folder")
    (version "5.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@npmcli/name-from-folder"
             "/-/name-from-folder-" version ".tgz"))
       (sha256
        (base32 "1svpqlmq58mn7i4lcd7izqj6gzk68dbs67w4cf20z96k01psiy89"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/name-from-folder")
    (synopsis "Get the package name from a folder path")
    (description "Get the package name from a folder path.")
    (license license:isc)))

(define node-npmcli-map-workspaces-6.0.1
  (package
    (name "node-npmcli-map-workspaces")
    (version "6.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/map-workspaces"
             "/-/map-workspaces-" version ".tgz"))
       (sha256
        (base32 "039kv3r4srzn471j6lxgr226ksg243n98xcank9lla8na72k615v"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-name-from-folder-5.0.0
                  node-npmcli-package-json-8.0.1 node-minimatch-11.0.9
                  node-glob-14.0.6))
    (home-page "https://github.com/npm/map-workspaces")
    (synopsis "Retrieves a name:pathname Map for a given workspaces config")
    (description
     "Retrieves a name:pathname Map for a given workspaces config.")
    (license license:isc)))

(define node-tufjs-canonical-json-2.0.0
  (package
    (name "node-tufjs-canonical-json")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@tufjs/canonical-json"
                           "/-/canonical-json-" version ".tgz"))
       (sha256
        (base32 "1kb6dcjmam94ira87wka8ri2kdg39jc7s0ygakg8ykralyfq75v6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page
     (string-append "https://github.com/theupdateframework/tuf-js/tree/main/packages/"
                    "canonical-json"))
    (synopsis "OLPC JSON canonicalization")
    (description "OLPC JSON canonicalization.")
    (license license:expat)))

(define node-tufjs-models-5.0.3
  (package
    (name "node-tufjs-models")
    (version "5.0.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@tufjs/models"
                           "/-/models-" version ".tgz"))
       (sha256
        (base32 "06lw1r1b9fv5js3pnfh8rvajpn6nwjhq2knczr9gr1lcvhvfp3c5"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-tufjs-canonical-json-2.0.0 node-minimatch-11.0.9))
    (home-page "https://github.com/theupdateframework/tuf-js/tree/main/packages/models")
    (synopsis "TUF metadata models")
    (description "TUF metadata models.")
    (license license:expat)))

(define node-tuf-js-6.0.3
  (package
    (name "node-tuf-js")
    (version "6.0.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/tuf-js" "/-/tuf-js-"
                           version ".tgz"))
       (sha256
        (base32 "02vhz884s02rqr5skpicg0j2bm4x746yllfw4cb6gzifw0qz4gz1"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-gar-promise-retry-1.0.3 node-tufjs-models-5.0.3
                  (existing-node 'node-debug-4.4.3)))
    (home-page "https://github.com/theupdateframework/tuf-js/tree/main/packages/client")
    (synopsis "JavaScript implementation of The Update Framework (TUF)")
    (description
     "@code{JavaScript} implementation of The Update Framework (TUF).")
    (license license:expat)))

(define node-sigstore-tuf-5.0.1
  (package
    (name "node-sigstore-tuf")
    (version "5.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@sigstore/tuf"
                           "/-/tuf-" version ".tgz"))
       (sha256
        (base32 "1jqa2g52jg55l412b5l8f7naxq9xk9fvcbvy8wqiap89q061hmsr"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-sigstore-protobuf-specs-0.5.2 node-tuf-js-6.0.3))
    (home-page "https://github.com/sigstore/sigstore-js/tree/main/packages/tuf")
    (synopsis "Client for the Sigstore TUF repository")
    (description "Client for the Sigstore TUF repository.")
    (license license:asl2.0)))

(define node-sigstore-sign-5.1.0
  (package
    (name "node-sigstore-sign")
    (version "5.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@sigstore/sign"
                           "/-/sign-" version ".tgz"))
       (sha256
        (base32 "1a23rnijnfxw7rlkz4n3xa3zrhnlckvshpxl9bliwzgpk87va2fp"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-sigstore-protobuf-specs-0.5.2
                  node-gar-promise-retry-1.0.3
                  node-make-fetch-happen-16.0.2
                  node-sigstore-bundle-5.0.1
                  node-sigstore-core-4.0.2
                  node-proc-log-7.0.0))
    (home-page "https://github.com/sigstore/sigstore-js/tree/main/packages/sign")
    (synopsis "Sigstore signing library")
    (description "Sigstore signing library.")
    (license license:asl2.0)))

(define node-sigstore-core-4.0.2
  (package
    (name "node-sigstore-core")
    (version "4.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@sigstore/core"
                           "/-/core-" version ".tgz"))
       (sha256
        (base32 "1fhh7pdl8ha289wd8za8hm49wixy3psd4k5s19s4xck5cfbf5mp0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/sigstore/sigstore-js/tree/main/packages/core")
    (synopsis "Base library for Sigstore")
    (description "Base library for Sigstore.")
    (license license:asl2.0)))

(define node-sigstore-bundle-5.0.1
  (package
    (name "node-sigstore-bundle")
    (version "5.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@sigstore/bundle"
                           "/-/bundle-" version ".tgz"))
       (sha256
        (base32 "1158b9qz5g43klmg0d21idsbgxfmi7r5hkcbl4pfyd52ac1mfzyf"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-sigstore-protobuf-specs-0.5.2))
    (home-page "https://github.com/sigstore/sigstore-js/tree/main/packages/bundle")
    (synopsis "Sigstore bundle type")
    (description "Sigstore bundle type.")
    (license license:asl2.0)))

(define node-sigstore-verify-4.1.4
  (package
    (name "node-sigstore-verify")
    (version "4.1.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@sigstore/verify"
                           "/-/verify-" version ".tgz"))
       (sha256
        (base32 "0f9i2zc83shfyl43bp6vsi1bvgxs9i8ah2mccq3pmz3gnnpz76m4"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-sigstore-protobuf-specs-0.5.2
                  node-sigstore-bundle-5.0.1 node-sigstore-core-4.0.2))
    (home-page "https://github.com/sigstore/sigstore-js/tree/main/packages/verify")
    (synopsis "Verification of Sigstore signatures")
    (description "Verification of Sigstore signatures.")
    (license license:asl2.0)))

(define node-sigstore-protobuf-specs-0.5.2
  (package
    (name "node-sigstore-protobuf-specs")
    (version "0.5.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@sigstore/protobuf-specs"
             "/-/protobuf-specs-" version ".tgz"))
       (sha256
        (base32 "0j5lrnlqfmnvlkyk2vjs1zkq8cbrwzg55cg0g14pk18dxlq37xar"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sigstore/protobuf-specs")
    (synopsis "code-signing for npm packages")
    (description "Code-signing for npm packages.")
    (license license:asl2.0)))

(define node-sigstore-5.0.1
  (package
    (name "node-sigstore")
    (version "5.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/sigstore"
                           "/-/sigstore-" version ".tgz"))
       (sha256
        (base32 "1kcckj9y3zzda1fj3b85r6dgm8d5v7vlnf1ja7p0k33abqmr388x"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-sigstore-protobuf-specs-0.5.2
                  node-sigstore-verify-4.1.4
                  node-sigstore-bundle-5.0.1
                  node-sigstore-sign-5.1.0
                  node-sigstore-core-4.0.2
                  node-sigstore-tuf-5.0.1))
    (home-page "https://github.com/sigstore/sigstore-js/tree/main/packages/client")
    (synopsis "code-signing for npm packages")
    (description "Code-signing for npm packages.")
    (license license:asl2.0)))

(define node-ignore-walk-9.0.1
  (package
    (name "node-ignore-walk")
    (version "9.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/ignore-walk"
                           "/-/ignore-walk-" version ".tgz"))
       (sha256
        (base32 "0v5gqibfdd9z9p04jlmzv21d0lhqjziwq8rlpzsr6h5zrn5v6z0g"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-minimatch-11.0.9))
    (home-page "https://github.com/npm/ignore-walk")
    (synopsis
     "Nested/recursive `.gitignore`/`.npmignore` parsing and filtering")
    (description
     "Nested/recursive @code{.gitignore}/@code{.npmignore} parsing and filtering.")
    (license license:isc)))

(define node-npm-packlist-11.3.2
  (package
    (name "node-npm-packlist")
    (version "11.3.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-packlist"
                           "/-/npm-packlist-" version ".tgz"))
       (sha256
        (base32 "0san2lkw4x283mn53z77y95jw4bm7d7bqsgdwq7613lg1nk8yij7"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-ignore-walk-9.0.1 node-proc-log-7.0.0 node-glob-14.0.6))
    (home-page "https://github.com/npm/npm-packlist")
    (synopsis
     "Get a list of the files to add from a folder into an npm package")
    (description
     "Get a list of the files to add from a folder into an npm package.")
    (license license:isc)))

(define node-tar-7.5.24
  (package
    (name "node-tar")
    (version "7.5.24")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/tar" "/-/tar-" version
                           ".tgz"))
       (sha256
        (base32 "1xl53mbawsyfj5b5wpzi2rnz9rf05sql25r606yd2f88n5xhwwn6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-isaacs-fs-minipass-4.0.1)
                  (existing-node 'node-minizlib-3.1.0)
                  (existing-node 'node-minipass-7.1.3)
                  (existing-node 'node-yallist-5.0.0)
                  (existing-node 'node-chownr-3.0.0)))
    (home-page "https://github.com/isaacs/node-tar")
    (synopsis "tar for node")
    (description "Tar for node.")
    (license license:blue-oak1.0.0)))

(define node-abbrev-5.0.0
  (package
    (name "node-abbrev")
    (version "5.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/abbrev" "/-/abbrev-"
                           version ".tgz"))
       (sha256
        (base32 "081p6m5sz9bky7b9rvxd35630zxf04j43msdph3qq557jymwlnv1"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/abbrev-js")
    (synopsis "Like ruby's abbrev module, but in js")
    (description "Like ruby's abbrev module, but in js.")
    (license license:isc)))

(define node-nopt-10.0.1
  (package
    (name "node-nopt")
    (version "10.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/nopt" "/-/nopt-"
                           version ".tgz"))
       (sha256
        (base32 "0m2g9hcwmhv1cx7min3grdlxhqckdgpiybahmmzfgg18gd08ikks"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-abbrev-5.0.0))
    (home-page "https://github.com/npm/nopt")
    (synopsis
     "Option parsing for Node, supporting types, shorthands, etc. Used by npm")
    (description
     "Option parsing for Node, supporting types, shorthands, etc.  Used by npm.")
    (license license:isc)))

(define node-env-paths-2.2.1
  (package
    (name "node-env-paths")
    (version "2.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/env-paths"
                           "/-/env-paths-" version ".tgz"))
       (sha256
        (base32 "17knwv8glmap1vcgca11h1r48hyards94slc83y9z02q857qj2ss"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/env-paths")
    (synopsis "Get paths for storing things like data, config, cache, etc")
    (description "Get paths for storing things like data, config, cache, etc.")
    (license license:expat)))

(define node-fdir-6.5.0
  (package
    (name "node-fdir")
    (version "6.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/fdir" "/-/fdir-"
                           version ".tgz"))
       (sha256
        (base32 "0pin1ngw51v3z7q8gs4q84bwwcw3pdyh29jk8351yahyygcxq794"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/thecodrr/fdir")
    (synopsis
     (string-append "The fastest directory crawler & globbing alternative to glob, "
                    "fast-glob, & tiny-glob. Crawls 1m files in < 1s"))
    (description
     "The fastest directory crawler & globbing alternative to glob, fast-glob, &
tiny-glob.  Crawls 1m files in < 1s.")
    (license license:expat)
    (inputs (list node-picomatch-4.0.7))))

(define node-picomatch-4.0.7
  (package
    (name "node-picomatch")
    (version "4.0.7")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/picomatch"
                           "/-/picomatch-" version ".tgz"))
       (sha256
        (base32 "1a20wz4mq49bigbh7dszhyaxz7d6358gv521izy9zgfdwcxlcyv9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/micromatch/picomatch")
    (synopsis
     (string-append "Blazing fast and accurate glob matcher written in JavaScript, with "
                    "no dependencies and full support for standard and extended Bash "
                    "glob features, including braces, extglobs, POSIX brackets, and "
                    "regular expressions"))
    (description
     "Blazing fast and accurate glob matcher written in @code{JavaScript}, with no
dependencies and full support for standard and extended Bash glob features,
including braces, extglobs, POSIX brackets, and regular expressions.")
    (license license:expat)))

(define node-tinyglobby-0.2.17
  (package
    (name "node-tinyglobby")
    (version "0.2.17")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/tinyglobby"
                           "/-/tinyglobby-" version ".tgz"))
       (sha256
        (base32 "0qmmih2r0i4379hrhd8cnjya15q9x8fd5q8kmirviy3mj6pazd5g"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-picomatch-4.0.7 node-fdir-6.5.0))
    (home-page "https://superchupu.dev/tinyglobby")
    (synopsis "fast and minimal alternative to globby and fast-glob")
    (description
     "This package provides a fast and minimal alternative to globby and fast-glob.")
    (license license:expat)))

(define node-graceful-fs-4.2.12
  (package
    (name "node-graceful-fs")
    (version "4.2.12")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/graceful-fs"
                           "/-/graceful-fs-" version ".tgz"))
       (sha256
        (base32 "0sncn21zbyzvqqnq7zmfz7bm3rfsd0mlac05022fkq24yinrxr2c"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/isaacs/node-graceful-fs")
    (synopsis "drop-in replacement for fs, making various improvements.")
    (description
     "This package provides a drop-in replacement for fs, making various improvements.")
    (license license:blue-oak1.0.0)))

(define node-exponential-backoff-3.1.3
  (package
    (name "node-exponential-backoff")
    (version "3.1.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/exponential-backoff"
                           "/-/exponential-backoff-" version ".tgz"))
       (sha256
        (base32 "09imj5s3cg4n0ikisg11bnn8dmhjv3za3n2d60frkyjqwkrh1pif"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/coveooss/exponential-backoff")
    (synopsis
     (string-append "utility that allows retrying a function with an exponential delay "
                    "between attempts."))
    (description
     "This package provides a utility that allows retrying a function with an
exponential delay between attempts.")
    (license license:asl2.0)))

(define node-node-gyp-13.1.0
  (package
    (name "node-node-gyp")
    (version "13.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/node-gyp"
                           "/-/node-gyp-" version ".tgz"))
       (sha256
        (base32 "07y7x0xqgm2iy6b7xsjrb62pv2gihrz0a3rr4f816i28jjj3qrhm"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-exponential-backoff-3.1.3
                  node-graceful-fs-4.2.12
                  node-tinyglobby-0.2.17
                  node-env-paths-2.2.1
                  node-proc-log-7.0.0
                  node-undici-8.14.0
                  node-semver-7.8.6
                  node-which-7.0.0
                  node-nopt-10.0.1
                  node-tar-7.5.24))
    (home-page "https://github.com/nodejs/node-gyp")
    (synopsis "Node.js native addon build tool")
    (description "Node.js native addon build tool.")
    (license license:expat)))

(define node-npmcli-node-gyp-6.0.0
  (package
    (name "node-npmcli-node-gyp")
    (version "6.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/node-gyp"
                           "/-/node-gyp-" version ".tgz"))
       (sha256
        (base32 "18qnmwdmy8kw5bfl9nrf3fhvy10p9wgf8w5dl5d33hj3g37s6paj"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/node-gyp")
    (synopsis "Tools for dealing with node-gyp packages")
    (description
     "This package provides tools for dealing with node-gyp packages.")
    (license license:isc)))

(define node-npmcli-run-script-11.0.1
  (package
    (name "node-npmcli-run-script")
    (version "11.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/run-script"
                           "/-/run-script-" version ".tgz"))
       (sha256
        (base32 "1cxirfp0r2li5bbizrv7ry04fqykw1m8zzyrizvxpxqgw9g16ncq"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-promise-spawn-10.0.1
                  node-npmcli-package-json-8.0.1 node-npmcli-node-gyp-6.0.0
                  node-proc-log-7.0.0 node-node-gyp-13.1.0))
    (home-page "https://github.com/npm/run-script")
    (synopsis
     "Run a lifecycle script for a package (descendant of npm-lifecycle)")
    (description
     "Run a lifecycle script for a package (descendant of npm-lifecycle).")
    (license license:isc)))

(define node-jsonparse-1.3.1
  (package
    (name "node-jsonparse")
    (version "1.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/jsonparse"
                           "/-/jsonparse-" version ".tgz"))
       (sha256
        (base32 "1kpz1flq77jsw3r0w6il48abclsq3sslcv5vx85hhxwg7bfjwv6g"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/creationix/jsonparse")
    (synopsis "This is a pure-js JSON streaming parser for node.js")
    (description "This is a pure-js JSON streaming parser for node.js.")
    (license license:expat)))

(define node-http-proxy-agent-9.1.0
  (package
    (name "node-http-proxy-agent")
    (version "9.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/http-proxy-agent"
                           "/-/http-proxy-agent-" version ".tgz"))
       (sha256
        (base32 "0vd7jypljz7ak2zy5hlrgagq8qvxys3pvc6nhkg9pgpa6z2z3329"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-proxy-agent-negotiate-1.1.0 node-agent-base-9.0.0
                  (existing-node 'node-debug-4.4.3)))
    (home-page "https://github.com/TooTallNate/proxy-agents")
    (synopsis "An HTTP(s) proxy `http.Agent` implementation for HTTP")
    (description "An HTTP(s) proxy @code{http.Agent} implementation for HTTP.")
    (license license:expat)))

(define node-proxy-agent-negotiate-1.1.0
  (package
    (name "node-proxy-agent-negotiate")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/proxy-agent-negotiate"
                           "/-/proxy-agent-negotiate-" version ".tgz"))
       (sha256
        (base32 "15qrra5km7sjly0mjs8q6r32w19sdn3ij779mzzv1a41sgaj7v3f"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/TooTallNate/proxy-agents")
    (synopsis "Negotiate/SPNEGO proxy authentication for proxy-agents")
    (description "Negotiate/SPNEGO proxy authentication for proxy-agents.")
    (license license:expat)))

(define node-https-proxy-agent-9.1.0
  (package
    (name "node-https-proxy-agent")
    (version "9.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/https-proxy-agent"
                           "/-/https-proxy-agent-" version ".tgz"))
       (sha256
        (base32 "1va0x7fvaa15xfnxk3zcbb5f8iymrdfkgklnhd76m48qsaw8cpzh"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-proxy-agent-negotiate-1.1.0 node-agent-base-9.0.0
                  (existing-node 'node-debug-4.4.3)))
    (home-page "https://github.com/TooTallNate/proxy-agents")
    (synopsis "An HTTP(s) proxy `http.Agent` implementation for HTTPS")
    (description "An HTTP(s) proxy @code{http.Agent} implementation for HTTPS.")
    (license license:expat)))

(define node-socks-2.8.11
  (package
    (name "node-socks")
    (version "2.8.11")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/socks" "/-/socks-"
                           version ".tgz"))
       (sha256
        (base32 "0ksjrrpvc3snvfgz2l0ff7i6ndgywx83pfkqazkrcg45y1i1qkgm"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (@ (gnu packages node-xyz) node-smart-buffer)
                  node-ip-address-10.7.7))
    (home-page "https://github.com/JoshGlazebrook/socks/")
    (synopsis
     (string-append "Fully featured SOCKS proxy client supporting SOCKSv4, SOCKSv4a, and "
                    "SOCKSv5. Includes Bind and Associate functionality"))
    (description
     "Fully featured SOCKS proxy client supporting SOCKSv4, SOCKSv4a, and SOCKSv5.
Includes Bind and Associate functionality.")
    (license license:expat)))

(define node-agent-base-9.0.0
  (package
    (name "node-agent-base")
    (version "9.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/agent-base"
                           "/-/agent-base-" version ".tgz"))
       (sha256
        (base32 "17x8rcirms5s8d21m7ldrfzkn3nvx3c6prhxk54npy2gjb7gwq93"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/TooTallNate/proxy-agents")
    (synopsis "Turn a function into an `http.Agent` instance")
    (description "Turn a function into an @code{http.Agent} instance.")
    (license license:expat)))

(define node-socks-proxy-agent-10.1.0
  (package
    (name "node-socks-proxy-agent")
    (version "10.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/socks-proxy-agent"
                           "/-/socks-proxy-agent-" version ".tgz"))
       (sha256
        (base32 "1hdawpl6mqvy3lhg4zn8m31482iacs2zvqc1ss0xzkyzqfsmaqa7"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-agent-base-9.0.0 node-socks-2.8.11
                  (existing-node 'node-debug-4.4.3)))
    (home-page "https://github.com/TooTallNate/proxy-agents")
    (synopsis "SOCKS proxy `http.Agent` implementation for HTTP and HTTPS")
    (description
     "This package provides a SOCKS proxy @code{http.Agent} implementation for HTTP and
HTTPS.")
    (license license:expat)))

(define node-npmcli-agent-5.0.2
  (package
    (name "node-npmcli-agent")
    (version "5.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/agent"
                           "/-/agent-" version ".tgz"))
       (sha256
        (base32 "1yaw6lb07ikrjvfi4a25cy04358p2wyspxdc5hg92y8ix2jyalfp"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-socks-proxy-agent-10.1.0 node-https-proxy-agent-9.1.0
                  node-http-proxy-agent-9.1.0 node-agent-base-9.0.0
                  node-lru-cache-11.5.3))
    (home-page "https://github.com/npm/agent")
    (synopsis "the http/https agent used by the npm cli")
    (description "The http/https agent used by the npm cli.")
    (license license:isc)))

(define node-npmcli-redact-5.0.0
  (package
    (name "node-npmcli-redact")
    (version "5.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/redact"
                           "/-/redact-" version ".tgz"))
       (sha256
        (base32 "1h92kgmw2sdlmbvf9i4zp90bfck4r2pmmmxln28pqhq62y303dzw"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/redact")
    (synopsis "Redact sensitive npm information from output")
    (description "Redact sensitive npm information from output.")
    (license license:isc)))

(define node-minipass-sized-2.0.0
  (package
    (name "node-minipass-sized")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/minipass-sized"
                           "/-/minipass-sized-" version ".tgz"))
       (sha256
        (base32 "01kdj1sj6ka9czfm43zdnv5j62xlp15hlclf7ss2rcbx38drwk2v"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-minipass-7.1.3)))
    (home-page "https://github.com/isaacs/minipass-sized")
    (synopsis
     (string-append "Minipass stream that raises an error if you get a different number "
                    "of bytes than expected"))
    (description
     "This package provides a Minipass stream that raises an error if you get a
different number of bytes than expected.")
    (license license:isc)))

(define node-minipass-fetch-6.0.1
  (package
    (name "node-minipass-fetch")
    (version "6.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/minipass-fetch"
                           "/-/minipass-fetch-" version ".tgz"))
       (sha256
        (base32 "08h5jn8v8pvz0n4yzbcnkwrjrmvw5n3yf9hvr2sdpv8prrpg3clg"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-minipass-sized-2.0.0
                  (existing-node 'node-minizlib-3.1.0)
                  (existing-node 'node-minipass-7.1.3)))
    (home-page "https://github.com/npm/minipass-fetch")
    (synopsis
     "An implementation of window.fetch in Node.js using Minipass streams")
    (description
     "An implementation of window.fetch in Node.js using Minipass streams.")
    (license license:expat)))

(define node-http-cache-semantics-4.3.0
  (package
    (name "node-http-cache-semantics")
    (version "4.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/http-cache-semantics"
                           "/-/http-cache-semantics-" version ".tgz"))
       (sha256
        (base32 "1vlkwlpzq9wh9vvbvxy2ik91cyir9df2n3igbvd58yaq25m1wpnp"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/kornelski/http-cache-semantics")
    (synopsis
     (string-append "Parses Cache-Control and other headers. Helps building correct HTTP "
                    "caches and proxies"))
    (description
     "Parses Cache-Control and other headers.  Helps building correct HTTP caches and
proxies.")
    (license license:bsd-2)))

(define node-make-fetch-happen-16.0.2
  (package
    (name "node-make-fetch-happen")
    (version "16.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/make-fetch-happen"
                           "/-/make-fetch-happen-" version ".tgz"))
       (sha256
        (base32 "0rpvyg7niym37liz9zidrvj2z7fns3367dcdbz2jykkk076gczag"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-http-cache-semantics-4.3.0
                  node-gar-promise-retry-1.0.3
                  node-minipass-pipeline-1.2.4
                  node-minipass-flush-1.0.7
                  node-minipass-fetch-6.0.1
                  node-npmcli-redact-5.0.0
                  node-npmcli-agent-5.0.2
                  node-negotiator-1.1.0
                  node-proc-log-7.0.0
                  (existing-node 'node-minipass-7.1.3)
                  node-cacache-21.0.2
                  node-ssri-14.0.0))
    (home-page "https://github.com/npm/make-fetch-happen")
    (synopsis "Opinionated, caching, retrying fetch client")
    (description "Opinionated, caching, retrying fetch client.")
    (license license:isc)))

(define node-npm-registry-fetch-20.0.2
  (package
    (name "node-npm-registry-fetch")
    (version "20.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-registry-fetch"
                           "/-/npm-registry-fetch-" version ".tgz"))
       (sha256
        (base32 "0hl55vkciz66s7lnispazi0q2gkvji3qpxv18f07q10xhd979qwd"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-make-fetch-happen-16.0.2
                  node-npm-package-arg-14.0.0
                  node-minipass-fetch-6.0.1
                  node-npmcli-redact-5.0.0
                  node-jsonparse-1.3.1
                  node-proc-log-7.0.0
                  (existing-node 'node-minizlib-3.1.0)
                  (existing-node 'node-minipass-7.1.3)))
    (home-page "https://github.com/npm/npm-registry-fetch")
    (synopsis "Fetch-based http client for use with npm registry APIs")
    (description "Fetch-based http client for use with npm registry APIs.")
    (license license:isc)))

(define node-ini-7.0.0
  (package
    (name "node-ini")
    (version "7.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/ini" "/-/ini-" version
                           ".tgz"))
       (sha256
        (base32 "0hkl6a19g9g4kdgga5ky7k7rwv4f7m42iryrq5x26485dlnqyz3y"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/ini")
    (synopsis "An ini encoder/decoder for node")
    (description "An ini encoder/decoder for node.")
    (license license:isc)))

(define node-validate-npm-package-name-8.0.0
  (package
    (name "node-validate-npm-package-name")
    (version "8.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/validate-npm-package-name"
             "/-/validate-npm-package-name-" version ".tgz"))
       (sha256
        (base32 "0723vzvx27ndnhvyck03wr401i4pwvrhifsxyapcwqz7xzxhk5gl"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/validate-npm-package-name")
    (synopsis
     "Give me a string and I'll tell you if it's a valid npm package name")
    (description
     "Give me a string and I'll tell you if it's a valid npm package name.")
    (license license:isc)))

(define node-npm-package-arg-14.0.0
  (package
    (name "node-npm-package-arg")
    (version "14.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-package-arg"
                           "/-/npm-package-arg-" version ".tgz"))
       (sha256
        (base32 "12pfxz9qzwqf1xc5h326n59sfdxnwqli28sigys12vw8g78i0dfr"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-validate-npm-package-name-8.0.0
                  node-hosted-git-info-10.1.1 node-proc-log-7.0.0
                  node-semver-7.8.6))
    (home-page "https://github.com/npm/npm-package-arg")
    (synopsis "Parse the things that can be arguments to `npm install`")
    (description "Parse the things that can be arguments to @code{npm install}.")
    (license license:isc)))

(define node-npm-install-checks-9.0.0
  (package
    (name "node-npm-install-checks")
    (version "9.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-install-checks"
                           "/-/npm-install-checks-" version ".tgz"))
       (sha256
        (base32 "0g592jac4z42wr8wz7lyjzi74wdgfzvdva73n9j5l4726693p0wi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-semver-7.8.6))
    (home-page "https://github.com/npm/npm-install-checks")
    (synopsis "Check the engines and platform fields in package.json")
    (description "Check the engines and platform fields in package.json.")
    (license license:bsd-2)))

(define node-npm-pick-manifest-12.0.0
  (package
    (name "node-npm-pick-manifest")
    (version "12.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-pick-manifest"
                           "/-/npm-pick-manifest-" version ".tgz"))
       (sha256
        (base32 "1q1b5fw8l1vimmjnhh4giglldvxviddk2c5qxacbk8spss9sm2r0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npm-normalize-package-bin-6.0.0
                  node-npm-install-checks-9.0.0 node-npm-package-arg-14.0.0
                  node-semver-7.8.6))
    (home-page "https://github.com/npm/npm-pick-manifest")
    (synopsis
     (string-append "Resolves a matching manifest from a package metadata document "
                    "according to standard npm semver resolution rules"))
    (description
     "Resolves a matching manifest from a package metadata document according to
standard npm semver resolution rules.")
    (license license:isc)))

(define node-gar-promise-retry-1.0.3
  (package
    (name "node-gar-promise-retry")
    (version "1.0.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@gar/promise-retry"
                           "/-/promise-retry-" version ".tgz"))
       (sha256
        (base32 "1vkyky9g6hbwqaqxsbwpik5r9pczx2g509l66c3jl19c41441vxw"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/wraithgar/node-promise-retry")
    (synopsis
     (string-append "Retries a function that returns a promise, leveraging the power of "
                    "the retry module"))
    (description
     "Retries a function that returns a promise, leveraging the power of the retry
module.")
    (license license:expat)))

(define node-npmcli-git-8.0.0
  (package
    (name "node-npmcli-git")
    (version "8.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/git" "/-/git-"
                           version ".tgz"))
       (sha256
        (base32 "1fsk1i71rsdn8hic56wpgbnayfs7fhjw3iyyfqy99i408id13sw2"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-promise-spawn-10.0.1
                  node-gar-promise-retry-1.0.3
                  node-npm-pick-manifest-12.0.0
                  node-lru-cache-11.5.3
                  node-proc-log-7.0.0
                  node-semver-7.8.6
                  node-which-7.0.0
                  node-ini-7.0.0))
    (home-page "https://github.com/npm/git")
    (synopsis "a util for spawning git from npm CLI contexts")
    (description "A util for spawning git from npm CLI contexts.")
    (license license:isc)))

(define node-spdx-exceptions-2.5.0
  (package
    (name "node-spdx-exceptions")
    (version "2.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/spdx-exceptions"
                           "/-/spdx-exceptions-" version ".tgz"))
       (sha256
        (base32 "0mijsdb3jiifcb2yf6srrc5nckwmc5s0wmpjb85bds0m4k95saf5"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/kemitchell/spdx-exceptions.json")
    (synopsis "list of SPDX standard license exceptions")
    (description "List of SPDX standard license exceptions.")
    (license license:cc-by3.0)))

(define node-spdx-license-ids-3.0.24
  (package
    (name "node-spdx-license-ids")
    (version "3.0.24")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/spdx-license-ids"
                           "/-/spdx-license-ids-" version ".tgz"))
       (sha256
        (base32 "175xj55vqvhvs76fm879xcswc814kc59mb4bimc5qvwapkmivjrc"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/jslicense/spdx-license-ids")
    (synopsis "list of SPDX license identifiers")
    (description "This package provides a list of SPDX license identifiers.")
    (license license:cc0)))

(define node-spdx-expression-parse-4.0.0
  (package
    (name "node-spdx-expression-parse")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/spdx-expression-parse"
                           "/-/spdx-expression-parse-" version ".tgz"))
       (sha256
        (base32 "177s9jd9bbzz3baslj2d577iplx7fk05icsqkgqgsww3mx8krpr9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-spdx-license-ids-3.0.24 node-spdx-exceptions-2.5.0))
    (home-page "https://github.com/jslicense/spdx-expression-parse.js")
    (synopsis "parse SPDX license expressions")
    (description "Parse SPDX license expressions.")
    (license license:expat)))

(define node-npmcli-package-json-8.0.1
  (package
    (name "node-npmcli-package-json")
    (version "8.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/package-json"
                           "/-/package-json-" version ".tgz"))
       (sha256
        (base32 "0p3vjaa47bdmjz2dzjh5bnbk41jcbnxb04fqqsv4vj9yyk62ibdn"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-json-parse-even-better-errors-6.0.0
                  node-spdx-expression-parse-4.0.0
                  node-hosted-git-info-10.1.1
                  node-npmcli-git-8.0.0
                  node-proc-log-7.0.0
                  node-semver-7.8.6
                  node-glob-14.0.6))
    (home-page "https://github.com/npm/package-json")
    (synopsis "Programmatic API to update package.json")
    (description "Programmatic API to update package.json.")
    (license license:isc)))

(define node-isexe-4.0.0
  (package
    (name "node-isexe")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/isexe" "/-/isexe-"
                           version ".tgz"))
       (sha256
        (base32 "18i8pch2c69l71jvw9yl1wdk8ws6fl7z14iixcr9k6xfqgimngf3"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/isaacs/isexe")
    (synopsis "Minimal module to check if a file is executable")
    (description "Minimal module to check if a file is executable.")
    (license license:blue-oak1.0.0)))

(define node-which-7.0.0
  (package
    (name "node-which")
    (version "7.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/which" "/-/which-"
                           version ".tgz"))
       (sha256
        (base32 "0s14dk0g6gw65bxfvymbavabgw26bpcdl0fbh5mprhs6fkjq0zm4"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-isexe-4.0.0))
    (home-page "https://github.com/npm/node-which")
    (synopsis
     "Like which(1) unix command. Find the first instance of an executable in the PATH")
    (description
     "Like which(1) unix command.  Find the first instance of an executable in the PATH.")
    (license license:isc)))

(define node-npmcli-promise-spawn-10.0.1
  (package
    (name "node-npmcli-promise-spawn")
    (version "10.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/promise-spawn"
                           "/-/promise-spawn-" version ".tgz"))
       (sha256
        (base32 "1v857m52m9741li4apsw8i8rxpr90fwnrbvznl745fc486sy4w64"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-which-7.0.0))
    (home-page "https://github.com/npm/promise-spawn")
    (synopsis "spawn processes the way the npm cli likes to do")
    (description "Spawn processes the way the npm cli likes to do.")
    (license license:isc)))

(define node-npm-bundled-6.0.0
  (package
    (name "node-npm-bundled")
    (version "6.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-bundled"
                           "/-/npm-bundled-" version ".tgz"))
       (sha256
        (base32 "0dkxr6qqn4rac9k2hh7847yirxq33m8ymp9ddnim5wqdgs3bamww"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npm-normalize-package-bin-6.0.0))
    (home-page "https://github.com/npm/npm-bundled")
    (synopsis
     (string-append "list things in node_modules that are bundledDependencies, or "
                    "transitive dependencies thereof"))
    (description
     "List things in node_modules that are @code{bundledDependencies}, or transitive
dependencies thereof.")
    (license license:isc)))

(define node-npm-normalize-package-bin-6.0.0
  (package
    (name "node-npm-normalize-package-bin")
    (version "6.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/npm-normalize-package-bin"
             "/-/npm-normalize-package-bin-" version ".tgz"))
       (sha256
        (base32 "0z0ylsaas814mvz5k6jjch40qwpnf61yazzp4vd7090nq12y7kv9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/npm-normalize-package-bin")
    (synopsis
     "Turn any flavor of allowable package.json bin into a normalized object")
    (description
     "Turn any flavor of allowable package.json bin into a normalized object.")
    (license license:isc)))

(define node-npmcli-installed-package-contents-5.0.0
  (package
    (name "node-npmcli-installed-package-contents")
    (version "5.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@npmcli/installed-package-contents"
             "/-/installed-package-contents-" version ".tgz"))
       (sha256
        (base32 "1rw834k6c93yk21f22l76gaijdbcb15a8sx5i0anb8szhmzliv88"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npm-normalize-package-bin-6.0.0 node-npm-bundled-6.0.0))
    (home-page "https://github.com/npm/installed-package-contents")
    (synopsis
     (string-append "Get the list of files installed in a package in node_modules, "
                    "including bundled dependencies"))
    (description
     "Get the list of files installed in a package in node_modules, including bundled
dependencies.")
    (license license:isc)))

(define node-pacote-22.0.1
  (package
    (name "node-pacote")
    (version "22.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pacote" "/-/pacote-"
                           version ".tgz"))
       (sha256
        (base32 "1gkf7jjc55i8d1hj11g9330wbvfg99xpqxszzf0xfhl7hdmcv5vx"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-npmcli-installed-package-contents-5.0.0
                  node-npmcli-promise-spawn-10.0.1
                  node-npmcli-package-json-8.0.1
                  node-npm-registry-fetch-20.0.2
                  node-npmcli-run-script-11.0.1
                  node-gar-promise-retry-1.0.3
                  node-npm-pick-manifest-12.0.0
                  node-npm-package-arg-14.0.0
                  node-npm-packlist-11.3.2
                  node-fs-minipass-3.0.3
                  node-npmcli-git-8.0.0
                  node-sigstore-5.0.1
                  node-proc-log-7.0.0
                  (existing-node 'node-minipass-7.1.3)
                  node-cacache-21.0.2
                  node-ssri-14.0.0
                  node-tar-7.5.24))
    (home-page "https://github.com/npm/pacote")
    (synopsis "JavaScript package downloader")
    (description "@code{JavaScript} package downloader.")
    (license license:isc)))

(define node-isaacs-nonrecursive-glob-match-1.1.0
  (package
    (name "node-isaacs-nonrecursive-glob-match")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@isaacs/nonrecursive-glob-match"
             "/-/nonrecursive-glob-match-" version ".tgz"))
       (sha256
        (base32 "0n6n6yjcix6pwmh0civw9zs6ip5rq3bzqq01jlxsijlb31rb3snq"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://www.npmjs.com/package/node-isaacs-nonrecursive-glob-match")
    (synopsis
     "a single-path-portion glob matcher not subject to recursive backtracking ReDoS")
    (description
     "A single-path-portion glob matcher not subject to recursive backtracking
@code{ReDoS}.")
    (license license:blue-oak1.0.0)))

(define node-minimatch-11.0.9
  (package
    (name "node-minimatch")
    (version "11.0.9")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/minimatch"
                           "/-/minimatch-" version ".tgz"))
       (sha256
        (base32 "0qf6c3d5shym938n6xi4gmci89djdcrp1h9z2v4a8dxdm6l4p2pw"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-isaacs-nonrecursive-glob-match-1.1.0
                  node-brace-expansion-5.1.0))
    (home-page "https://github.com/isaacs/minimatch")
    (synopsis "a glob matcher in javascript")
    (description "A glob matcher in javascript.")
    (license license:blue-oak1.0.0)))

(define node-path-scurry-3.0.0
  (package
    (name "node-path-scurry")
    (version "3.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/path-scurry"
                           "/-/path-scurry-" version ".tgz"))
       (sha256
        (base32 "0xc6d1avlh1k3hxag1c690l7mvfnhf823fv31pq76narf0pqdm98"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-lru-cache-11.5.3
                  (existing-node 'node-minipass-7.1.3)))
    (home-page "https://github.com/isaacs/path-scurry")
    (synopsis "walk paths fast and efficiently")
    (description "Walk paths fast and efficiently.")
    (license license:blue-oak1.0.0)))

(define node-glob-14.0.6
  (package
    (name "node-glob")
    (version "14.0.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/glob" "/-/glob-"
                           version ".tgz"))
       (sha256
        (base32 "0rvl5sy6afz215mw6vnd5qkrndqryi9j0j89nx082h3x04q3ay15"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-path-scurry-3.0.0 node-minimatch-11.0.9
                  (existing-node 'node-minipass-7.1.3)))
    (home-page "https://github.com/isaacs/node-glob")
    (synopsis
     "the most correct and second fastest glob implementation in JavaScript")
    (description
     "The most correct and second fastest glob implementation in @code{JavaScript}.")
    (license license:blue-oak1.0.0)))

(define node-ssri-14.0.0
  (package
    (name "node-ssri")
    (version "14.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/ssri" "/-/ssri-"
                           version ".tgz"))
       (sha256
        (base32 "0xf19zw8y5jqwq4ssyd5gdm6210ag09gfff3zb5cj021q4bmyivr"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-minipass-7.1.3)))
    (home-page "https://github.com/npm/ssri")
    (synopsis
     (string-append "Standard Subresource Integrity library -- parses, serializes, "
                    "generates, and verifies integrity metadata according to the SRI "
                    "spec"))
    (description
     "Standard Subresource Integrity library -- parses, serializes, generates, and
verifies integrity metadata according to the SRI spec.")
    (license license:isc)))

(define node-npmcli-fs-6.0.0
  (package
    (name "node-npmcli-fs")
    (version "6.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@npmcli/fs" "/-/fs-"
                           version ".tgz"))
       (sha256
        (base32 "1ssdmljn7saivag46j31v9qpyk3m6pnzgps67akdbfmjyrv1rwh8"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-semver-7.8.6))
    (home-page "https://github.com/npm/fs")
    (synopsis "filesystem utilities for the npm cli")
    (description "Filesystem utilities for the npm cli.")
    (license license:isc)))

(define node-fs-minipass-3.0.3
  (package
    (name "node-fs-minipass")
    (version "3.0.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/fs-minipass"
                           "/-/fs-minipass-" version ".tgz"))
       (sha256
        (base32 "0n3a81cxq9nwjyrp5yyap7faqxmkwc4449dy4vc4lkmispfrhga1"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-minipass-7.1.3)))
    (home-page "https://github.com/npm/fs-minipass")
    (synopsis "fs read and write streams based on minipass")
    (description "@code{fs} read and write streams based on minipass.")
    (license license:isc)))

(define node-minipass-flush-1.0.7
  (package
    (name "node-minipass-flush")
    (version "1.0.7")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/minipass-flush"
                           "/-/minipass-flush-" version ".tgz"))
       (sha256
        (base32 "0fxkr90nwj653nz4lj3yvid710ql5wfljdwh9h703p105nwavfi6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-minipass-3.3.6))
    (home-page "https://github.com/isaacs/minipass-flush")
    (synopsis
     "Minipass stream that calls a flush function before emitting 'end'")
    (description
     "This package provides a Minipass stream that calls a flush function before
emitting end'.")
    (license license:blue-oak1.0.0)))

(define node-minipass-collect-2.0.1
  (package
    (name "node-minipass-collect")
    (version "2.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/minipass-collect"
                           "/-/minipass-collect-" version ".tgz"))
       (sha256
        (base32 "15s0gi6jh9ax3i2403lnm2gki44yyaz772k0w51ab7qbi56hjk8s"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-minipass-7.1.3)))
    (home-page "https://github.com/isaacs/minipass-collect")
    (synopsis "Minipass stream that collects all the data into a single chunk")
    (description
     "This package provides a Minipass stream that collects all the data into a single
chunk.")
    (license license:isc)))

(define node-yallist-4.0.0
  (package
    (name "node-yallist")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/yallist" "/-/yallist-"
                           version ".tgz"))
       (sha256
        (base32 "0jadz9mh1lzfk19bvqqlrg40ggfk2yyfyrpgj5c62dk54ym7h358"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/isaacs/yallist")
    (synopsis "Yet Another Linked List")
    (description "Yet Another Linked List.")
    (license license:isc)))

(define node-minipass-3.3.6
  (package
    (name "node-minipass")
    (version "3.3.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/minipass"
                           "/-/minipass-" version ".tgz"))
       (sha256
        (base32 "0pcyrxs22fnr6n1910qa7mpvdwfnxjvwnkwf5j04f6d28ds91lks"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-yallist-4.0.0))
    (home-page "https://github.com/isaacs/minipass")
    (synopsis "minimal implementation of a PassThrough stream")
    (description "Minimal implementation of a @code{PassThrough} stream.")
    (license license:isc)))

(define node-minipass-pipeline-1.2.4
  (package
    (name "node-minipass-pipeline")
    (version "1.2.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/minipass-pipeline"
                           "/-/minipass-pipeline-" version ".tgz"))
       (sha256
        (base32 "13q7asqh62g3cdypm8rgvyq72crns331a9hqg6w92qzx68wg4r0b"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-minipass-3.3.6))
    (home-page "https://www.npmjs.com/package/node-minipass-pipeline")
    (synopsis "create a pipeline of streams using Minipass")
    (description "Create a pipeline of streams using Minipass.")
    (license license:isc)))

(define node-cacache-21.0.2
  (package
    (name "node-cacache")
    (version "21.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/cacache" "/-/cacache-"
                           version ".tgz"))
       (sha256
        (base32 "1lk1q25ixbn3h975fpqvdfwgd7bi3b3qyskwl8m87kgnr6yrsl6r"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-minipass-pipeline-1.2.4
                  node-minipass-collect-2.0.1
                  node-minipass-flush-1.0.7
                  node-fs-minipass-3.0.3
                  node-npmcli-fs-6.0.0
                  node-lru-cache-11.5.3
                  (existing-node 'node-minipass-7.1.3)
                  node-p-map-7.1.1
                  node-ssri-14.0.0
                  node-glob-14.0.6))
    (home-page "https://github.com/npm/cacache")
    (synopsis
     (string-append "Fast, fault-tolerant, cross-platform, disk-based, data-agnostic, "
                    "content-addressable cache"))
    (description
     "Fast, fault-tolerant, cross-platform, disk-based, data-agnostic,
content-addressable cache.")
    (license license:isc)))

(define node-proc-log-7.0.0
  (package
    (name "node-proc-log")
    (version "7.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/proc-log"
                           "/-/proc-log-" version ".tgz"))
       (sha256
        (base32 "17vs9mxvm7gw0rx52qffghkd8q3kisxf0230b6v94fng0315511d"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/proc-log")
    (synopsis "just emit 'log' events on the process object")
    (description "Just emit log events on the process object.")
    (license license:isc)))

(define node-npmcli-metavuln-calculator-10.0.0
  (package
    (name "node-npmcli-metavuln-calculator")
    (version "10.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@npmcli/metavuln-calculator"
             "/-/metavuln-calculator-" version ".tgz"))
       (sha256
        (base32 "0a43gszmmqk2rsf0q0ln9cbiqs5y8mafhxka30miicqi507v5cdd"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-json-parse-even-better-errors-6.0.0 node-proc-log-7.0.0
                  node-cacache-21.0.2 node-semver-7.8.6 node-pacote-22.0.1))
    (home-page "https://github.com/npm/metavuln-calculator")
    (synopsis
     "Calculate meta-vulnerabilities from package security advisories")
    (description
     "Calculate meta-vulnerabilities from package security advisories.")
    (license license:isc)))

(define node-isaacs-string-locale-compare-1.1.0
  (package
    (name "node-isaacs-string-locale-compare")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@isaacs/string-locale-compare"
             "/-/string-locale-compare-" version ".tgz"))
       (sha256
        (base32 "1gq5klbczgarlhpb18yyaih9af241pbjpqyp0635ii8qxpyh2jly"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/isaacs/string-locale-compare")
    (synopsis
     (string-append "Compare strings with Intl.Collator if available, falling back to "
                    "String.localeCompare otherwise"))
    (description
     "Compare strings with Intl.Collator if available, falling back to
String.@code{localeCompare} otherwise.")
    (license license:isc)))

(define node-json-parse-even-better-errors-6.0.0
  (package
    (name "node-json-parse-even-better-errors")
    (version "6.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/json-parse-even-better-errors"
             "/-/json-parse-even-better-errors-" version ".tgz"))
       (sha256
        (base32 "1i39cgdddxmz2fhlqziry0933w9gswqm8401jhl1gl3p9db1vpda"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/json-parse-even-better-errors")
    (synopsis "JSON.parse with context information on error")
    (description "JSON.parse with context information on error.")
    (license license:expat)))

(define node-npm-12.2.1
  (package
    (name "node-npm")
    (version "12.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm" "/-/npm-" version
                           ".tgz"))
       (sha256
        (base32 "0rwsmfnq86ggdhj6ch4cycp60ry4ymg3vkyjvgdp0cpjmr5dd2r2"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-json-parse-even-better-errors-6.0.0
                  node-isaacs-string-locale-compare-1.1.0
                  node-npmcli-metavuln-calculator-10.0.0
                  node-validate-npm-package-name-8.0.0
                  node-npmcli-map-workspaces-6.0.1
                  node-spdx-expression-parse-4.0.0
                  node-npmcli-promise-spawn-10.0.1
                  node-npmcli-package-json-8.0.1
                  node-parse-conflict-json-6.0.0
                  (@ (gnu packages node-xyz) node-fastest-levenshtein)
                  node-tiny-relative-date-2.0.2
                  node-npm-registry-fetch-20.0.2
                  node-npm-install-checks-9.0.0
                  node-npmcli-run-script-11.0.1
                  node-npm-user-validate-5.0.0
                  node-npm-pick-manifest-12.0.0
                  node-minipass-pipeline-1.2.4
                  node-make-fetch-happen-16.0.2
                  node-init-package-json-9.0.1
                  node-npm-audit-report-8.0.0
                  node-npmcli-arborist-10.0.5
                  node-qrcode-terminal-0.12.0
                  node-npm-package-arg-14.0.0
                  node-hosted-git-info-10.1.1
                  node-supports-color-10.2.2
                  node-npmcli-redact-5.0.0
                  node-npmcli-config-11.2.1
                  node-libnpmversion-9.0.0
                  node-libnpmpublish-12.0.1
                  node-sigstore-tuf-5.0.1
                  node-libnpmsearch-10.0.0
                  node-libnpmaccess-11.0.0
                  node-npm-profile-13.0.2
                  node-graceful-fs-4.2.12
                  node-fs-minipass-3.0.3
                  node-npmcli-git-8.0.0
                  node-text-table-0.2.0
                  node-libnpmteam-9.0.0
                  node-libnpmpack-10.0.5
                  node-libnpmfund-8.0.5
                  node-libnpmexec-11.0.6
                  node-libnpmdiff-9.0.5
                  node-npmcli-fs-6.0.0
                  node-treeverse-3.0.0
                  node-minimatch-10.2.6
                  node-libnpmorg-9.0.0
                  node-bin-links-7.0.1
                  node-proc-log-7.0.0
                  node-node-gyp-13.1.0
                  (existing-node 'node-minipass-7.1.3)
                  node-is-cidr-7.0.3
                  node-ci-info-4.5.0
                  node-cacache-21.0.2
                  node-semver-7.8.6
                  node-pacote-22.0.1
                  node-abbrev-5.0.0
                  node-which-7.0.0
                  node-p-map-7.1.1
                  (existing-node 'node-chalk-5.6.2)
                  node-archy-1.0.0
                  node-ssri-14.0.0
                  node-read-6.0.0
                  node-nopt-10.0.1
                  node-glob-13.0.7
                  (existing-node 'node-diff-8.0.4)
                  node-tar-7.5.24
                  node-ini-7.0.0
                  (existing-node 'node-ms-2.1.3)))
    (home-page "https://docs.npmjs.com/")
    (synopsis "a package manager for JavaScript")
    (description "A package manager for @code{JavaScript}.")
    (license license:artistic2.0)))

(define node-tar-7.5.22
  (package
    (name "node-tar")
    (version "7.5.22")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/tar" "/-/tar-" version
                           ".tgz"))
       (sha256
        (base32 "1in6g5c71srjg0ga18sgvqwfw0pfkv1gz89ca880jxzwqz8w54mp"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-isaacs-fs-minipass-4.0.1)
                  (existing-node 'node-minizlib-3.1.0)
                  (existing-node 'node-minipass-7.1.3)
                  (existing-node 'node-yallist-5.0.0)
                  (existing-node 'node-chownr-3.0.0)))
    (home-page "https://github.com/isaacs/node-tar")
    (synopsis "tar for node")
    (description "Tar for node.")
    (license license:blue-oak1.0.0)))

(define node-diff-9.0.0
  (package
    (name "node-diff")
    (version "9.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/diff" "/-/diff-"
                           version ".tgz"))
       (sha256
        (base32 "13xmnf3hr0qm51rz1ak2x381xmgi2d0dspg2frsn152mr4ivz65q"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://www.npmjs.com/package/node-diff")
    (synopsis "JavaScript text diff implementation.")
    (description
     "This package provides a @code{JavaScript} text diff implementation.")
    (license license:bsd-3)))

(define node-yaml-2.9.1
  (package
    (name "node-yaml")
    (version "2.9.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/yaml" "/-/yaml-"
                           version ".tgz"))
       (sha256
        (base32 "1lz5kpawfrwc1sb196r3my21qnl06213f65mnw3s5f2rym6cbxjf"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://eemeli.org/yaml/")
    (synopsis "JavaScript parser and stringifier for YAML")
    (description "@code{JavaScript} parser and stringifier for YAML.")
    (license license:isc)))

(define node-acorn-8.19.0
  (package
    (name "node-acorn")
    (version "8.19.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/acorn" "/-/acorn-"
                           version ".tgz"))
       (sha256
        (base32 "1bzs7fyn2xj7gkqklyxg38y0khhix4fxw7dz701s4aqzz8gx5yn6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/acornjs/acorn")
    (synopsis "ECMAScript parser")
    (description "ECMAScript parser.")
    (license license:expat)))

(define node-chalk-6.0.1
  (package
    (name "node-chalk")
    (version "6.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/chalk" "/-/chalk-"
                           version ".tgz"))
       (sha256
        (base32 "1hx6kcnfss9czsr3gfsqir2lpyq7x9kb9vady98cj153c9fv1992"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/chalk/chalk")
    (synopsis "Terminal string styling done right")
    (description "Terminal string styling done right.")
    (license license:expat)))

(define node-parse-ms-4.0.0
  (package
    (name "node-parse-ms")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/parse-ms"
                           "/-/parse-ms-" version ".tgz"))
       (sha256
        (base32 "0s7vnwlhl2513zvff5f21qml9yz3ds24z6gyz4k9vkbv7wcpxg5b"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/parse-ms")
    (synopsis "Parse milliseconds into an object")
    (description "Parse milliseconds into an object.")
    (license license:expat)))

(define node-pretty-ms-9.3.1
  (package
    (name "node-pretty-ms")
    (version "9.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pretty-ms"
                           "/-/pretty-ms-" version ".tgz"))
       (sha256
        (base32 "0ns7yk4my8c6dqpcgr9bnqv10mq1dc23p1dk8klz0pl6x3s3q1n0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-parse-ms-4.0.0))
    (home-page "https://github.com/sindresorhus/pretty-ms")
    (synopsis "Format milliseconds as a human-readable duration")
    (description "Format milliseconds as a human-readable duration.")
    (license license:expat)))

(define node-sec-ant-readable-stream-0.4.1
  (package
    (name "node-sec-ant-readable-stream")
    (version "0.4.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@sec-ant/readable-stream"
             "/-/readable-stream-" version ".tgz"))
       (sha256
        (base32 "19jxad9wmfj36zyvpick8wdb6hrnzx9r4w893gqgvrrqd54xhm7w"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/Sec-ant/readable-stream")
    (synopsis
     (string-append "tiny, zero-dependency yet spec-compliant asynchronous iterator "
                    "polyfill/ponyfill for ReadableStreams."))
    (description
     "This package provides a tiny, zero-dependency yet spec-compliant asynchronous
iterator polyfill/ponyfill for @code{ReadableStreams}.")
    (license license:expat)))

(define node-is-stream-4.0.1
  (package
    (name "node-is-stream")
    (version "4.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/is-stream"
                           "/-/is-stream-" version ".tgz"))
       (sha256
        (base32 "06cd55gjr6kbjwr0hryvmkiqdac4cxf7lfmk42hllcnph7aarx5q"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/is-stream")
    (synopsis "Check if something is a Node.js stream")
    (description "Check if something is a Node.js stream.")
    (license license:expat)))

(define node-get-stream-9.0.1
  (package
    (name "node-get-stream")
    (version "9.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/get-stream"
                           "/-/get-stream-" version ".tgz"))
       (sha256
        (base32 "1ii445ia39i2qlcavinywlw0qx9k3ggkcabps00qzqqcfdnnyrwf"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-is-stream-4.0.1 node-sec-ant-readable-stream-0.4.1))
    (home-page "https://github.com/sindresorhus/get-stream")
    (synopsis "Get a stream as a string, Buffer, ArrayBuffer or array")
    (description
     "Get a stream as a string, Buffer, @code{ArrayBuffer} or array.")
    (license license:expat)))

(define node-signal-exit-4.1.0
  (package
    (name "node-signal-exit")
    (version "4.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/signal-exit"
                           "/-/signal-exit-" version ".tgz"))
       (sha256
        (base32 "15dpm2y84hd7ybqy89raj6xza56dfj92i1vkad0sdxpc26l5hfwx"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/tapjs/signal-exit")
    (synopsis "when you want to fire an event no matter how a process exits")
    (description
     "When you want to fire an event no matter how a process exits.")
    (license license:isc)))

(define node-yoctocolors-2.2.0
  (package
    (name "node-yoctocolors")
    (version "2.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/yoctocolors"
                           "/-/yoctocolors-" version ".tgz"))
       (sha256
        (base32 "0p3zgy88305bnmpiq9d69z2nhcsn85s4yf293j5s9m5w15223cxb"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/yoctocolors")
    (synopsis
     "The smallest and fastest command-line coloring package on the internet")
    (description
     "The smallest and fastest command-line coloring package on the internet.")
    (license license:expat)))

(define node-is-plain-obj-4.1.0
  (package
    (name "node-is-plain-obj")
    (version "4.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/is-plain-obj"
                           "/-/is-plain-obj-" version ".tgz"))
       (sha256
        (base32 "1xr1ws5y464sf7if4zrk0fjxws4p1xwwx05h541mdkdpg97qf7f7"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/is-plain-obj")
    (synopsis "Check if a value is a plain object")
    (description "Check if a value is a plain object.")
    (license license:expat)))

(define node-unicorn-magic-0.3.0
  (package
    (name "node-unicorn-magic")
    (version "0.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/unicorn-magic"
                           "/-/unicorn-magic-" version ".tgz"))
       (sha256
        (base32 "13lh0rv0k0bafp02x2krzk7vdj3qjd3ng0qrfd7z4kqlczlbpgz4"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/unicorn-magic")
    (synopsis "Some useful utilities I often need")
    (description "Some useful utilities I often need.")
    (license license:expat)))

(define node-npm-run-path-6.0.0
  (package
    (name "node-npm-run-path")
    (version "6.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/npm-run-path"
                           "/-/npm-run-path-" version ".tgz"))
       (sha256
        (base32 "1pwdj6ghn661hpb4clp3bd5p4lmgcwdz484dkyjg4vm4wfikl5l2"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-unicorn-magic-0.3.0
                  (@ (gnu packages node-xyz) node-path-key)))
    (home-page "https://github.com/sindresorhus/npm-run-path")
    (synopsis "Get your PATH prepended with locally installed binaries")
    (description "Get your PATH prepended with locally installed binaries.")
    (license license:expat)))

(define node-human-signals-8.0.1
  (package
    (name "node-human-signals")
    (version "8.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/human-signals"
                           "/-/human-signals-" version ".tgz"))
       (sha256
        (base32 "1xnl55qynw3yl5q89bqchsf1nrasbjjv6v15c3gc6s9x07cpwfdj"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://www.github.com/ehmicky/human-signals")
    (synopsis "Human-friendly process signals")
    (description "Human-friendly process signals.")
    (license license:asl2.0)))

(define node-which-command-0.1.0
  (package
    (name "node-which-command")
    (version "0.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/which-command"
                           "/-/which-command-" version ".tgz"))
       (sha256
        (base32 "1p9navjy2y8w7bffpgkd4a7y7qphx6ykihqg84c5c0423hq3rkly"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/which-command")
    (synopsis
     "Find the absolute path to a command's executable, like the Unix `which` command")
    (description
     "Find the absolute path to a command's executable, like the Unix @code{which}
command.")
    (license license:expat)))

(define node-strip-final-newline-4.0.0
  (package
    (name "node-strip-final-newline")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/strip-final-newline"
                           "/-/strip-final-newline-" version ".tgz"))
       (sha256
        (base32 "17lsqdpy1wgnxm2g5ln2a86zps09a6xadqxq56rqsmgl373zcjax"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/strip-final-newline")
    (synopsis "Strip the final newline character from a string or Uint8Array")
    (description
     "Strip the final newline character from a string or Uint8Array.")
    (license license:expat)))

(define node-sindresorhus-merge-streams-4.0.0
  (package
    (name "node-sindresorhus-merge-streams")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@sindresorhus/merge-streams"
             "/-/merge-streams-" version ".tgz"))
       (sha256
        (base32 "1ggy58pn5rwvswrxgn0dkg1brm6md3nkzciqxdc8mplqgzmbpqsn"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/merge-streams")
    (synopsis "Merge multiple streams into a unified stream")
    (description "Merge multiple streams into a unified stream.")
    (license license:expat)))

(define node-execa-10.2.1
  (package
    (name "node-execa")
    (version "10.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/execa" "/-/execa-"
                           version ".tgz"))
       (sha256
        (base32 "1ah29i3lvq2jlxhq2cbc7xlj0nxmvynlj4kgir0pq5mbi59sa5fc"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-sindresorhus-merge-streams-4.0.0
                  node-strip-final-newline-4.0.0
                  node-which-command-0.1.0
                  node-human-signals-8.0.1
                  node-npm-run-path-6.0.0
                  node-is-plain-obj-4.1.0
                  node-yoctocolors-2.2.0
                  node-signal-exit-4.1.0
                  node-get-stream-9.0.1
                  node-pretty-ms-9.3.1
                  node-is-stream-4.0.1
                  (existing-node 'node-figures)))
    (home-page "https://github.com/sindresorhus/execa")
    (synopsis "Process execution for humans")
    (description "Process execution for humans.")
    (license license:expat)))

(define node-jszip-3.10.2
  (package
    (name "node-jszip")
    (version "3.10.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/jszip" "/-/jszip-"
                           version ".tgz"))
       (sha256
        (base32 "09n2da4dm2a734hrwvx9995fxb3zsg51n28xlhvbfcsl7z5mvqaf"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-readable-stream-2.3.8)
                  (existing-node 'node-setimmediate-1.0.5)
                  (existing-node 'node-pako-1.0.11)
                  (existing-node 'node-lie-3.3.0)))
    (home-page "https://github.com/Stuk/jszip")
    (synopsis
     "Create, read and edit .zip files with JavaScript http://stuartk.com/jszip")
    (description
     "Create, read and edit .zip files with @code{JavaScript} http://stuartk.com/jszip.")
    (license (list license:expat license:gpl3+))))

(define node-p-map-7.1.1
  (package
    (name "node-p-map")
    (version "7.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/p-map" "/-/p-map-"
                           version ".tgz"))
       (sha256
        (base32 "0f4b97p64zphm7l9i2xr8wfpfjlm22ljrzjnsr4x6rqn0fzxf1gi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/p-map")
    (synopsis "Map over promises concurrently")
    (description "Map over promises concurrently.")
    (license license:expat)))

(define node-tslog-5.4.0
  (package
    (name "node-tslog")
    (version "5.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/tslog" "/-/tslog-"
                           version ".tgz"))
       (sha256
        (base32 "170zbhn03881r9l5dzrpc3q51jdkkpcwkryvasfhfp32wzzw83im"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://tslog.js.org")
    (synopsis "Extensible TypeScript Logger for Node.js and Browser")
    (description
     "Extensible @code{TypeScript} Logger for Node.js and Browser.")
    (license license:expat)))

(define node-dotenv-18.0.9
  (package
    (name "node-dotenv")
    (version "18.0.9")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/dotenv" "/-/dotenv-"
                           version ".tgz"))
       (sha256
        (base32 "0nkisnd0ym5r91kfrzr6z72krs3575q5clg62jrp0jga5nx9g9yk"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/motdotla/dotenv")
    (synopsis "Loads environment variables from .env file")
    (description "Loads environment variables from .env file.")
    (license license:bsd-2)))

(define node-grammyjs-types-5.0.0
  (package
    (name "node-grammyjs-types")
    (version "5.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@grammyjs/types"
                           "/-/types-" version ".tgz"))
       (sha256
        (base32 "0a5rkl5cl3z8vm0629nai8jl7gfy6xgb1qcxj6zcjpwi92pqq4mx"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://grammy.dev/")
    (synopsis "Telegram Bot API type declarations for grammY")
    (description "Telegram Bot API type declarations for @code{grammY}.")
    (license license:expat)))

(define node-grammy-1.46.0
  (package
    (name "node-grammy")
    (version "1.46.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/grammy" "/-/grammy-"
                           version ".tgz"))
       (sha256
        (base32 "1jspx30kk6lh8jxilkcsglw89al6mcphsfscwr0f550lhk30k3s5"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-abort-controller)
                  node-grammyjs-types-5.0.0
                  (existing-node 'node-node-fetch)
                  (existing-node 'node-debug-4.4.3)))
    (home-page "https://grammy.dev/")
    (synopsis "The Telegram Bot Framework")
    (description "The Telegram Bot Framework.")
    (license license:expat)))

(define node-ignore-7.0.14
  (package
    (name "node-ignore")
    (version "7.0.14")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/ignore" "/-/ignore-"
                           version ".tgz"))
       (sha256
        (base32 "12m9x4f3lw6xnxgnisbdd37m7bsinsj4m9lyfvdzrk2hf2ivz9b8"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/kaelzhang/node-ignore")
    (synopsis
     (string-append "Ignore is a manager and filter for .gitignore rules, the one used "
                    "by eslint, gitbook and many others"))
    (description
     "Ignore is a manager and filter for .gitignore rules, the one used by eslint,
gitbook and many others.")
    (license license:expat)))

(define node-kysely-0.29.7
  (package
    (name "node-kysely")
    (version "0.29.7")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/kysely" "/-/kysely-"
                           version ".tgz"))
       (sha256
        (base32 "171fp2h9fazvaypa3703i6lhjfx6dvxqzmxwv2xfbxmi1lakydsr"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://kysely.dev")
    (synopsis "Type safe SQL query builder")
    (description "Type safe SQL query builder.")
    (license license:expat)))

(define node-parse5-8.0.1
  (package
    (name "node-parse5")
    (version "8.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/parse5" "/-/parse5-"
                           version ".tgz"))
       (sha256
        (base32 "0ck8z21a0lvvl9fn2sdy2pq3hyaxvwhw26h0xjw29vrwdrhchknr"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-entities-8.1.0))
    (home-page "https://parse5.js.org")
    (synopsis "HTML parser and serializer")
    (description "HTML parser and serializer.")
    (license license:expat)))

(define node-semver-7.8.5
  (package
    (name "node-semver")
    (version "7.8.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/semver" "/-/semver-"
                           version ".tgz"))
       (sha256
        (base32 "0pbx2afqpl5na8j25kgz496g6wrfaggrasrkj745fz8d63a4al6q"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/node-semver")
    (synopsis "The semantic version parser used by npm")
    (description "The semantic version parser used by npm.")
    (license license:isc)))

(define node-undici-8.12.3
  (package
    (name "node-undici")
    (version "8.12.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/undici" "/-/undici-"
                           version ".tgz"))
       (sha256
        (base32 "136i29b99762li532sqpla9rikwv7c6q213c08awj9vm6kns4gz0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://undici.nodejs.org")
    (synopsis "An HTTP/1.1 client, written from scratch for Node.js")
    (description "An HTTP/1.1 client, written from scratch for Node.js.")
    (license license:expat)))

(define node-clawpdf-0.3.2
  (package
    (name "node-clawpdf")
    (version "0.3.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/clawpdf" "/-/clawpdf-"
                           version ".tgz"))
       (sha256
        (base32 "18d4rk1l4a5ljdnnni0qhf2vdpvng343cvizbjr33qw3l39kyqp0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/openclaw/clawpdf")
    (synopsis
     "Zero-dependency PDFium WASM bindings for PDF text extraction and page rendering")
    (description
     "Zero-dependency PDFium WASM bindings for PDF text extraction and page rendering.")
    (license license:expat)))

(define node-esbuild-0.28.2
  (package
    (name "node-esbuild")
    (version "0.28.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/esbuild" "/-/esbuild-"
                           version ".tgz"))
       (sha256
        (base32 "124sjlciwz2zhjkw6ivbdd4ipi5yqxwsb8kvwx8dqyjw4d6gjig0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/evanw/esbuild")
    (synopsis "An extremely fast JavaScript and CSS bundler and minifier")
    (description
     "An extremely fast @code{JavaScript} and CSS bundler and minifier.")
    (license license:expat)))

(define node-yocto-queue-1.2.2
  (package
    (name "node-yocto-queue")
    (version "1.2.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/yocto-queue"
                           "/-/yocto-queue-" version ".tgz"))
       (sha256
        (base32 "1bhbd2ncrbx8ijmpfpwil87lzykr3fiwf4pvrsr1dg6g7wav3rv9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/yocto-queue")
    (synopsis "Tiny queue data structure")
    (description "Tiny queue data structure.")
    (license license:expat)))

(define node-p-limit-7.3.3
  (package
    (name "node-p-limit")
    (version "7.3.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/p-limit" "/-/p-limit-"
                           version ".tgz"))
       (sha256
        (base32 "1xrj4im7p3x7fgg6kzj6a8kpg65spjpcxzw9x9zlbcidp0q21pmf"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-yocto-queue-1.2.2))
    (home-page "https://github.com/sindresorhus/p-limit")
    (synopsis
     "Run multiple promise-returning & async functions with limited concurrency")
    (description
     "Run multiple promise-returning & async functions with limited concurrency.")
    (license license:expat)))

(define node-entities-9.0.0
  (package
    (name "node-entities")
    (version "9.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/entities"
                           "/-/entities-" version ".tgz"))
       (sha256
        (base32 "1na8ifj4zi86arqpb54ajrhgq4rpxq6hd3nanm1p5h6v62p3cgzr"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/fb55/entities")
    (synopsis "Encode & decode XML and HTML entities with ease & speed")
    (description "Encode & decode XML and HTML entities with ease & speed.")
    (license license:bsd-2)))

(define node-fast-uri-4.2.3
  (package
    (name "node-fast-uri")
    (version "4.2.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/fast-uri"
                           "/-/fast-uri-" version ".tgz"))
       (sha256
        (base32 "1icpzv7ah0pp65r6ml55cpp3sl3mmcm3jrsxpisljijqqkgk64kq"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/fastify/fast-uri")
    (synopsis "Dependency-free RFC 3986 URI toolbox")
    (description "Dependency-free RFC 3986 URI toolbox.")
    (license license:bsd-3)))

(define node-semver-7.8.6
  (package
    (name "node-semver")
    (version "7.8.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/semver" "/-/semver-"
                           version ".tgz"))
       (sha256
        (base32 "1gvirlhhqd90i2jlj11zq5kibmjxnbi6xhf60c25s7lb9qr4qn66"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/npm/node-semver")
    (synopsis "The semantic version parser used by npm")
    (description "The semantic version parser used by npm.")
    (license license:isc)))

(define node-acemir-cssom-0.9.33
  (package
    (name "node-acemir-cssom")
    (version "0.9.33")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@acemir/cssom"
                           "/-/cssom-" version ".tgz"))
       (sha256
        (base32 "197kb8pc87hpazdz4hhpivimi5a9951s0sygaqkwmrqs0a0azsf0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/acemir/CSSOM")
    (synopsis "CSS Object Model implementation and CSS parser")
    (description "CSS Object Model implementation and CSS parser.")
    (license license:expat)))

(define node-linkedom-0.18.14
  (package
    (name "node-linkedom")
    (version "0.18.14")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/linkedom"
                           "/-/linkedom-" version ".tgz"))
       (sha256
        (base32 "0ljwhk2gvda85phgmsbv35fszw8mwgzxavrzp3f7kw4gl2021idp"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-acemir-cssom-0.9.33
                  (existing-node 'node-html-escaper-3.0.3)
                  (existing-node 'node-htmlparser2-10.1.0)
                  (@ (gnu packages node-xyz) node-css-select)
                  (existing-node 'node-uhyphen-0.2.0)
                  (existing-node 'node-canvas-3.2.3)))
    (home-page "https://github.com/WebReflection/linkedom")
    (synopsis "triple-linked lists based DOM implementation")
    (description
     "This package provides a triple-linked lists based DOM implementation.")
    (license license:isc)))

(define node-pg-int8-1.0.1
  (package
    (name "node-pg-int8")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pg-int8" "/-/pg-int8-"
                           version ".tgz"))
       (sha256
        (base32 "14jy6q61f4cqx582lkbi2135g1b31736zfzd87l18s59fj4x847h"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/charmander/pg-int8")
    (synopsis "64-bit big-endian signed integer-to-string conversion")
    (description "64-bit big-endian signed integer-to-string conversion.")
    (license license:isc)))

(define node-postgres-date-1.0.7
  (package
    (name "node-postgres-date")
    (version "1.0.7")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/postgres-date"
                           "/-/postgres-date-" version ".tgz"))
       (sha256
        (base32 "0nfv78pr34582ja7xkjahpaqcgksn81b29gllr0l1xmqwy88sym6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/bendrucker/postgres-date")
    (synopsis "Postgres date column parser")
    (description "Postgres date column parser.")
    (license license:expat)))

(define node-postgres-array-2.0.0
  (package
    (name "node-postgres-array")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/postgres-array"
                           "/-/postgres-array-" version ".tgz"))
       (sha256
        (base32 "185kfaqsn7ivp4as2bkbvcixjz94ysqkbh5mljqd8cbnfxf07wfv"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/bendrucker/postgres-array")
    (synopsis "Parse postgres array columns")
    (description "Parse postgres array columns.")
    (license license:expat)))

(define node-postgres-bytea-1.0.1
  (package
    (name "node-postgres-bytea")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/postgres-bytea"
                           "/-/postgres-bytea-" version ".tgz"))
       (sha256
        (base32 "15kxh3b2p0jsrjybsp7v2y7yriry8q8nxbrj640b0icrrd7f7583"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/bendrucker/postgres-bytea")
    (synopsis "Postgres bytea parser")
    (description "Postgres bytea parser.")
    (license license:expat)))

(define node-xtend-4.0.2
  (package
    (name "node-xtend")
    (version "4.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/xtend" "/-/xtend-"
                           version ".tgz"))
       (sha256
        (base32 "0j5s840a0a3mjzxixr95jpila80kbdvrxyixnmxvx6f78cfs08mx"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/Raynos/xtend")
    (synopsis "extend like a boss")
    (description "Extend like a boss.")
    (license license:expat)))

(define node-postgres-interval-1.2.0
  (package
    (name "node-postgres-interval")
    (version "1.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/postgres-interval"
                           "/-/postgres-interval-" version ".tgz"))
       (sha256
        (base32 "1c8k4h57rq5i1fmfl4ba2iv784xv562y6c7rr8i7vaihddi66xg6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-xtend-4.0.2))
    (home-page "https://github.com/bendrucker/postgres-interval")
    (synopsis "Parse Postgres interval columns")
    (description "Parse Postgres interval columns.")
    (license license:expat)))

(define node-pg-types-2.2.0
  (package
    (name "node-pg-types")
    (version "2.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pg-types"
                           "/-/pg-types-" version ".tgz"))
       (sha256
        (base32 "1gc137jyz7v5xfv2g4cyznjfmqyy8nnq7257zpw3430lb384z064"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-postgres-interval-1.2.0 node-postgres-bytea-1.0.1
                  node-postgres-array-2.0.0 node-postgres-date-1.0.7
                  node-pg-int8-1.0.1))
    (home-page "https://github.com/brianc/node-pg-types")
    (synopsis "Query result type converters for node-postgres")
    (description "Query result type converters for node-postgres.")
    (license license:expat)))

(define node-pg-protocol-1.16.1
  (package
    (name "node-pg-protocol")
    (version "1.16.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pg-protocol"
                           "/-/pg-protocol-" version ".tgz"))
       (sha256
        (base32 "0bvkf17jgxzmgz951g7x49bjdiyrs4fiqliskq82k81rr2fmncg1"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/brianc/node-postgres")
    (synopsis
     "The postgres client/server binary protocol, implemented in TypeScript")
    (description
     "The postgres client/server binary protocol, implemented in @code{TypeScript}.")
    (license license:expat)))

(define node-types-pg-8.23.1
  (package
    (name "node-types-pg")
    (version "8.23.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@types/pg" "/-/pg-"
                           version ".tgz"))
       (sha256
        (base32 "1p2dnf0civg7f2qhbkpj4j7v4rfi8rafh6j8diflg8r2saqzmrgq"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-pg-protocol-1.16.1 node-types-node-26.6.11
                  node-pg-types-2.2.0))
    (home-page "https://github.com/DefinitelyTyped/DefinitelyTyped/tree/master/types/pg")
    (synopsis "TypeScript definitions for pg")
    (description "@code{TypeScript} definitions for pg.")
    (license license:expat)))

(define node-commander-15.0.0
  (package
    (name "node-commander")
    (version "15.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/commander"
                           "/-/commander-" version ".tgz"))
       (sha256
        (base32 "0vv9615p75afsyrzzj911zgzkfzzll85pbjgkjkqzs9ikc1iwb33"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/tj/commander.js")
    (synopsis "the complete solution for node.js command-line programs")
    (description "The complete solution for node.js command-line programs.")
    (license license:expat)))

(define node-uint8array-extras-1.6.0
  (package
    (name "node-uint8array-extras")
    (version "1.6.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/uint8array-extras"
                           "/-/uint8array-extras-" version ".tgz"))
       (sha256
        (base32 "122wvfj7qwq7iswal5v8lyifnhlkszyyn7i7zhyp1g7y04v4j4ya"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sindresorhus/uint8array-extras")
    (synopsis "Useful utilities for working with Uint8Array (and Buffer)")
    (description "Useful utilities for working with Uint8Array (and Buffer).")
    (license license:expat)))

(define node-strtok3-10.8.0
  (package
    (name "node-strtok3")
    (version "10.8.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/strtok3" "/-/strtok3-"
                           version ".tgz"))
       (sha256
        (base32 "139196ybxjaxid8dsmqzca3nqv9i5r2ls8cy9r1ismwkg2fz9sd9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-tokenizer-token)))
    (home-page "https://github.com/Borewit/strtok3")
    (synopsis "promise based streaming tokenizer")
    (description "This package provides a promise based streaming tokenizer.")
    (license license:expat)))

(define node-borewit-text-codec-0.2.3
  (package
    (name "node-borewit-text-codec")
    (version "0.2.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@borewit/text-codec"
                           "/-/text-codec-" version ".tgz"))
       (sha256
        (base32 "07684k3kl0g9j9g7h0z1v6cndw0vkprc389la1rryj1l6i4ff266"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/Borewit/text-codec")
    (synopsis "Text Decoder")
    (description "Text Decoder.")
    (license license:expat)))

(define node-token-types-6.2.0
  (package
    (name "node-token-types")
    (version "6.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/token-types"
                           "/-/token-types-" version ".tgz"))
       (sha256
        (base32 "16f24377wda7mqp11r4hj72idpb6qbnl2wcy8daxlsxf6w75nziv"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-borewit-text-codec-0.2.3
                  (existing-node 'node-tokenizer-token)
                  (existing-node 'node-ieee754-1.2.1)))
    (home-page "https://github.com/Borewit/token-types")
    (synopsis
     "Common token types for decoding and encoding numeric and string values")
    (description
     "Common token types for decoding and encoding numeric and string values.")
    (license license:expat)))

(define node-tokenizer-inflate-0.6.1
  (package
    (name "node-tokenizer-inflate")
    (version "0.6.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@tokenizer/inflate"
                           "/-/inflate-" version ".tgz"))
       (sha256
        (base32 "0fqnv79z6xs7rxi8v558szb5ih96hvchh9z5lh9jl122dllcmd43"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-token-types-6.2.0 node-strtok3-10.8.0
                  (existing-node 'node-debug-4.4.3)))
    (home-page "https://github.com/Borewit/tokenizer-inflate")
    (synopsis "Tokenized zip support")
    (description "Tokenized zip support.")
    (license license:expat)))

(define node-file-type-22.3.0
  (package
    (name "node-file-type")
    (version "22.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/file-type"
                           "/-/file-type-" version ".tgz"))
       (sha256
        (base32 "0djvasbnfq7kjnckjq2p3gciysgnw5n9c6rjc4xmfj6pv22ma2xi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-tokenizer-inflate-0.6.1 node-uint8array-extras-1.6.0
                  node-token-types-6.2.0 node-strtok3-10.8.0))
    (home-page "https://github.com/sindresorhus/file-type")
    (synopsis "Detect the file type of a file, stream, or data")
    (description "Detect the file type of a file, stream, or data.")
    (license license:expat)))

(define node-brace-expansion-5.1.0
  (package
    (name "node-brace-expansion")
    (version "5.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/brace-expansion"
                           "/-/brace-expansion-" version ".tgz"))
       (sha256
        (base32 "0jdp5d1qasln5d0sps0rhrjg2iixvaj57wzvn0qwiczz1y3h041d"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-balanced-match-4.0.4)))
    (home-page "https://github.com/juliangruber/brace-expansion")
    (synopsis "Brace expansion as known from sh/bash")
    (description "Brace expansion as known from sh/bash.")
    (license license:expat)))

(define node-minimatch-10.2.6
  (package
    (name "node-minimatch")
    (version "10.2.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/minimatch"
                           "/-/minimatch-" version ".tgz"))
       (sha256
        (base32 "1y2m0dvd682xw3phaacnlxb1i54h2257pr17axk2k0m2fj02qgas"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-brace-expansion-5.1.0))
    (home-page "https://github.com/isaacs/minimatch")
    (synopsis "a glob matcher in javascript")
    (description "A glob matcher in javascript.")
    (license license:blue-oak1.0.0)))

(define node-rastermill-0.4.1
  (package
    (name "node-rastermill")
    (version "0.4.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/rastermill"
                           "/-/rastermill-" version ".tgz"))
       (sha256
        (base32 "0xlxagj7kkfb9qhsqijs4r0dgzqrvr8z15k85850s7pc66fjj0l6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-silvia-odwyer-photon-node-0.3.4)))
    (home-page "https://rastermill.com/")
    (synopsis "Fast, portable image processing for Node agents")
    (description "Fast, portable image processing for Node agents.")
    (license license:expat)))

(define node-entities-8.1.0
  (package
    (name "node-entities")
    (version "8.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/entities"
                           "/-/entities-" version ".tgz"))
       (sha256
        (base32 "0s5ygjiymxp5j9nb12ph54mawaap9zcijhj5fqnny2hdvdk7v8p9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/fb55/entities")
    (synopsis "Encode & decode XML and HTML entities with ease & speed")
    (description "Encode & decode XML and HTML entities with ease & speed.")
    (license license:bsd-2)))

(define node-htmlparser2-12.0.0
  (package
    (name "node-htmlparser2")
    (version "12.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/htmlparser2"
                           "/-/htmlparser2-" version ".tgz"))
       (sha256
        (base32 "185asinmf7fvhac0iwyk9a41w3njm5ssmjdahrkrpcprdrldy8dx"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (@ (gnu packages node-xyz) node-domelementtype)
                  (@ (gnu packages node-xyz) node-domhandler)
                  node-entities-8.1.0
                  (@ (gnu packages node-xyz) node-domutils)))
    (home-page "https://github.com/fb55/htmlparser2")
    (synopsis "Fast & forgiving HTML/XML parser")
    (description "Fast & forgiving HTML/XML parser.")
    (license license:expat)))

(define node-opentelemetry-sdk-trace-base-2.12.1
  (package
    (name "node-opentelemetry-sdk-trace-base")
    (version "2.12.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/sdk-trace-base"
             "/-/sdk-trace-base-" version ".tgz"))
       (sha256
        (base32 "15w7wbija2rcvwr1vpa1kqdfgdgimkr7z5pswxbdp3pazwv7nx5c"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-semantic-conventions-1.45.0
                  node-opentelemetry-sdk-trace-2.12.1
                  node-opentelemetry-resources-2.12.1
                  node-opentelemetry-core-2.12.1 node-opentelemetry-api-1.9.1))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "packages/opentelemetry-sdk-trace-base"))
    (synopsis "OpenTelemetry Tracing")
    (description "@code{OpenTelemetry} Tracing.")
    (license license:asl2.0)))

(define node-opentelemetry-api-logs-0.223.2
  (package
    (name "node-opentelemetry-api-logs")
    (version "0.223.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/api-logs"
             "/-/api-logs-" version ".tgz"))
       (sha256
        (base32 "19wcylwy58wjwp8c18v063ajyvhsqw6ipsqgannr50176biapgp0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-api-1.10.0))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "experimental/packages/api-logs"))
    (synopsis "Public logs API for OpenTelemetry")
    (description "Public logs API for @code{OpenTelemetry}.")
    (license license:asl2.0)))

(define node-opentelemetry-sdk-logs-0.223.2
  (package
    (name "node-opentelemetry-sdk-logs")
    (version "0.223.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/sdk-logs"
             "/-/sdk-logs-" version ".tgz"))
       (sha256
        (base32 "1pqzxh9zcppin1ni6fyxckpnfgqd012iimlbikpxmkdqdghgfsbh"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-semantic-conventions-1.45.0
                  node-opentelemetry-resources-2.12.1
                  node-opentelemetry-api-logs-0.223.2
                  node-opentelemetry-core-2.12.1 node-opentelemetry-api-1.9.1))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "experimental/packages/sdk-logs"))
    (synopsis "OpenTelemetry logs SDK")
    (description "@code{OpenTelemetry} logs SDK.")
    (license license:asl2.0)))

(define node-opentelemetry-sdk-trace-2.12.1
  (package
    (name "node-opentelemetry-sdk-trace")
    (version "2.12.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/sdk-trace"
             "/-/sdk-trace-" version ".tgz"))
       (sha256
        (base32 "1h4lp8knmzqq9j2dgpbqcr1vxyg28mbj07il88s4xpakp0cb9asv"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-semantic-conventions-1.45.0
                  node-opentelemetry-resources-2.12.1
                  node-opentelemetry-core-2.12.1 node-opentelemetry-api-1.9.1))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "packages/sdk-trace"))
    (synopsis "OpenTelemetry Tracing")
    (description "@code{OpenTelemetry} Tracing.")
    (license license:asl2.0)))

(define node-opentelemetry-api-1.9.1
  (package
    (name "node-opentelemetry-api")
    (version "1.9.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@opentelemetry/api"
                           "/-/api-" version ".tgz"))
       (sha256
        (base32 "1liwcywxmyr0f8byvpdxwgm9h8ax74d16jngfczd5b3m8ypazqhi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/open-telemetry/opentelemetry-js/tree/main/api")
    (synopsis "Public API for OpenTelemetry")
    (description "Public API for @code{OpenTelemetry}.")
    (license license:asl2.0)))

(define node-opentelemetry-core-2.12.1
  (package
    (name "node-opentelemetry-core")
    (version "2.12.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@opentelemetry/core"
                           "/-/core-" version ".tgz"))
       (sha256
        (base32 "0ra894bn7wdxlpvwnls3rs7fb45bkifmdfnsncjy2k40kinq8x32"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-semantic-conventions-1.45.0
                  node-opentelemetry-api-1.9.1))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "packages/opentelemetry-core"))
    (synopsis
     (string-append "OpenTelemetry Core provides constants and utilities shared by all "
                    "OpenTelemetry SDK packages"))
    (description
     "@code{OpenTelemetry} Core provides constants and utilities shared by all
@code{OpenTelemetry} SDK packages.")
    (license license:asl2.0)))

(define node-opentelemetry-semantic-conventions-1.45.0
  (package
    (name "node-opentelemetry-semantic-conventions")
    (version "1.45.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/semantic-conventions"
             "/-/semantic-conventions-" version ".tgz"))
       (sha256
        (base32 "1zjmx26d8m9vrfrxjdlsf931h4jgxz1pizrqgjzzkvviaymk82cg"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "semantic-conventions"))
    (synopsis "OpenTelemetry semantic conventions")
    (description "@code{OpenTelemetry} semantic conventions.")
    (license license:asl2.0)))

(define node-opentelemetry-resources-2.12.1
  (package
    (name "node-opentelemetry-resources")
    (version "2.12.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/resources"
             "/-/resources-" version ".tgz"))
       (sha256
        (base32 "0sf2h8inpywgyzw3wm8mp9wk6ripbl2awmxh28s9ysyvfwz27iwa"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-semantic-conventions-1.45.0
                  node-opentelemetry-core-2.12.1 node-opentelemetry-api-1.9.1))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "packages/opentelemetry-resources"))
    (synopsis "OpenTelemetry SDK resources")
    (description "@code{OpenTelemetry} SDK resources.")
    (license license:asl2.0)))

(define node-opentelemetry-sdk-metrics-2.12.1
  (package
    (name "node-opentelemetry-sdk-metrics")
    (version "2.12.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/sdk-metrics"
             "/-/sdk-metrics-" version ".tgz"))
       (sha256
        (base32 "118nayssqq3ziprrh7cl3n05i4qnc9ihk3shsn79f5s70lbsdi8j"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-resources-2.12.1
                  node-opentelemetry-core-2.12.1 node-opentelemetry-api-1.9.1))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "packages/sdk-metrics"))
    (synopsis "OpenTelemetry metrics SDK")
    (description "@code{OpenTelemetry} metrics SDK.")
    (license license:asl2.0)))

(define node-opentelemetry-otlp-transformer-0.223.2
  (package
    (name "node-opentelemetry-otlp-transformer")
    (version "0.223.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/otlp-transformer"
             "/-/otlp-transformer-" version ".tgz"))
       (sha256
        (base32 "02ckg6s4d1dbzhqb9vddkrzfcyd2bw66i4a77lm0ybzs0dvdhpx4"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-sdk-metrics-2.12.1
                  node-opentelemetry-sdk-trace-2.12.1
                  node-opentelemetry-resources-2.12.1
                  node-opentelemetry-sdk-logs-0.223.2
                  node-opentelemetry-api-logs-0.223.2
                  node-opentelemetry-core-2.12.1
                  node-opentelemetry-api-1.10.0))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "experimental/packages/otlp-transformer"))
    (synopsis "Transform OpenTelemetry SDK data into OTLP")
    (description "Transform @code{OpenTelemetry} SDK data into OTLP.")
    (license license:asl2.0)))

(define node-opentelemetry-otlp-exporter-base-0.223.2
  (package
    (name "node-opentelemetry-otlp-exporter-base")
    (version "0.223.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/otlp-exporter-base"
             "/-/otlp-exporter-base-" version ".tgz"))
       (sha256
        (base32 "1p2j628yqkiinpil5xncl3gjcc2adxpdq6xqk0ahy32ayp1w5axh"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-otlp-transformer-0.223.2
                  node-opentelemetry-core-2.12.1 node-opentelemetry-api-1.10.0))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "experimental/packages/otlp-exporter-base"))
    (synopsis "OpenTelemetry OTLP Exporter base (for internal use only)")
    (description
     "@code{OpenTelemetry} OTLP Exporter base (for internal use only).")
    (license license:asl2.0)))

(define node-opentelemetry-exporter-trace-otlp-http-0.223.2
  (package
    (name "node-opentelemetry-exporter-trace-otlp-http")
    (version "0.223.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/exporter-trace-otlp-http"
             "/-/exporter-trace-otlp-http-" version ".tgz"))
       (sha256
        (base32 "1lh5bff60xpa2ka0gw4kc11ys5345x8naw1cazrbys6wgjvd5ywk"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-otlp-exporter-base-0.223.2
                  node-opentelemetry-otlp-transformer-0.223.2
                  node-opentelemetry-sdk-trace-2.12.1
                  node-opentelemetry-api-1.10.0))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "experimental/packages/exporter-trace-otlp-http"))
    (synopsis
     (string-append "OpenTelemetry Collector Trace Exporter allows user to send "
                    "collected traces to the OpenTelemetry Collector"))
    (description
     "@code{OpenTelemetry} Collector Trace Exporter allows user to send collected traces
to the @code{OpenTelemetry} Collector.")
    (license license:asl2.0)))

(define node-smithy-hash-node-4.5.2
  (package
    (name "node-smithy-hash-node")
    (version "4.5.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@smithy/hash-node"
                           "/-/hash-node-" version ".tgz"))
       (sha256
        (base32 "0p6qgvx479660h3q4hx3wf7zjmmz2mp15v2rqnz38mycsj7prsn0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-core-3.41.1 node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/smithy-lang/smithy-typescript/tree/main/"
                    "packages/hash-node"))
    (synopsis "Hash implementation for the Smithy TypeScript runtime")
    (description
     "Hash provider for Node.js in the Smithy TypeScript runtime.")
    (license license:asl2.0)))

(define node-gaxios-8.3.3
  (package
    (name "node-gaxios")
    (version "8.3.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/gaxios" "/-/gaxios-"
                           version ".tgz"))
       (sha256
        (base32 "0lcvihvk25vfzrwpdlij50dscnnzl6k332q0pkf9j6jskxygjqnp"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-https-proxy-agent)
                  (existing-node 'node-node-fetch-3.3.2)
                  (existing-node 'node-extend-3.0.2)))
    (home-page
     (string-append "https://github.com/googleapis/google-cloud-node/tree/main/core/"
                    "packages/gaxios"))
    (synopsis
     "simple common HTTP client specifically for Google APIs and services.")
    (description
     "This package provides a simple common HTTP client specifically for Google APIs and
services.")
    (license license:asl2.0)))

(define node-gcp-metadata-9.2.3
  (package
    (name "node-gcp-metadata")
    (version "9.2.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/gcp-metadata"
                           "/-/gcp-metadata-" version ".tgz"))
       (sha256
        (base32 "0a7nlhy72hcvgw6d0h1y0c1jdrrsai6v9ndpmdb9pn7cv1yfx0i7"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-google-logging-utils-2.2.0
                  (existing-node 'node-json-bigint-1.0.0) node-gaxios-8.3.3))
    (home-page
     (string-append "https://github.com/googleapis/google-cloud-node/tree/main/core/"
                    "packages/gcp-metadata"))
    (synopsis "Get the metadata from a Google Cloud Platform environment")
    (description "Get the metadata from a Google Cloud Platform environment.")
    (license license:asl2.0)))

(define node-google-logging-utils-2.2.0
  (package
    (name "node-google-logging-utils")
    (version "2.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/google-logging-utils"
                           "/-/google-logging-utils-" version ".tgz"))
       (sha256
        (base32 "0jb1h9hwszck28fvpdh7qbv9w29kad4nqnxqmkx8j2x2y77asp29"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page
     (string-append "https://github.com/googleapis/google-cloud-node/tree/main/core/"
                    "packages/logging-utils"))
    (synopsis "debug logger package for other Google libraries")
    (description
     "This package provides a debug logger package for other Google libraries.")
    (license license:asl2.0)))

(define node-google-auth-library-11.3.4
  (package
    (name "node-google-auth-library")
    (version "11.3.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/google-auth-library"
                           "/-/google-auth-library-" version ".tgz"))
       (sha256
        (base32 "0pvxinczxy2hy4c9a9bdrc9qar1yvycbk3dcbrnwn7zla04wniv0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-google-logging-utils-2.2.0
                  (existing-node 'node-ecdsa-sig-formatter-1.0.11)
                  node-gcp-metadata-9.2.3
                  (existing-node 'node-base64-js-1.5.1)
                  node-gaxios-8.3.3
                  (existing-node 'node-jws-4.0.1)))
    (home-page
     (string-append "https://github.com/googleapis/google-cloud-node/tree/main/core/"
                    "packages/google-auth-library-nodejs"))
    (synopsis "Google APIs Authentication Client Library for Node.js")
    (description "Google APIs Authentication Client Library for Node.js.")
    (license license:asl2.0)))

(define node-aws-sdk-credential-provider-env-3.972.86
  (package
    (name "node-aws-sdk-credential-provider-env")
    (version "3.972.86")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/credential-provider-env"
             "/-/credential-provider-env-" version ".tgz"))
       (sha256
        (base32 "1q6sd2qbs0r87dswb5ximixqr0c02ifh79mc0hgza99k3wwq7w7h"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-sdk-types-3.975.1 node-smithy-types-4.20.0
                  node-aws-sdk-core-3.981.2 node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/"
                    "packages-internal/credential-provider-env"))
    (synopsis
     "AWS credential provider that sources credentials from known environment variables")
    (description
     "AWS credential provider that sources credentials from known environment variables.")
    (license license:asl2.0)))

(define node-aws-sdk-credential-provider-login-3.972.94
  (package
    (name "node-aws-sdk-credential-provider-login")
    (version "3.972.94")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/credential-provider-login"
             "/-/credential-provider-login-" version ".tgz"))
       (sha256
        (base32 "060h5nzilr025c38ijcah92zvgx84wsq5liy13mnhg6a1gisp5pj"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-sdk-nested-clients-3.998.5
                  node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0
                  node-aws-sdk-core-3.981.2
                  node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/"
                    "packages-internal/credential-provider-login"))
    (synopsis
     "AWS credential provider that sources credentials from aws login cached tokens")
    (description
     "AWS credential provider that sources credentials from aws login cached tokens.")
    (license license:asl2.0)))

(define node-aws-sdk-credential-provider-ini-3.973.32
  (package
    (name "node-aws-sdk-credential-provider-ini")
    (version "3.973.32")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/credential-provider-ini"
             "/-/credential-provider-ini-" version ".tgz"))
       (sha256
        (base32 "0192nfgzm3pl5wbpgqi10np7adfhqwq7s6nv7sh0qhn9g7vg0q4m"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-sdk-credential-provider-web-identity-3.972.92
                  node-aws-sdk-credential-provider-process-3.972.86
                  node-aws-sdk-credential-provider-login-3.972.94
                  node-aws-sdk-credential-provider-http-3.972.88
                  node-smithy-credential-provider-imds-4.5.2
                  node-aws-sdk-credential-provider-sso-3.973.30
                  node-aws-sdk-credential-provider-env-3.972.86
                  node-aws-sdk-nested-clients-3.998.5
                  node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0
                  node-aws-sdk-core-3.981.2
                  node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/"
                    "packages-internal/credential-provider-ini"))
    (synopsis
     (string-append "AWS credential provider that sources credentials from "
                    "~/.aws/credentials and ~/.aws/config"))
    (description
     "AWS credential provider that sources credentials from ~/.aws/credentials and
~/.aws/config.")
    (license license:asl2.0)))

(define node-aws-sdk-token-providers-3.1177.0
  (package
    (name "node-aws-sdk-token-providers")
    (version "3.1177.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/token-providers"
             "/-/token-providers-" version ".tgz"))
       (sha256
        (base32 "0a5xwa711llw2vqscxgvxi86nkiprqb39laqpd84154fgqj6mfy4"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-sdk-nested-clients-3.998.5
                  node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0
                  node-aws-sdk-core-3.981.2
                  node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page "https://github.com/aws/aws-sdk-js-v3/tree/main/packages/token-providers")
    (synopsis "collection of token providers")
    (description "This package provides a collection of token providers.")
    (license license:asl2.0)))

(define node-aws-sdk-credential-provider-sso-3.973.30
  (package
    (name "node-aws-sdk-credential-provider-sso")
    (version "3.973.30")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/credential-provider-sso"
             "/-/credential-provider-sso-" version ".tgz"))
       (sha256
        (base32 "0ln28hwz3z4qizh18j9idpz35917lk7mr0r3mpvmzk9rxx8vslpd"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-sdk-token-providers-3.1177.0
                  node-aws-sdk-nested-clients-3.998.5
                  node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0
                  node-aws-sdk-core-3.981.2
                  node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/"
                    "packages-internal/credential-provider-sso"))
    (synopsis
     (string-append "AWS credential provider that exchanges a resolved SSO login token "
                    "file for temporary AWS credentials"))
    (description
     "AWS credential provider that exchanges a resolved SSO login token file for
temporary AWS credentials.")
    (license license:asl2.0)))

(define node-smithy-credential-provider-imds-4.5.2
  (package
    (name "node-smithy-credential-provider-imds")
    (version "4.5.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@smithy/credential-provider-imds"
             "/-/credential-provider-imds-" version ".tgz"))
       (sha256
        (base32 "04h6678cws5cqc4qig9pnkckrs33zanr0b4kdg8rx68c42c4gkh1"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-types-4.20.0 node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/smithy-lang/smithy-typescript/tree/main/"
                    "packages/credential-provider-imds"))
    (synopsis
     (string-append "AWS credential provider that sources credentials from the EC2 "
                    "instance metadata service and ECS container metadata service"))
    (description
     "AWS credential provider that sources credentials from the EC2 instance metadata
service and ECS container metadata service.")
    (license license:asl2.0)))

(define node-aws-sdk-credential-provider-http-3.972.88
  (package
    (name "node-aws-sdk-credential-provider-http")
    (version "3.972.88")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/credential-provider-http"
             "/-/credential-provider-http-" version ".tgz"))
       (sha256
        (base32 "1n0na4h26h0m0dppdzrr445sciq59frr2v96ibwkcknmka364fwl"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-fetch-http-handler-5.8.1
                  node-smithy-node-http-handler-4.14.2
                  node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0
                  node-aws-sdk-core-3.981.2
                  node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/"
                    "packages-internal/credential-provider-http"))
    (synopsis "AWS credential provider for containers and HTTP sources")
    (description "AWS credential provider for containers and HTTP sources.")
    (license license:asl2.0)))

(define node-aws-sdk-credential-provider-process-3.972.86
  (package
    (name "node-aws-sdk-credential-provider-process")
    (version "3.972.86")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/credential-provider-process"
             "/-/credential-provider-process-" version ".tgz"))
       (sha256
        (base32 "01vy77mr67v8vj1wadxikylfhvhx02r811p7s3v5djyjaygd9b9p"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-sdk-types-3.975.1 node-smithy-types-4.20.0
                  node-aws-sdk-core-3.981.2 node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/"
                    "packages-internal/credential-provider-process"))
    (synopsis
     (string-append "AWS credential provider that sources credential_process from "
                    "~/.aws/credentials and ~/.aws/config"))
    (description
     "AWS credential provider that sources credential_process from ~/.aws/credentials
and ~/.aws/config.")
    (license license:asl2.0)))

(define node-bowser-2.15.1
  (package
    (name "node-bowser")
    (version "2.15.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/bowser" "/-/bowser-"
                           version ".tgz"))
       (sha256
        (base32 "1ydd8882927nag6gbnr4f84rr73gn0b6nspdql6lr32rahj6qxb2"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/bowser-js/bowser")
    (synopsis "Lightweight browser detector")
    (description "Lightweight browser detector.")
    (license license:expat)))

(define node-aws-sdk-xml-builder-3.972.43
  (package
    (name "node-aws-sdk-xml-builder")
    (version "3.972.43")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@aws-sdk/xml-builder"
                           "/-/xml-builder-" version ".tgz"))
       (sha256
        (base32 "1jnr2v2i88cmf364fl6g92xg57hndk033g29rlxi394i9byyd9wi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-types-4.20.0 node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/"
                    "packages-internal/xml-builder"))
    (synopsis "XML utilities for the AWS SDK")
    (description "XML utilities for the AWS SDK.")
    (license license:asl2.0)))

(define node-aws-lambda-invoke-store-0.3.0
  (package
    (name "node-aws-lambda-invoke-store")
    (version "0.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws/lambda-invoke-store"
             "/-/lambda-invoke-store-" version ".tgz"))
       (sha256
        (base32 "0rxniijkjvx2qpbgd2d2s70j3i70dfqvbgb8jskkqikfy7bq9lcs"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/awslabs/aws-lambda-invoke-store")
    (synopsis
     "Invoke scoped data storage for AWS Lambda Node.js Runtime Environment")
    (description
     "Invoke scoped data storage for AWS Lambda Node.js Runtime Environment.")
    (license license:asl2.0)))

(define node-aws-sdk-core-3.981.2
  (package
    (name "node-aws-sdk-core")
    (version "3.981.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@aws-sdk/core"
                           "/-/core-" version ".tgz"))
       (sha256
        (base32 "19x3xzhc1xmv9d0fnacp4zs6sdydbhs3xq83gvbkp62l3c3c9mvs"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-lambda-invoke-store-0.3.0
                  node-smithy-signature-v4-5.7.5
                  node-aws-sdk-xml-builder-3.972.43
                  node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0
                  node-smithy-core-3.41.1
                  node-bowser-2.15.1
                  node-tslib-2.9.1))
    (home-page "https://github.com/aws/aws-sdk-js-v3/tree/main/packages-internal/core")
    (synopsis "Core functions & classes shared by multiple AWS SDK clients")
    (description
     "Core functions & classes shared by multiple AWS SDK clients.")
    (license license:asl2.0)))

(define node-smithy-node-http-handler-4.14.2
  (package
    (name "node-smithy-node-http-handler")
    (version "4.14.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@smithy/node-http-handler"
             "/-/node-http-handler-" version ".tgz"))
       (sha256
        (base32 "0j0pj28p018pj5f4z9yrbylmdlbw4swnrwszd55ipl19yxw1ryc9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-types-4.20.0 node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/smithy-lang/smithy-typescript/tree/main/"
                    "packages/node-http-handler"))
    (synopsis "Provides a way to make requests")
    (description "This package provides a way to make requests.")
    (license license:asl2.0)))

(define node-smithy-fetch-http-handler-5.8.1
  (package
    (name "node-smithy-fetch-http-handler")
    (version "5.8.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@smithy/fetch-http-handler"
             "/-/fetch-http-handler-" version ".tgz"))
       (sha256
        (base32 "06a2zc3hxyn3x9lwjmrwplk0vnh7jmlls67ks08rsp22aimdpyw6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-types-4.20.0 node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/smithy-lang/smithy-typescript/tree/main/"
                    "packages/fetch-http-handler"))
    (synopsis "Provides a way to make requests")
    (description "This package provides a way to make requests.")
    (license license:asl2.0)))

(define node-aws-sdk-types-3.975.1
  (package
    (name "node-aws-sdk-types")
    (version "3.975.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@aws-sdk/types"
                           "/-/types-" version ".tgz"))
       (sha256
        (base32 "1z5p4w1xp257jvhybhx035h92kpywgvmnhjzivvp1fg6dhhygbc4"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-types-4.20.0 node-tslib-2.9.1))
    (home-page "https://github.com/aws/aws-sdk-js-v3/tree/main/packages-internal/types")
    (synopsis "Types for the AWS SDK")
    (description "Types for the AWS SDK.")
    (license license:asl2.0)))

(define node-smithy-core-3.41.1
  (package
    (name "node-smithy-core")
    (version "3.41.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@smithy/core"
                           "/-/core-" version ".tgz"))
       (sha256
        (base32 "1ljkblv93bqm1vawq850zspi9gr7gpgwhwlm296cpkhz4mm89k20"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-types-4.20.0 node-tslib-2.9.1))
    (home-page "https://github.com/smithy-lang/smithy-typescript/tree/main/packages/core")
    (synopsis "Core runtime of Smithy TypeScript clients")
    (description
     "Core runtime components shared by Smithy TypeScript generated clients.")
    (license license:asl2.0)))

(define node-smithy-types-4.20.0
  (package
    (name "node-smithy-types")
    (version "4.20.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@smithy/types"
                           "/-/types-" version ".tgz"))
       (sha256
        (base32 "07i6qy009i6nh9axfah4lwnq6fwkdm0r78pra1yzn937w4jxd8s3"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/smithy-lang/smithy-typescript/tree/main/"
                    "packages/types"))
    (synopsis "Type definitions of the Smithy TypeScript runtime")
    (description
     "Type definitions shared by the Smithy TypeScript runtime packages.")
    (license license:asl2.0)))

(define node-smithy-signature-v4-5.7.5
  (package
    (name "node-smithy-signature-v4")
    (version "5.7.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@smithy/signature-v4"
                           "/-/signature-v4-" version ".tgz"))
       (sha256
        (base32 "0al4vi1img7jw82j46z0qqf9kaxkacbv1diq0q1kwaq11rqvcig9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-types-4.20.0 node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/smithy-lang/smithy-typescript/tree/main/"
                    "packages/signature-v4"))
    (synopsis
     "standalone implementation of the AWS Signature V4 request signing algorithm")
    (description
     "This package provides a standalone implementation of the AWS Signature V4 request
signing algorithm.")
    (license license:asl2.0)))

(define node-aws-sdk-signature-v4-multi-region-3.996.52
  (package
    (name "node-aws-sdk-signature-v4-multi-region")
    (version "3.996.52")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/signature-v4-multi-region"
             "/-/signature-v4-multi-region-" version ".tgz"))
       (sha256
        (base32 "0d0m37s24i5sng96k9xxak5z6334ywpfh9x8gmv1k4marhkxhzlm"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-smithy-signature-v4-5.7.5 node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0 node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/packages/"
                    "signature-v4-multi-region"))
    (synopsis
     "Multi-region request signer of the AWS SDK for JavaScript v3")
    (description
     "Multi-region Signature Version 4 request signer for the AWS SDK for JavaScript v3.")
    (license license:asl2.0)))

(define node-aws-sdk-nested-clients-3.998.5
  (package
    (name "node-aws-sdk-nested-clients")
    (version "3.998.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/nested-clients"
             "/-/nested-clients-" version ".tgz"))
       (sha256
        (base32 "0i341siawx8n247zy9y89jgl3vaaylwjjg6iyxa366dg523hsyfx"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-sdk-signature-v4-multi-region-3.996.52
                  node-smithy-fetch-http-handler-5.8.1
                  node-smithy-node-http-handler-4.14.2
                  node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0
                  node-aws-sdk-core-3.981.2
                  node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page "https://github.com/aws/aws-sdk-js-v3/tree/main/packages/nested-clients")
    (synopsis "Nested clients for AWS SDK packages")
    (description "Nested clients for AWS SDK packages.")
    (license license:asl2.0)))

(define node-aws-sdk-credential-provider-web-identity-3.972.92
  (package
    (name "node-aws-sdk-credential-provider-web-identity")
    (version "3.972.92")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/credential-provider-web-identity"
             "/-/credential-provider-web-identity-" version ".tgz"))
       (sha256
        (base32 "1q7f2xx9d6ya5sagr14mj2mkg7k7yc9xnidv03b6j56qv1hvh80z"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-sdk-nested-clients-3.998.5
                  node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0
                  node-aws-sdk-core-3.981.2
                  node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/"
                    "packages-internal/credential-provider-web-identity"))
    (synopsis
     "AWS credential provider that calls STS assumeRole for temporary AWS credentials")
    (description
     "AWS credential provider that calls STS @code{assumeRole} for temporary AWS
credentials.")
    (license license:asl2.0)))

(define node-aws-sdk-credential-provider-node-3.972.99
  (package
    (name "node-aws-sdk-credential-provider-node")
    (version "3.972.99")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@aws-sdk/credential-provider-node"
             "/-/credential-provider-node-" version ".tgz"))
       (sha256
        (base32 "1jbv1gi6pxslrb62q72j0v5liyrm4c735qz36klaxx7xacxkjivd"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-aws-sdk-credential-provider-web-identity-3.972.92
                  node-aws-sdk-credential-provider-process-3.972.86
                  node-aws-sdk-credential-provider-http-3.972.88
                  node-smithy-credential-provider-imds-4.5.2
                  node-aws-sdk-credential-provider-sso-3.973.30
                  node-aws-sdk-credential-provider-ini-3.973.32
                  node-aws-sdk-credential-provider-env-3.972.86
                  node-aws-sdk-types-3.975.1
                  node-smithy-types-4.20.0
                  node-smithy-core-3.41.1
                  node-tslib-2.9.1))
    (home-page
     (string-append "https://github.com/aws/aws-sdk-js-v3/tree/main/"
                    "packages-internal/credential-provider-node"))
    (synopsis
     "AWS credential provider that sources credentials from a Node.JS environment.")
    (description
     "AWS credential provider that sources credentials from a Node.JS environment.")
    (license license:asl2.0)))

(define node-openai-7.47.0
  (package
    (name "node-openai")
    (version "7.47.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/openai" "/-/openai-"
                           version ".tgz"))
       (sha256
        (base32 "0j1l1jzv0gi2wd6av85x9p9xp68c7jbiwa72bm9b8mcd9rh387jd"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/openai/openai-node")
    (synopsis "The official TypeScript library for the OpenAI API")
    (description
     "The official @code{TypeScript} library for the @code{OpenAI} API.")
    (license license:asl2.0)
    (inputs (list node-ws-8.23.1
                  node-zod-4.6.7
                  node-undici-8.12.3
                  node-smithy-hash-node-4.5.2
                  node-google-auth-library-11.3.4
                  node-smithy-signature-v4-5.7.5
                  node-aws-sdk-credential-provider-node-3.972.99))))

(define node-typebox-1.4.3
  (package
    (name "node-typebox")
    (version "1.4.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/typebox" "/-/typebox-"
                           version ".tgz"))
       (sha256
        (base32 "11jx6w47mx2xd8kschya9wi6lsnahkrxdgrl6k5j4n5mnfb2bb1g"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/sinclairzx81/typebox")
    (synopsis
     "Json Schema Type Builder with Static Type Resolution for TypeScript")
    (description
     "Json Schema Type Builder with Static Type Resolution for @code{TypeScript}.")
    (license license:expat)))

(define node-openclaw-ai-2026.11.11
  (package
    (name "node-openclaw-ai")
    (version "2026.11.11")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@openclaw/ai" "/-/ai-"
                           version ".tgz"))
       (sha256
        (base32 "1446ni21iyxfj3pgycaknzliqcbn447xh9jp1bs8r9vil3j1w74i"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-semantic-conventions-1.44.0
                  (existing-node 'node-zod-to-json-schema-3.25.2)
                  node-anthropic-ai-sdk-0.137.0
                  node-proxy-from-env-2.1.0
                  node-google-genai-2.32.0
                  (existing-node 'node-partial-json-0.1.7)
                  node-typebox-1.4.3
                  node-openai-7.47.0
                  node-zod-4.6.7
                  node-opentelemetry-exporter-trace-otlp-http-0.223.2
                  node-opentelemetry-sdk-trace-base-2.12.1
                  node-opentelemetry-resources-2.12.1
                  node-opentelemetry-api-1.10.0))
    (home-page "https://github.com/openclaw/openclaw")
    (synopsis
     "Reusable model provider adapters and streaming runtime from OpenClaw")
    (description
     "Reusable model provider adapters and streaming runtime from @code{OpenClaw}.")
    (license license:expat)))

(define node-babel-parser-8.0.10
  (package
    (name "node-babel-parser")
    (version "8.0.10")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@babel/parser"
                           "/-/parser-" version ".tgz"))
       (sha256
        (base32 "075vxp6ldpj9i09hx47ab7d4qr1s6k9qwjn3l56gf31l5kbdkk4a"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-babel-types-8.1.3))
    (home-page "https://babel.dev/docs/en/next/babel-parser")
    (synopsis "JavaScript parser")
    (description "This package provides a @code{JavaScript} parser.")
    (license license:expat)))

(define node-undici-types-8.9.0
  (package
    (name "node-undici-types")
    (version "8.9.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/undici-types"
                           "/-/undici-types-" version ".tgz"))
       (sha256
        (base32 "1ikq7qx4grfa4k5pg93snwd2lzlxh7mki2mc1sr2245zri8phn1s"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://undici.nodejs.org")
    (synopsis "stand-alone types package for Undici")
    (description
     "This package provides a stand-alone types package for Undici.")
    (license license:expat)))

(define node-types-node-26.6.11
  (package
    (name "node-types-node")
    (version "26.6.11")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@types/node" "/-/node-"
                           version ".tgz"))
       (sha256
        (base32 "1y6xssfdbqj1nx2ka1gs79nb3nplqxwx72n4xskl07vsydg40idq"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-undici-types-8.9.0))
    (home-page
     (string-append "https://github.com/DefinitelyTyped/DefinitelyTyped/tree/master/"
                    "types/node"))
    (synopsis "TypeScript definitions for node")
    (description "@code{TypeScript} definitions for node.")
    (license license:expat)))

(define node-protobufjs-utf8-1.1.2
  (package
    (name "node-protobufjs-utf8")
    (version "1.1.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@protobufjs/utf8"
                           "/-/utf8-" version ".tgz"))
       (sha256
        (base32 "0zfa7ymbgkz6wwwi90yaxh1k3qrhchff4ns138sx8lxvwm4cwasi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/protobufjs/protobuf.js")
    (synopsis "minimal UTF8 implementation for number arrays.")
    (description
     "This package provides a minimal UTF8 implementation for number arrays.")
    (license license:bsd-3)))

(define node-protobufjs-7.6.6
  (package
    (name "node-protobufjs")
    (version "7.6.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/protobufjs"
                           "/-/protobufjs-" version ".tgz"))
       (sha256
        (base32 "1zkdxclaj4cnznfahypp12qzykgi0zqyx9kd74kmsl3b0jrl20nz"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-protobufjs-eventemitter-1.1.1)
                  (existing-node 'node-protobufjs-aspromise-1.1.2)
                  (existing-node 'node-protobufjs-codegen-2.0.5)
                  (existing-node 'node-protobufjs-base64-1.1.2)
                  (existing-node 'node-protobufjs-float-1.0.2)
                  (existing-node 'node-protobufjs-fetch-1.1.1)
                  node-protobufjs-utf8-1.1.2
                  (existing-node 'node-protobufjs-pool-1.1.0)
                  (existing-node 'node-protobufjs-path-1.1.2)
                  node-types-node-26.6.11
                  (existing-node 'node-long-5.3.2)))
    (home-page "https://protobufjs.github.io/protobuf.js/")
    (synopsis "Protocol Buffers for JavaScript (& TypeScript)")
    (description
     "Protocol Buffers for @code{JavaScript} (& @code{TypeScript}).")
    (license license:bsd-3)))

(define node-gaxios-7.3.1
  (package
    (name "node-gaxios")
    (version "7.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/gaxios" "/-/gaxios-"
                           version ".tgz"))
       (sha256
        (base32 "174rd4f5jpx4axq1n3vqdl64wfi5w9hx8nvjkhpwj4ah8cxlr723"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-https-proxy-agent)
                  (existing-node 'node-node-fetch-3.3.2)
                  (existing-node 'node-extend-3.0.2)))
    (home-page
     (string-append "https://github.com/googleapis/google-cloud-node/tree/main/core/"
                    "packages/gaxios"))
    (synopsis
     "simple common HTTP client specifically for Google APIs and services.")
    (description
     "This package provides a simple common HTTP client specifically for Google APIs and
services.")
    (license license:asl2.0)))

(define node-google-auth-library-10.9.1
  (package
    (name "node-google-auth-library")
    (version "10.9.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/google-auth-library"
                           "/-/google-auth-library-" version ".tgz"))
       (sha256
        (base32 "0yijnnlxqhw8iypc3jqpr7923f6nb0j7g8cfb9w2gsi8ajw315a9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-google-logging-utils-1.1.3)
                  (existing-node 'node-ecdsa-sig-formatter-1.0.11)
                  (existing-node 'node-gcp-metadata-8.1.2)
                  (existing-node 'node-base64-js-1.5.1)
                  node-gaxios-7.3.1
                  (existing-node 'node-jws-4.0.1)))
    (home-page
     (string-append "https://github.com/googleapis/google-cloud-node/tree/main/core/"
                    "packages/google-auth-library-nodejs"))
    (synopsis "Google APIs Authentication Client Library for Node.js")
    (description "Google APIs Authentication Client Library for Node.js.")
    (license license:asl2.0)))

(define node-google-genai-2.32.0
  (package
    (name "node-google-genai")
    (version "2.32.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@google/genai"
                           "/-/genai-" version ".tgz"))
       (sha256
        (base32 "0lm0iv2hha8g8z53v7gxrj712snqniy669f91nqg53f25r6mvflk"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-google-auth-library-10.9.1 node-protobufjs-7.6.6
                  (existing-node 'node-p-retry-4.6.2) node-ws-8.23.1
                  node-modelcontextprotocol-sdk-1.32.2))
    (home-page "https://github.com/googleapis/js-genai")
    (synopsis
     "Google Gen AI SDK for JavaScript")
    (description
     "Google Gen AI SDK for JavaScript and TypeScript.")
    (license license:asl2.0)))

(define node-ws-8.23.1
  (package
    (name "node-ws")
    (version "8.23.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/ws" "/-/ws-" version
                           ".tgz"))
       (sha256
        (base32 "1pjab2fl5c5q8c8mz5yszgfyn1dinppp0dj1dl9jvzf47j66w8w6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/websockets/ws")
    (synopsis
     (string-append "Simple to use, blazing fast and thoroughly tested websocket client "
                    "and server for Node.js"))
    (description
     "Simple to use, blazing fast and thoroughly tested websocket client and server for
Node.js.")
    (license license:expat)))

(define node-yargs-17.7.3
  (package
    (name "node-yargs")
    (version "17.7.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/yargs" "/-/yargs-"
                           version ".tgz"))
       (sha256
        (base32 "0zkiz00wclf5vkgmwiz64022dnkabwbxpzkvkkddiw3l8s1k1b3n"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-require-directory)
                  (existing-node 'node-get-caller-file)
                  (existing-node 'node-yargs-parser-21.1.1)
                  (existing-node 'node-string-width-4)
                  (existing-node 'node-escalade)
                  (existing-node 'node-cliui-8.0.1)
                  (existing-node 'node-y18n)))
    (home-page "https://yargs.js.org/")
    (synopsis "yargs the modern, pirate-themed, successor to optimist")
    (description "Yargs the modern, pirate-themed, successor to optimist.")
    (license license:expat)))

(define node-node-edge-tts-1.2.12
  (package
    (name "node-node-edge-tts")
    (version "1.2.12")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/node-edge-tts"
                           "/-/node-edge-tts-" version ".tgz"))
       (sha256
        (base32 "1b263dbzj6a0vwcxwpj9mlwqvvcy5fyc3dbhy928wxjg2v5h5xi0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-https-proxy-agent) node-yargs-17.7.3
                  node-ws-8.23.1))
    (home-page "https://github.com/SchneeHertz/node-edge-tts")
    (synopsis
     (string-append "node-edge-tts is a module that using Microsoft Edge's online TTS "
                    "(Text-to-Speech) service on the Node.js"))
    (description
     "@code{node-edge-tts} is a module that using Microsoft Edge's online TTS
(Text-to-Speech) service on the Node.js.")
    (license license:expat)))

(define node-clack-core-1.5.1
  (package
    (name "node-clack-core")
    (version "1.5.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@clack/core" "/-/core-"
                           version ".tgz"))
       (sha256
        (base32 "1p90s126nrpm27yn7wiig3mx9jsvx7vp1677qlxmxnhl7sj7nv15"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-fast-wrap-ansi-0.2.2)
                  (existing-node 'node-sisteransi-1.0.5)))
    (home-page "https://github.com/bombshell-dev/clack/tree/main/packages/core")
    (synopsis
     (string-append "Clack contains low-level primitives for implementing your own "
                    "command-line applications"))
    (description
     "Clack contains low-level primitives for implementing your own command-line
applications.")
    (license license:expat)))

(define node-clack-prompts-1.8.1
  (package
    (name "node-clack-prompts")
    (version "1.8.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@clack/prompts"
                           "/-/prompts-" version ".tgz"))
       (sha256
        (base32 "02rd7qff63ri048vi06xhnld1080mgbivz53fqmfhddxyh5ygqd4"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-fast-string-width-3.0.2)
                  (existing-node 'node-fast-wrap-ansi-0.2.2)
                  node-clack-core-1.5.1
                  (existing-node 'node-sisteransi-1.0.5)))
    (home-page "https://github.com/bombshell-dev/clack/tree/main/packages/prompts")
    (synopsis "Interactive command-line prompts")
    (description "Interactive command-line prompts.")
    (license license:expat)))

(define node-proxy-from-env-2.1.0
  (package
    (name "node-proxy-from-env")
    (version "2.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/proxy-from-env"
                           "/-/proxy-from-env-" version ".tgz"))
       (sha256
        (base32 "16pw35z3sx0jkl20wi942kmvfnaqh1jdkf00vbaij8rq3szjvig9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/Rob--W/proxy-from-env")
    (synopsis
     (string-append "Offers getProxyForUrl to get the proxy URL for a URL, respecting "
                    "the *_PROXY (e.g. HTTP_PROXY) and NO_PROXY environment variables"))
    (description
     "Offers @code{getProxyForUrl} to get the proxy URL for a URL, respecting the
*_PROXY (e.g. HTTP_PROXY) and NO_PROXY environment variables.")
    (license license:expat)))

(define node-obug-3.0.0
  (package
    (name "node-obug")
    (version "3.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/obug" "/-/obug-"
                           version ".tgz"))
       (sha256
        (base32 "049xzxvap2l45ck4naird4zmphrz3hx2zi73pmm8n14c670c1zpc"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/sxzz/obug")
    (synopsis
     (string-append "lightweight JavaScript debugging utility, forked from debug, "
                    "featuring TypeScript and ESM support."))
    (description
     "This package provides a lightweight @code{JavaScript} debugging utility, forked
from debug, featuring @code{TypeScript} and ESM support.")
    (license license:expat)))

(define node-babel-template-8.1.2
  (package
    (name "node-babel-template")
    (version "8.1.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@babel/template"
                           "/-/template-" version ".tgz"))
       (sha256
        (base32 "15m44mlllakxb7asbq0jb6lqlxcsp6ciksijaciws0n7x1cx2l7w"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-babel-code-frame-8.0.6 node-babel-parser-8.1.3
                  node-babel-types-8.1.3))
    (home-page "https://babel.dev/docs/en/next/babel-template")
    (synopsis "Generate an AST from a string template")
    (description "Generate an AST from a string template.")
    (license license:expat)))

(define node-babel-generator-8.1.4
  (package
    (name "node-babel-generator")
    (version "8.1.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@babel/generator"
                           "/-/generator-" version ".tgz"))
       (sha256
        (base32 "1q5v8ps3qffa0nwpkcsm5rcjs0bq7bkxvcjfj1hfsvasajgdcfdm"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-jridgewell-trace-mapping-0.3.31
                  node-jridgewell-gen-mapping-0.4.0-beta.0
                  node-babel-parser-8.1.3
                  node-types-jsesc-2.5.1
                  node-babel-types-8.1.3
                  node-jsesc-3.1.0))
    (home-page "https://babel.dev/docs/en/next/babel-generator")
    (synopsis "Turns an AST into code")
    (description "Turns an AST into code.")
    (license license:expat)))

(define node-js-tokens-10.0.2
  (package
    (name "node-js-tokens")
    (version "10.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/js-tokens"
                           "/-/js-tokens-" version ".tgz"))
       (sha256
        (base32 "13cg0wvcsi6llra40vi6inh778vwicsp1vdb0q952787ic63ca81"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/lydell/js-tokens")
    (synopsis "Tiny JavaScript tokenizer")
    (description "Tiny @code{JavaScript} tokenizer.")
    (license license:expat)))

(define node-babel-code-frame-8.0.6
  (package
    (name "node-babel-code-frame")
    (version "8.0.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@babel/code-frame"
                           "/-/code-frame-" version ".tgz"))
       (sha256
        (base32 "1zz1dyijrj2mn34a133bqb2ch1vvbw2x9sxvz9bdmw35b53a8h69"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-babel-helper-validator-identifier-8.0.6
                  node-js-tokens-10.0.2))
    (home-page "https://babel.dev/docs/en/next/babel-code-frame")
    (synopsis
     "Generate errors that contain a code frame that point to source locations")
    (description
     "Generate errors that contain a code frame that point to source locations.")
    (license license:expat)))

(define node-babel-helper-globals-8.0.6
  (package
    (name "node-babel-helper-globals")
    (version "8.0.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@babel/helper-globals"
                           "/-/helper-globals-" version ".tgz"))
       (sha256
        (base32 "01lfk78ylkzn8ymx0m700jy5c95f1xdwp800xfm6yz95hqdymdqz"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://www.npmjs.com/package/node-babel-helper-globals")
    (synopsis "collection of JavaScript globals for Babel internal usage")
    (description
     "This package provides a collection of @code{JavaScript} globals for Babel internal
usage.")
    (license license:expat)))

(define node-babel-traverse-8.0.10
  (package
    (name "node-babel-traverse")
    (version "8.0.10")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@babel/traverse"
                           "/-/traverse-" version ".tgz"))
       (sha256
        (base32 "1gh32i50pzikykkjjpgw4h33afyapwsjg697flpkkpgidp98jd83"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-babel-helper-globals-8.0.6
                  node-babel-code-frame-8.0.6
                  node-babel-generator-8.1.4
                  node-babel-template-8.1.2
                  node-babel-parser-8.1.3
                  node-babel-types-8.1.3
                  node-obug-3.0.0))
    (home-page "https://babel.dev/docs/en/next/babel-traverse")
    (synopsis
     (string-append "The Babel Traverse module maintains the overall tree state, and is "
                    "responsible for replacing, removing, and adding nodes"))
    (description
     "The Babel Traverse module maintains the overall tree state, and is responsible for
replacing, removing, and adding nodes.")
    (license license:expat)))

(define node-resvg-resvg-js-2.6.2
  (package
    (name "node-resvg-resvg-js")
    (version "2.6.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@resvg/resvg-js"
                           "/-/resvg-js-" version ".tgz"))
       (sha256
        (base32 "0hrahy3102r5pyv4q7s4xq5k9kv5fjsj0wyrlsy44fjr5p1nfk2v"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/yisibl/resvg-js")
    (synopsis
     "high-performance SVG renderer and toolkit, powered by Rust based resvg and napi-rs")
    (description
     "This package provides a high-performance SVG renderer and toolkit, powered by Rust
based resvg and napi-rs.")
    (license license:mpl2.0)))

(define node-lru-cache-11.5.3
  (package
    (name "node-lru-cache")
    (version "11.5.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/lru-cache"
                           "/-/lru-cache-" version ".tgz"))
       (sha256
        (base32 "1n4483fb5bz9nfra86m2ll4sqw4b1h98x9fcs8q1s2fhsyxkk1yi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/isaacs/node-lru-cache")
    (synopsis "cache object that deletes the least-recently-used items.")
    (description
     "This package provides a cache object that deletes the least-recently-used items.")
    (license license:blue-oak1.0.0)))

(define node-hosted-git-info-10.1.1
  (package
    (name "node-hosted-git-info")
    (version "10.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/hosted-git-info"
                           "/-/hosted-git-info-" version ".tgz"))
       (sha256
        (base32 "1gm0x2xqhi0spij90si2vaxwjykdparpzccgi7vgrxqvl7aa5g2f"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-lru-cache-11.5.3))
    (home-page "https://github.com/npm/hosted-git-info")
    (synopsis
     (string-append "Provides metadata and conversions from repository urls for GitHub, "
                    "Bitbucket and GitLab"))
    (description
     "This package provides metadata and conversions from repository urls for
@code{GitHub}, Bitbucket and @code{GitLab}.")
    (license license:isc)))

(define node-playwright-core-1.64.1
  (package
    (name "node-playwright-core")
    (version "1.64.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/playwright-core"
                           "/-/playwright-core-" version ".tgz"))
       (sha256
        (base32 "11815b6bpx8rsccl4vbplh2fhg6m17vq68jg8lvm1jb7r41kgw1s"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://playwright.dev")
    (synopsis "high-level API to automate web browsers")
    (description
     "This package provides a high-level API to automate web browsers.")
    (license license:asl2.0)))

(define node-web-tree-sitter-0.27.1
  (package
    (name "node-web-tree-sitter")
    (version "0.27.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/web-tree-sitter"
                           "/-/web-tree-sitter-" version ".tgz"))
       (sha256
        (base32 "03r7h1d5pv6rz1gykixqjxriv96ymsvim1a288laaw5qkrjxnikk"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/tree-sitter/tree-sitter")
    (synopsis "Tree-sitter bindings for the web")
    (description "Tree-sitter bindings for the web.")
    (license license:expat)))

(define node-jsesc-3.1.0
  (package
    (name "node-jsesc")
    (version "3.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/jsesc" "/-/jsesc-"
                           version ".tgz"))
       (sha256
        (base32 "029w1pc3jck2y6bg2g9vvz3mij38l992zb7jhfzp16narhjj4w8c"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://mths.be/jsesc")
    (synopsis
     (string-append "Given some data, jsesc returns the shortest possible stringified & "
                    "ASCII-safe representation of that data"))
    (description
     "Given some data, jsesc returns the shortest possible stringified & ASCII-safe
representation of that data.")
    (license license:expat)))

(define node-types-jsesc-2.5.1
  (package
    (name "node-types-jsesc")
    (version "2.5.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@types/jsesc"
                           "/-/jsesc-" version ".tgz"))
       (sha256
        (base32 "1y76h4kawlz174bi2q4dvndlhaz042wn164aj7a8hkh7lm4jiiwz"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://www.npmjs.com/package/node-types-jsesc")
    (synopsis "TypeScript definitions for jsesc")
    (description "@code{TypeScript} definitions for jsesc.")
    (license license:expat)))

(define node-babel-helper-string-parser-8.1.3
  (package
    (name "node-babel-helper-string-parser")
    (version "8.1.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@babel/helper-string-parser"
             "/-/helper-string-parser-" version ".tgz"))
       (sha256
        (base32 "1ch6f9srsfflqhz3m5wfrhg0rk5f2nxfawv3f3nzwgi9h9n16mvk"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://babel.dev/docs/en/next/babel-helper-string-parser")
    (synopsis "utility package to parse strings")
    (description "This package provides a utility package to parse strings.")
    (license license:expat)))

(define node-babel-helper-validator-identifier-8.0.6
  (package
    (name "node-babel-helper-validator-identifier")
    (version "8.0.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@babel/helper-validator-identifier"
             "/-/helper-validator-identifier-" version ".tgz"))
       (sha256
        (base32 "02qifm0l12dl8azbj2hx0sshmq9mxamibza2rqgkv36fp9cbzfcy"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://www.npmjs.com/package/node-babel-helper-validator-identifier")
    (synopsis "Validate identifier/keywords name")
    (description "Validate identifier/keywords name.")
    (license license:expat)))

(define node-babel-types-8.1.3
  (package
    (name "node-babel-types")
    (version "8.1.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@babel/types"
                           "/-/types-" version ".tgz"))
       (sha256
        (base32 "1x0dqgpapa7gicdsg4zi7j2gz98yx4m1l3xzipk9h48adh5h6hln"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-babel-helper-validator-identifier-8.0.6
                  node-babel-helper-string-parser-8.1.3))
    (home-page "https://babel.dev/docs/en/next/babel-types")
    (synopsis "Babel Types is a Lodash-esque utility library for AST nodes")
    (description
     "Babel Types is a Lodash-esque utility library for AST nodes.")
    (license license:expat)))

(define node-babel-parser-8.1.3
  (package
    (name "node-babel-parser")
    (version "8.1.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@babel/parser"
                           "/-/parser-" version ".tgz"))
       (sha256
        (base32 "18bcbwblxd2xyg4mpzxm5yi1lnviil9x94xvxkj3bgvfcxxidw6b"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-babel-types-8.1.3))
    (home-page "https://babel.dev/docs/en/next/babel-parser")
    (synopsis "JavaScript parser")
    (description "This package provides a @code{JavaScript} parser.")
    (license license:expat)))

(define node-jridgewell-gen-mapping-0.4.0-beta.0
  (package
    (name "node-jridgewell-gen-mapping")
    (version "0.4.0-beta.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@jridgewell/gen-mapping"
             "/-/gen-mapping-" version ".tgz"))
       (sha256
        (base32 "0f06badd8yfrajy63h95pc4kdr7qgqwvc2nijcijxc1rkdv9l9rb"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-jridgewell-trace-mapping-0.3.31
                  node-jridgewell-sourcemap-codec-1.6.0))
    (home-page "https://github.com/jridgewell/sourcemaps/tree/main/packages/gen-mapping")
    (synopsis "Generate source maps")
    (description "Generate source maps.")
    (license license:expat)))

(define node-jridgewell-resolve-uri-3.1.3
  (package
    (name "node-jridgewell-resolve-uri")
    (version "3.1.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@jridgewell/resolve-uri"
             "/-/resolve-uri-" version ".tgz"))
       (sha256
        (base32 "08pvp036l3v5d22i1gk8r4jwq7wl3iq412id1w5w1fikdmxgvqh9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/jridgewell/resolve-uri")
    (synopsis "Resolve a URI relative to an optional base URI")
    (description "Resolve a URI relative to an optional base URI.")
    (license license:expat)))

(define node-jridgewell-sourcemap-codec-1.6.0
  (package
    (name "node-jridgewell-sourcemap-codec")
    (version "1.6.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@jridgewell/sourcemap-codec"
             "/-/sourcemap-codec-" version ".tgz"))
       (sha256
        (base32 "09byp689l93cv026g48vy9n9hz9g4xi8cbzzp00psd4cmzv3a2pk"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page
     (string-append "https://github.com/jridgewell/sourcemaps/tree/main/packages/"
                    "sourcemap-codec"))
    (synopsis "Encode/decode sourcemap mappings")
    (description "Encode/decode sourcemap mappings.")
    (license license:expat)))

(define node-jridgewell-trace-mapping-0.3.31
  (package
    (name "node-jridgewell-trace-mapping")
    (version "0.3.31")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@jridgewell/trace-mapping"
             "/-/trace-mapping-" version ".tgz"))
       (sha256
        (base32 "1krw8nqmca9k4gb20kh9mpfsjb2b6ggrx226haz5l3b336hp2k66"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-jridgewell-sourcemap-codec-1.6.0
                  node-jridgewell-resolve-uri-3.1.3))
    (home-page
     (string-append "https://github.com/jridgewell/sourcemaps/tree/main/packages/"
                    "trace-mapping"))
    (synopsis "Trace the original position through a source map")
    (description "Trace the original position through a source map.")
    (license license:expat)))

(define node-babel-generator-8.0.10
  (package
    (name "node-babel-generator")
    (version "8.0.10")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@babel/generator"
                           "/-/generator-" version ".tgz"))
       (sha256
        (base32 "1bawy4fqzhfmvsfzhvr0pi02k2zxha5syipghxx69qrrspmngrvr"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-jridgewell-trace-mapping-0.3.31
                  node-jridgewell-gen-mapping-0.4.0-beta.0
                  node-babel-parser-8.1.3
                  node-types-jsesc-2.5.1
                  node-babel-types-8.1.3
                  node-jsesc-3.1.0))
    (home-page "https://babel.dev/docs/en/next/babel-generator")
    (synopsis "Turns an AST into code")
    (description "Turns an AST into code.")
    (license license:expat)))

(define node-tslib-2.9.1
  (package
    (name "node-tslib")
    (version "2.9.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/tslib" "/-/tslib-"
                           version ".tgz"))
       (sha256
        (base32 "02k782x297dqwiilc0vmgdcf5gwlmsvc2g24hsq63hqjnm3ax4l0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://www.typescriptlang.org/")
    (synopsis "Runtime library for TypeScript helper functions")
    (description "Runtime library for @code{TypeScript} helper functions.")
    (license license:bsd-0)))

(define node-homebridge-ciao-1.3.12
  (package
    (name "node-homebridge-ciao")
    (version "1.3.12")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@homebridge/ciao"
                           "/-/ciao-" version ".tgz"))
       (sha256
        (base32 "0k6mzp5rybmkxprawmnpa8arbrbmfcj1pz6kkrp2l9y7wpv7zxhz"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-source-map-support-0.5.21)
                  (existing-node 'node-fast-deep-equal) node-tslib-2.9.1
                  (existing-node 'node-debug-4.4.3)))
    (home-page "https://github.com/homebridge/ciao")
    (synopsis
     (string-append "ciao is a RFC 6763 compliant dns-sd library, advertising on "
                    "multicast dns (RFC 6762) implemented in plain "
                    "Typescript/JavaScript"))
    (description
     "Ciao is a RFC 6763 compliant dns-sd library, advertising on multicast dns (RFC
6762) implemented in plain Typescript/@code{JavaScript}.")
    (license license:expat)))

(define node-lydell-node-pty-1.2.0-beta.18
  (package
    (name "node-lydell-node-pty")
    (version "1.2.0-beta.18")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@lydell/node-pty"
                           "/-/node-pty-" version ".tgz"))
       (sha256
        (base32 "0qhkvwh4pjdrjsx6yk5g01aidi7lhqfvi75nbxmx8i7fx243pda8"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/lydell/node-pty")
    (synopsis "Smaller distribution of node-pty")
    (description "Smaller distribution of node-pty.")
    (license license:expat)))

(define node-fast-sha256-1.3.0
  (package
    (name "node-fast-sha256")
    (version "1.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/fast-sha256"
                           "/-/fast-sha256-" version ".tgz"))
       (sha256
        (base32 "1xl45kfg22wr0qnzybw05aahbwdlcl7lsz8f4nqwzjadb6i7x2ag"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/dchest/fast-sha256-js")
    (synopsis
     (string-append "SHA-256, HMAC and PBKDF2 implementation with typed arrays for "
                    "modern browsers and Node.js"))
    (description
     "SHA-256, HMAC and PBKDF2 implementation with typed arrays for modern browsers and
Node.js.")
    (license license:unlicense)))

(define node-stablelib-base64-1.0.1
  (package
    (name "node-stablelib-base64")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@stablelib/base64"
                           "/-/base64-" version ".tgz"))
       (sha256
        (base32 "0sjrdadiyy1xyh6lp9pdlbxk8qdx6lgxn9bqdi1qfgqd5qfp2c01"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/StableLib/stablelib/tree/master/packages/base64")
    (synopsis "Base64 encoding and decoding")
    (description "Base64 encoding and decoding.")
    (license license:expat)))

(define node-standardwebhooks-1.3.0
  (package
    (name "node-standardwebhooks")
    (version "1.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/standardwebhooks"
                           "/-/standardwebhooks-" version ".tgz"))
       (sha256
        (base32 "1h75b0cxg4q04s3z76g60pn158fvqa3g2mi8vnpq63bcbr80xnmc"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-stablelib-base64-1.0.1 node-fast-sha256-1.3.0))
    (home-page
     (string-append "https://github.com/standard-webhooks/standard-webhooks/tree/"
                    "main/libraries/javascript"))
    (synopsis "Standard Webhooks for TypeScript")
    (description "Standard Webhooks for @code{TypeScript}.")
    (license license:expat)))

(define node-opentelemetry-api-1.10.0
  (package
    (name "node-opentelemetry-api")
    (version "1.10.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@opentelemetry/api"
                           "/-/api-" version ".tgz"))
       (sha256
        (base32 "1nbdv32sswlj5rj15yv36l9dbmhs4cfwhi1w4bp679ci7nl34dyj"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/open-telemetry/opentelemetry-js/tree/main/api")
    (synopsis "Public API for OpenTelemetry")
    (description "Public API for @code{OpenTelemetry}.")
    (license license:asl2.0)))

(define node-anthropic-ai-sdk-0.137.0
  (package
    (name "node-anthropic-ai-sdk")
    (version "0.137.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@anthropic-ai/sdk"
                           "/-/sdk-" version ".tgz"))
       (sha256
        (base32 "1ywdsr1jxmnzm38r0w4fajgw5j8bcg041xrkrr29a2dinymx8qpb"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-opentelemetry-api-1.10.0
                  (existing-node 'node-json-schema-to-ts-3.1.1)
                  node-standardwebhooks-1.3.0 node-zod-4.6.7))
    (home-page "https://github.com/anthropics/anthropic-sdk-typescript")
    (synopsis "The official TypeScript library for the Anthropic API")
    (description
     "The official @code{TypeScript} library for the Anthropic API.")
    (license license:expat)))

(define node-openclaw-fs-safe-0.27.1
  (package
    (name "node-openclaw-fs-safe")
    (version "0.27.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@openclaw/fs-safe"
                           "/-/fs-safe-" version ".tgz"))
       (sha256
        (base32 "05ayxyf88rs9zpb7ghxcyxc3wlwj65k1s92932ajgj398a442299"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://fs-safe.io")
    (synopsis
     (string-append "Capability-style filesystem roots for Node.js apps that handle "
                    "untrusted relative paths"))
    (description
     "Capability-style filesystem roots for Node.js apps that handle untrusted relative
paths.")
    (license license:expat)))

(define node-ubjs-core-0.31.0-3
  (package
    (name "node-ubjs-core")
    (version "0.31.0-3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@ubjs/core" "/-/core-"
                           version ".tgz"))
       (sha256
        (base32 "0lbiiizbgycm2lbw0iq6vnpl6nh5vkav4m77m1llbixxk039bmvl"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/jhugman/uniffi-bindgen-react-native")
    (synopsis
     "Runtime support for uniffi-bindgen-javascript generated bindings")
    (description
     "Runtime support for uniffi-bindgen-javascript generated bindings.")
    (license license:mpl2.0)))

(define node-ubjs-node-0.31.0-3
  (package
    (name "node-ubjs-node")
    (version "0.31.0-3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@ubjs/node" "/-/node-"
                           version ".tgz"))
       (sha256
        (base32 "02bsa1cf8dy9vjm8aqwyf9iar3y1r529chr3mbwp5l26zhy8zhg5"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page
     (string-append "https://github.com/jhugman/uniffi-bindgen-react-native/tree/"
                    "main/runtimes/napi"))
    (synopsis "N-API runtime for UniFFI JavaScript bindings")
    (description "N-API runtime for UniFFI JavaScript bindings.")
    (license license:mpl2.0)))

(define node-trycua-cua-driver-0.37.0
  (package
    (name "node-trycua-cua-driver")
    (version "0.37.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@trycua/cua-driver"
                           "/-/cua-driver-" version ".tgz"))
       (sha256
        (base32 "1kc1bz9clm95ywxmfcmzkbd2nmz56fi4hk8pirl60qp2vv2wcdp8"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (inputs (list node-ubjs-node-0.31.0-3 node-ubjs-core-0.31.0-3))
    (home-page "https://github.com/trycua/cua")
    (synopsis "Rust-backed Cua Driver SDK and embedded Node host")
    (description "Rust-backed Cua Driver SDK and embedded Node host.")
    (license license:expat)))

(define node-openclaw-proc-safe-0.4.2
  (package
    (name "node-openclaw-proc-safe")
    (version "0.4.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@openclaw/proc-safe"
                           "/-/proc-safe-" version ".tgz"))
       (sha256
        (base32 "098pgr96l98ayyilzjvd2ggn5sy9qxnmlccgnd4ybzjc8kl4ysfj"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/openclaw/proc-safe")
    (synopsis
     "Typed process identity, inspection, supervision, and service-manager primitives")
    (description
     "Typed process identity, inspection, supervision, and service-manager primitives.")
    (license license:expat)))

(define node-undici-8.14.0
  (package
    (name "node-undici")
    (version "8.14.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/undici" "/-/undici-"
                           version ".tgz"))
       (sha256
        (base32 "03a72cmb39njjh6yyajs1fz86nk7s2zgh9838a57n4h35blqh4p4"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://undici.nodejs.org")
    (synopsis "An HTTP/1.1 client, written from scratch for Node.js")
    (description "An HTTP/1.1 client, written from scratch for Node.js.")
    (license license:expat)))

(define node-openclaw-proxyline-0.4.1
  (package
    (name "node-openclaw-proxyline")
    (version "0.4.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@openclaw/proxyline"
                           "/-/proxyline-" version ".tgz"))
       (sha256
        (base32 "1yj08kys4a0ch4m6cvjznbmwpfnssyz9by61265xq8687i707bl9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://proxyline.dev")
    (synopsis "Process-global proxy routing for Node.js")
    (description "Process-global proxy routing for Node.js.")
    (license license:expat)
    (inputs (list node-undici-8.12.3))))

(define node-toon-format-toon-4.4.0
  (package
    (name "node-toon-format-toon")
    (version "4.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@toon-format/toon"
                           "/-/toon-" version ".tgz"))
       (sha256
        (base32 "1a0s33bjk5pgnr8hdnbzpm1x5rx0890pagwxy3gv1f4a16m4561s"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://toonformat.dev")
    (synopsis "Compact JSON serialization for language-model prompts")
    (description "Compact JSON serialization for language-model prompts.")
    (license license:expat)))

(define node-blackwell-systems-gcf-2.6.1
  (package
    (name "node-blackwell-systems-gcf")
    (version "2.6.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@blackwell-systems/gcf"
             "/-/gcf-" version ".tgz"))
       (sha256
        (base32 "1y7p1x8h2g5ik0xb2h08gpwnlxk1avbqw3rbs2yblkydcdi5xd6j"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://gcformat.com/")
    (synopsis
     (string-append "The AI-native wire format for structured data. 50-92% fewer tokens "
                    "than JSON, with multi-turn delta encoding for agent loops. 100% "
                    "comprehension on every frontier model. Zero dependencies"))
    (description
     "The AI-native wire format for structured data. 50-92% fewer tokens than JSON, with
multi-turn delta encoding for agent loops. 100% comprehension on every
frontier model.  Zero dependencies.")
    (license license:expat)))

(define node-chrome-devtools-mcp-1.12.0
  (package
    (name "node-chrome-devtools-mcp")
    (version "1.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/chrome-devtools-mcp"
                           "/-/chrome-devtools-mcp-" version ".tgz"))
       (sha256
        (base32 "0q53sb2v1afam8p9wa1s6v5vi98c79hfs2b1gmwiqy1yghbf7baa"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/ChromeDevTools/chrome-devtools-mcp")
    (synopsis "MCP server for Chrome DevTools")
    (description "MCP server for Chrome @code{DevTools}.")
    (license license:asl2.0)
    (inputs (list node-toon-format-toon-4.4.0 node-blackwell-systems-gcf-2.6.1))))

(define node-import-meta-resolve-4.2.0
  (package
    (name "node-import-meta-resolve")
    (version "4.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/import-meta-resolve"
                           "/-/import-meta-resolve-" version ".tgz"))
       (sha256
        (base32 "118hq1mx916yjk5pmqdmbhkd0kq57z7zd8cvyyfhkcfmcif8kmc9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/wooorm/import-meta-resolve")
    (synopsis "Resolve module specifiers like Node.js")
    (description "Resolve module specifiers like Node.js.")
    (license license:expat)))

(define node-marked-18.0.11
  (package
    (name "node-marked")
    (version "18.0.11")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/marked" "/-/marked-"
                           version ".tgz"))
       (sha256
        (base32 "155rcvljxqk6s957g70fjvwyxxz9zrlzl64im3hp67jmqxv59xff"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://marked.js.org")
    (synopsis "markdown parser built for speed")
    (description "This package provides a markdown parser built for speed.")
    (license license:expat)))

(define node-marked-cjk-friendly-0.1.2
  (package
    (name "node-marked-cjk-friendly")
    (version "0.1.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/marked-cjk-friendly"
                           "/-/marked-cjk-friendly-" version ".tgz"))
       (sha256
        (base32 "02fddrbfxs77204rfk1ja1f09ryihmqk2agr6az6fx8a0ksr3dyf"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://www.npmjs.com/package/node-marked-cjk-friendly")
    (synopsis
     (string-append "Marked.js extension to make Markdown emphasis (`**`) in CommonMark "
                    "more friendly with Chinese, Japanese, and Korean (CJK)"))
    (description
     "Marked.js extension to make Markdown emphasis (@code{**}) in @code{CommonMark}
more friendly with Chinese, Japanese, and Korean (CJK).")
    (license license:expat)
    (inputs (list node-marked-18.0.11))))

(define node-earendil-works-pi-tui-1.4.0
  (package
    (name "node-earendil-works-pi-tui")
    (version "1.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@earendil-works/pi-tui"
             "/-/pi-tui-" version ".tgz"))
       (sha256
        (base32 "1khn88g77kxhrvfnrfj2qpldng5kipmrrpx5kcc0rwrm315d84mi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-get-east-asian-width-1.6.0)
                  node-marked-cjk-friendly-0.1.2 node-marked-18.0.11))
    (home-page "https://github.com/earendil-works/pi")
    (synopsis
     (string-append "Terminal User Interface library with differential rendering for "
                    "efficient text-based applications"))
    (description
     "Terminal User Interface library with differential rendering for efficient
text-based applications.")
    (license license:expat)))

(define node-agentclientprotocol-sdk-2.1.0
  (package
    (name "node-agentclientprotocol-sdk")
    (version "2.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@agentclientprotocol/sdk" "/-/sdk-"
             version ".tgz"))
       (sha256
        (base32 "1dqlngcrwdkpzgwvbcq0ayjcim10jihbsdxy7ha6khwa4aama32v"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/agentclientprotocol/typescript-sdk")
    (synopsis
     (string-append "The Agent Client Protocol (ACP) is a protocol that standardizes "
                    "communication between *code editors* (interactive programs for "
                    "viewing and editing source code) and *coding agents* (programs "
                    "that use generative AI to autonomously modify code)"))
    (description
     "The Agent Client Protocol (ACP) is a protocol that standardizes communication
between *code editors* (interactive programs for viewing and editing source
code) and *coding agents* (programs that use generative AI to autonomously
modify code).")
    (license license:asl2.0)
    (inputs (list node-zod-4.6.7 node-modelcontextprotocol-server-2.4.0))))

(define node-cfworker-json-schema-4.1.6
  (package
    (name "node-cfworker-json-schema")
    (version "4.1.6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@cfworker/json-schema"
                           "/-/json-schema-" version ".tgz"))
       (sha256
        (base32 "1xc690kwpybs4d9rqlwkp06i12683flx23l52y5s8klgl0vxcvw1"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page
     (string-append "https://github.com/cfworker/cfworker/tree/master/packages/"
                    "json-schema/README.md"))
    (synopsis
     (string-append "JSON schema validator that will run on Cloudflare workers. Supports "
                    "drafts 4, 7, 2019-09, and 2020-12."))
    (description
     "This package provides a JSON schema validator that will run on Cloudflare workers.
Supports drafts 4, 7, 2019-09, and 2020-12.")
    (license license:expat)))

(define node-path-to-regexp-8.4.2
  (package
    (name "node-path-to-regexp")
    (version "8.4.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/path-to-regexp"
                           "/-/path-to-regexp-" version ".tgz"))
       (sha256
        (base32 "0y5xr95pidzbnbi524y08d3gnapr9p2q0yyczrya58mhaff2lwg8"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/pillarjs/path-to-regexp")
    (synopsis "Express style path to RegExp utility")
    (description "Express style path to @code{RegExp} utility.")
    (license license:expat)))

(define node-router-2.3.0
  (package
    (name "node-router")
    (version "2.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/router" "/-/router-"
                           version ".tgz"))
       (sha256
        (base32 "0nrwvq3xlvf866ir3favkpy21ggwj8fyhfdfbl64qwpmzzkkf239"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-path-to-regexp-8.4.2
                  (existing-node 'node-is-promise)
                  (existing-node 'node-parseurl)
                  (existing-node 'node-debug-4.4.3)
                  (existing-node 'node-depd)))
    (home-page "https://github.com/pillarjs/router")
    (synopsis "Simple middleware-style router")
    (description "Simple middleware-style router.")
    (license license:expat)))

(define node-negotiator-1.1.0
  (package
    (name "node-negotiator")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/negotiator"
                           "/-/negotiator-" version ".tgz"))
       (sha256
        (base32 "1m6fj8fixhv6hcjnfipsal14h82zh6ipzjgaln4r39lyna1s5b84"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-content-type-2.1.0))
    (home-page "https://github.com/jshttp/negotiator")
    (synopsis "HTTP content negotiation")
    (description "HTTP content negotiation.")
    (license license:expat)))

(define node-proxy-addr-2.0.8
  (package
    (name "node-proxy-addr")
    (version "2.0.8")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/proxy-addr"
                           "/-/proxy-addr-" version ".tgz"))
       (sha256
        (base32 "11r55gx7w5cll6n4yw6zg6y60fq0lg9nlhlsi2r5424bnxaq1k7z"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-ipaddr-js)
                  (existing-node 'node-forwarded)))
    (home-page "https://github.com/jshttp/proxy-addr")
    (synopsis "Determine address of proxied request")
    (description "Determine address of proxied request.")
    (license license:expat)))

(define node-side-channel-list-1.0.1
  (package
    (name "node-side-channel-list")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/side-channel-list"
                           "/-/side-channel-list-" version ".tgz"))
       (sha256
        (base32 "1xvlmx2r27q14gg1qzns3fy8r2sp0r281y25f1sp5rsv46n98g3r"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-object-inspect-1.14.0
                  (existing-node 'node-es-errors)))
    (home-page "https://github.com/ljharb/side-channel-list")
    (synopsis
     "Store information about any JS value in a side channel, using a linked list")
    (description
     "Store information about any JS value in a side channel, using a linked list.")
    (license license:expat)))

(define node-object-inspect-1.14.0
  (package
    (name "node-object-inspect")
    (version "1.14.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/object-inspect"
                           "/-/object-inspect-" version ".tgz"))
       (sha256
        (base32 "0j7msph6v3lp3414dl17z65n8nz26rdcw0qi8zih7xd85hy7r9nk"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/inspect-js/object-inspect")
    (synopsis "string representations of objects in node and the browser")
    (description "String representations of objects in node and the browser.")
    (license license:expat)))

(define node-side-channel-1.1.1
  (package
    (name "node-side-channel")
    (version "1.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/side-channel"
                           "/-/side-channel-" version ".tgz"))
       (sha256
        (base32 "1mbv5s4a2yn8jmxl5mc6769360sjxm0gjf6r7hm6209r427vrvg6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-side-channel-weakmap)
                  (existing-node 'node-side-channel-map)
                  node-side-channel-list-1.0.1 node-object-inspect-1.14.0
                  (existing-node 'node-es-errors)))
    (home-page "https://github.com/ljharb/side-channel")
    (synopsis
     "Store information about any JS value in a side channel. Uses WeakMap if available")
    (description
     "Store information about any JS value in a side channel.  Uses @code{WeakMap} if
available.")
    (license license:expat)))

(define node-qs-6.17.1
  (package
    (name "node-qs")
    (version "6.17.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/qs" "/-/qs-" version
                           ".tgz"))
       (sha256
        (base32 "1pnk7rvgdxn3h53vln9lyksm3ayldqi2vi28vl09jpq5w82mhh5p"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-es-define-property)
                  node-side-channel-1.1.1))
    (home-page "https://github.com/ljharb/qs")
    (synopsis
     "querystring parser that supports nesting and arrays, with a depth limit")
    (description
     "This package provides a querystring parser that supports nesting and arrays, with
a depth limit.")
    (license license:bsd-3)))

(define node-body-parser-2.4.0
  (package
    (name "node-body-parser")
    (version "2.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/body-parser"
                           "/-/body-parser-" version ".tgz"))
       (sha256
        (base32 "0mr3gfqi9qy13r7qacrgrj04kd9j8syxzs7y89cvva0hjzf24viz"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-content-type-2.1.0
                  node-on-finished-2.4.2
                  (existing-node 'node-http-errors-2.0.1)
                  node-iconv-lite-0.7.3
                  (existing-node 'node-raw-body-3.0.2)
                  (existing-node 'node-type-is-2.1.0)
                  (existing-node 'node-debug-4.4.3)
                  (existing-node 'node-bytes)
                  node-qs-6.17.1))
    (home-page "https://github.com/expressjs/body-parser")
    (synopsis "Node.js body parsing middleware")
    (description "Node.js body parsing middleware.")
    (license license:expat)))

(define node-content-type-2.1.0
  (package
    (name "node-content-type")
    (version "2.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/content-type"
                           "/-/content-type-" version ".tgz"))
       (sha256
        (base32 "0n6pa2s08s6fibxay10y4lk5sb2bw32l5a9s4vfrcypqvpjqx827"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/jshttp/content-type")
    (synopsis "Create and parse HTTP Content-Type header")
    (description "Create and parse HTTP Content-Type header.")
    (license license:expat)))

(define node-encodeurl-2.0.3
  (package
    (name "node-encodeurl")
    (version "2.0.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/encodeurl"
                           "/-/encodeurl-" version ".tgz"))
       (sha256
        (base32 "1kv37a6g1v1x0rcqq69433g3pwc0p83s1rznx42bjn6m3p9bggh3"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/pillarjs/encodeurl")
    (synopsis
     "Encode a URL to a percent-encoded form, excluding already-encoded sequences")
    (description
     "Encode a URL to a percent-encoded form, excluding already-encoded sequences.")
    (license license:expat)))

(define node-on-finished-2.4.2
  (package
    (name "node-on-finished")
    (version "2.4.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/on-finished"
                           "/-/on-finished-" version ".tgz"))
       (sha256
        (base32 "108sbpq5qy0g880wglwl1sr5fls1lib5skxvfp9dzwg9ajhcrxy9"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-ee-first)))
    (home-page "https://github.com/jshttp/on-finished")
    (synopsis "Execute a callback when a request closes, finishes, or errors")
    (description
     "Execute a callback when a request closes, finishes, or errors.")
    (license license:expat)))

(define node-range-parser-1.3.0
  (package
    (name "node-range-parser")
    (version "1.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/range-parser"
                           "/-/range-parser-" version ".tgz"))
       (sha256
        (base32 "1bhgiw8k39icavl8qkyzj6q8pbrkwzlmc0k86aqqhryvfb09xdsi"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/jshttp/range-parser")
    (synopsis "Range header field string parser")
    (description "Range header field string parser.")
    (license license:expat)))

(define node-content-disposition-2.0.1
  (package
    (name "node-content-disposition")
    (version "2.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/content-disposition"
                           "/-/content-disposition-" version ".tgz"))
       (sha256
        (base32 "1b7as4vyv516f65vcfvlvp8bm3r70kv1ws6v8crinzk2p2k1bf5r"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/jshttp/content-disposition")
    (synopsis "Create and parse Content-Disposition header")
    (description "Create and parse Content-Disposition header.")
    (license license:expat)))

(define node-express-5.3.0
  (package
    (name "node-express")
    (version "5.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/express" "/-/express-"
                           version ".tgz"))
       (sha256
        (base32 "0c4rg7xfh6hc26q01dzkd70mirlijb5r7p8xbwlr7hvdwfchsib2"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-content-disposition-2.0.1
                  (existing-node 'node-merge-descriptors)
                  (existing-node 'node-cookie-signature)
                  (existing-node 'node-serve-static-2.2.1)
                  node-range-parser-1.3.0
                  (existing-node 'node-finalhandler-2.1.1)
                  node-content-type-2.1.0
                  node-on-finished-2.4.2
                  (existing-node 'node-http-errors-2.0.1)
                  (existing-node 'node-escape-html)
                  node-body-parser-2.4.0
                  node-proxy-addr-2.0.8
                  (existing-node 'node-mime-types-3.0.2)
                  node-encodeurl-2.0.3
                  (existing-node 'node-statuses-2.0.2)
                  (existing-node 'node-parseurl)
                  (existing-node 'node-type-is-2.1.0)
                  (existing-node 'node-accepts)
                  node-router-2.3.0
                  (existing-node 'node-cookie)
                  (existing-node 'node-fresh)
                  (existing-node 'node-debug-4.4.3)
                  (existing-node 'node-vary)
                  (existing-node 'node-send-1.2.1)
                  (existing-node 'node-once-1.4.0)
                  (existing-node 'node-etag)
                  (existing-node 'node-depd)
                  node-qs-6.17.1))
    (home-page "https://expressjs.com/")
    (synopsis "Fast, unopinionated, minimalist web framework")
    (description "Fast, unopinionated, minimalist web framework.")
    (license license:expat)))

(define node-ip-address-10.7.7
  (package
    (name "node-ip-address")
    (version "10.7.7")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/ip-address"
                           "/-/ip-address-" version ".tgz"))
       (sha256
        (base32 "0siirkywwkxk6bbvi7gzvripic9wnhi9m7z4wh7j1s73mn1v2zfj"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/beaugunderson/ip-address")
    (synopsis
     "library for parsing IPv4 and IPv6 IP addresses in node and the browser.")
    (description
     "This package provides a library for parsing IPv4 and IPv6 IP addresses in node and
the browser.")
    (license license:expat)))

(define node-express-rate-limit-8.7.5
  (package
    (name "node-express-rate-limit")
    (version "8.7.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/express-rate-limit"
                           "/-/express-rate-limit-" version ".tgz"))
       (sha256
        (base32 "0hj0s0mf0jmpdy37gib7k17asrrkhl4ayqpq16n316c0w8fck67r"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-ip-address-10.7.7
                  (existing-node 'node-debug-4.4.3) node-express-5.3.0))
    (home-page "https://github.com/express-rate-limit/express-rate-limit")
    (synopsis
     (string-append "Basic IP rate-limiting middleware for Express. Use to limit "
                    "repeated requests to public APIs and/or endpoints such as password "
                    "reset"))
    (description
     "Basic IP rate-limiting middleware for Express.  Use to limit repeated requests to
public APIs and/or endpoints such as password reset.")
    (license license:expat)))

(define node-modelcontextprotocol-sdk-1.32.2
  (package
    (name "node-modelcontextprotocol-sdk")
    (version "1.32.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@modelcontextprotocol/sdk" "/-/sdk-"
             version ".tgz"))
       (sha256
        (base32 "1vqrzvj741nxnwwxxpf586d6rx7k780w8q5yv47pr4xpli9jbmdq"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-zod-to-json-schema-3.25.2)
                  node-express-rate-limit-8.7.5
                  node-eventsource-parser-3.1.1
                  (existing-node 'node-json-schema-typed-8.0.2)
                  node-hono-node-server-2.1.11
                  node-pkce-challenge-5.0.2
                  (existing-node 'node-content-type)
                  (existing-node 'node-eventsource-3.0.7)
                  (existing-node 'node-cross-spawn-7.0.6)
                  (existing-node 'node-ajv-formats-3.0.1)
                  (existing-node 'node-raw-body-3.0.2)
                  node-express-5.3.0
                  node-jose-6.2.18
                  node-hono-4.13.23
                  (existing-node 'node-cors-2.8.6)
                  node-zod-4.6.7
                  (existing-node 'node-ajv-8.20.0)
                  node-cfworker-json-schema-4.1.6
                  node-zod-4.6.7))
    (home-page "https://modelcontextprotocol.io")
    (synopsis "Model Context Protocol implementation for TypeScript")
    (description
     "Model Context Protocol implementation for @code{TypeScript}.")
    (license license:expat)))

(define node-hono-4.13.23
  (package
    (name "node-hono")
    (version "4.13.23")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/hono" "/-/hono-"
                           version ".tgz"))
       (sha256
        (base32 "1042xjmf54af28xiwwzzx4ppfk3r5d0xkkac9ic8vgyp78rxrxlc"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://hono.dev")
    (synopsis "Web framework built on Web Standards")
    (description "Web framework built on Web Standards.")
    (license license:expat)))

(define node-hono-node-server-2.1.11
  (package
    (name "node-hono-node-server")
    (version "2.1.11")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/@hono/node-server"
                           "/-/node-server-" version ".tgz"))
       (sha256
        (base32 "1k74frsxhiyy1gk12v2qfm3qh8y030cmsd2395caf8hjrpc1sg9b"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/honojs/node-server")
    (synopsis "Node.js Adapter for Hono")
    (description "Node.js Adapter for Hono.")
    (license license:expat)
    (inputs (list node-hono-4.13.23))))

(define node-modelcontextprotocol-node-2.1.2
  (package
    (name "node-modelcontextprotocol-node")
    (version "2.1.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@modelcontextprotocol/node"
             "/-/node-" version ".tgz"))
       (sha256
        (base32 "0c7znbl041z9kgw1r0p0dg8qvfa0gy93bd379rfvzidq3gj6d6fl"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-hono-node-server-2.1.11 node-hono-4.13.23
                  node-modelcontextprotocol-server-2.4.0))
    (home-page "https://modelcontextprotocol.io")
    (synopsis
     "Model Context Protocol implementation for TypeScript - Node.js middleware")
    (description
     "Model Context Protocol implementation for @code{TypeScript} - Node.js middleware.")
    (license license:asl2.0)))

(define node-jose-6.2.18
  (package
    (name "node-jose")
    (version "6.2.18")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/jose" "/-/jose-"
                           version ".tgz"))
       (sha256
        (base32 "014jlcxxxfka225gv4jnampbndxgkg0zmnfddf90yk7q4500pwbl"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://github.com/panva/jose")
    (synopsis
     (string-append "JWA, JWS, JWE, JWT, JWK, JWKS for Node.js, Browser, Cloudflare "
                    "Workers, Deno, Bun, and other Web-interoperable runtimes"))
    (description
     "JWA, JWS, JWE, JWT, JWK, JWKS for Node.js, Browser, Cloudflare Workers, Deno, Bun,
and other Web-interoperable runtimes.")
    (license license:expat)))

(define node-pkce-challenge-5.0.2
  (package
    (name "node-pkce-challenge")
    (version "5.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/pkce-challenge"
                           "/-/pkce-challenge-" version ".tgz"))
       (sha256
        (base32 "1ilxf1mf5hgm3ngwnc17mv90x0kv1lrrflb4mwknz7hxjkrhpmy3"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/crouchcd/pkce-challenge")
    (synopsis
     "Generate or verify a Proof Key for Code Exchange (PKCE) challenge pair")
    (description
     "Generate or verify a Proof Key for Code Exchange (PKCE) challenge pair.")
    (license license:expat)))

(define node-eventsource-parser-3.1.1
  (package
    (name "node-eventsource-parser")
    (version "3.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/eventsource-parser"
                           "/-/eventsource-parser-" version ".tgz"))
       (sha256
        (base32 "1v9niv3704fq0s4l1dpkp2zxncpb9i0p6gny8yn7dspcdk5a1824"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page "https://github.com/rexxars/eventsource-parser")
    (synopsis
     "Streaming, source-agnostic EventSource/Server-Sent Events parser")
    (description
     "Streaming, source-agnostic @code{EventSource/Server-Sent} Events parser.")
    (license license:expat)))

(define node-modelcontextprotocol-client-2.4.0
  (package
    (name "node-modelcontextprotocol-client")
    (version "2.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@modelcontextprotocol/client"
             "/-/client-" version ".tgz"))
       (sha256
        (base32 "1rqd2x254x1kv37b22madx8cd8yryp0mrxzn2jv393z63qg6vhsm"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-modelcontextprotocol-core-2.4.0
                  node-eventsource-parser-3.1.1
                  node-pkce-challenge-5.0.2
                  (existing-node 'node-eventsource-3.0.7)
                  (existing-node 'node-cross-spawn-7.0.6)
                  node-jose-6.2.18
                  node-zod-4.6.7))
    (home-page "https://modelcontextprotocol.io")
    (synopsis
     "Model Context Protocol implementation for TypeScript - Client package")
    (description
     "Model Context Protocol implementation for @code{TypeScript} - Client package.")
    (license license:asl2.0)))

(define node-zod-4.6.7
  (package
    (name "node-zod")
    (version "4.6.7")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/zod" "/-/zod-" version
                           ".tgz"))
       (sha256
        (base32 "166n05r9d8qg3w8yn3jvpmn562r7pr8wjgvrdql70cnrprax3vw4"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build))))
    (home-page "https://zod.dev")
    (synopsis
     (string-append "TypeScript-first schema declaration and validation library with "
                    "static type inference"))
    (description
     "@code{TypeScript-first} schema declaration and validation library with static type
inference.")
    (license license:expat)))

(define node-modelcontextprotocol-core-2.4.0
  (package
    (name "node-modelcontextprotocol-core")
    (version "2.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@modelcontextprotocol/core"
             "/-/core-" version ".tgz"))
       (sha256
        (base32 "1359wcavvljq753zj8fs9pfnr5vkqk8dpx782acnrsrywicyphg0"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-zod-4.6.7))
    (home-page "https://modelcontextprotocol.io")
    (synopsis "Core Model Context Protocol schemas and utilities")
    (description "Core Model Context Protocol schemas and utilities.")
    (license license:asl2.0)))

(define node-modelcontextprotocol-server-2.4.0
  (package
    (name "node-modelcontextprotocol-server")
    (version "2.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@modelcontextprotocol/server"
             "/-/server-" version ".tgz"))
       (sha256
        (base32 "1xs9bq7b3p4l00d3kpbajcn4ngi6im0pm2s08h96nvysii39gqaz"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list node-modelcontextprotocol-core-2.4.0 node-zod-4.6.7))
    (home-page "https://modelcontextprotocol.io")
    (synopsis
     "Model Context Protocol implementation for TypeScript - Server package")
    (description
     "Model Context Protocol implementation for @code{TypeScript} - Server package.")
    (license license:asl2.0)))

(define node-iconv-lite-0.7.3
  (package
    (name "node-iconv-lite")
    (version "0.7.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/iconv-lite"
                           "/-/iconv-lite-" version ".tgz"))
       (sha256
        (base32 "0h9rismiyic8f7hmy4g7gsjg86bqygi5y1q7kr1s0c726dvrny20"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (inputs (list (existing-node 'node-safer-buffer)))
    (home-page "https://github.com/pillarjs/iconv-lite")
    (synopsis "Convert character encodings in pure javascript")
    (description "Convert character encodings in pure javascript.")
    (license license:expat)))

(define node-opentelemetry-semantic-conventions-1.44.0
  (package
    (name "node-opentelemetry-semantic-conventions")
    (version "1.44.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@opentelemetry/semantic-conventions"
             "/-/semantic-conventions-" version ".tgz"))
       (sha256
        (base32 "05k58sx5vrfm2lwgypiclhcnqq958b7jz126c5cdj8kccbfxi4a6"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (add-after 'patch-dependencies 'delete-dev-dependencies
            (lambda _
              (modify-json "package.json"
                           (delete-dev-dependencies)))))))
    (home-page
     (string-append "https://github.com/open-telemetry/opentelemetry-js/tree/main/"
                    "semantic-conventions"))
    (synopsis "OpenTelemetry semantic conventions")
    (description "@code{OpenTelemetry} semantic conventions.")
    (license license:asl2.0)))

;; Native platform distributions are pinned independently of the JavaScript
;; wrappers.  Nothing is downloaded by npm or by a runtime loader.
(define (openclaw-architecture)
  (cond ((string=? "x86_64-linux" (%current-system)) "x64")
        ((string=? "aarch64-linux" (%current-system)) "arm64")
        (else (error "Unsupported OpenClaw native platform" (%current-system)))))

(define* (openclaw-platform-package stem version x64-hash arm64-hash
                                    #:key (suffix "-gnu")
                                    (extra-libraries '())
                                    (license license:expat))
    (package
      (name (string-append "node-" (string-replace-substring
                                    (string-delete #\@ stem) "/" "-")
                           "native"))
      (version version)
      (source
       (let* ((arch (openclaw-architecture))
              (module (string-append stem "linux-" arch suffix))
              (leaf (last (string-split module #\/))))
         (origin
                (method url-fetch)
                (uri (string-append "https://registry.npmjs.org/" module
                                    "/-/" leaf "-" version ".tgz"))
                (sha256 (base32 (if (string=? arch "x64") x64-hash arm64-hash))))))
      (build-system copy-build-system)
      (arguments
       (let ((module (string-append stem "linux-" (openclaw-architecture) suffix)))
        (list
        #:install-plan #~'(("." #$(string-append "lib/node_modules/" module)))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'install 'patch-native-libraries
              (lambda* (#:key inputs outputs #:allow-other-keys)
                (for-each
                 (lambda (file)
                   (invoke "patchelf" "--set-rpath"
                           (string-append "$ORIGIN:"
                                          (assoc-ref inputs "glibc") "/lib:"
                                          (assoc-ref inputs "gcc") "/lib"
                                          #$@(map (lambda (library)
                                                    #~(string-append
                                                       ":"
                                                       (assoc-ref
                                                        inputs
                                                        #$(package-name library))
                                                       "/lib"))
                                                  extra-libraries))
                           file))
                 (find-files (assoc-ref outputs "out") "\\.(node|so)$"))))))))
      (native-inputs (list patchelf))
      (inputs (append (list glibc `(,gcc "lib")) extra-libraries))
      (supported-systems '("x86_64-linux" "aarch64-linux"))
      (home-page "https://github.com/openclaw/openclaw")
      (synopsis "Native Linux binding for an OpenClaw dependency")
      (description "Pinned native Linux distribution used by OpenClaw.")
      (license license)))

(define-syntax-rule (with-openclaw-native base native extra ...)
  ;; Select the binary inside the thunked inputs field, after Guix has bound
  ;; %current-system for the requested architecture.
  (with-openclaw-native-input base (lambda () native) extra ...))

(define (openclaw-binary-arguments base)
     (substitute-keyword-arguments (package-arguments base)
       ((#:phases phases)
        #~(modify-phases #$phases
            (delete 'configure)
            (delete 'repack)
            (replace 'install
              (lambda* (#:key inputs outputs #:allow-other-keys)
                (use-modules (json))
                (let* ((metadata (call-with-input-file "package.json" json->scm))
                       (lib (string-append (assoc-ref outputs "out")
                                           "/lib/node_modules/"
                                           (assoc-ref metadata "name"))))
                  (mkdir-p lib)
                  (copy-recursively "." lib)
                  (apply invoke "node"
                         #$(local-file "aux-files/openclaw/install-dependencies.mjs")
                         lib (map cdr inputs)))))))))

(define* (with-openclaw-native-input base native #:optional (extra-inputs '()))
  (package
    (inherit base)
    (arguments (openclaw-binary-arguments base))
    (inputs (append (package-inputs base)
                    (map (lambda (input) (list (package-name input) input))
                         (cons (native) extra-inputs))))))

;; npm's bundled distribution must not be repacked by the build-time npm.
(set! node-npm-12.2.1
  (let ((base node-npm-12.2.1))
    (package
      (inherit base)
      (arguments (openclaw-binary-arguments base)))))

(set! node-lydell-node-pty-1.2.0-beta.18
  (with-openclaw-native node-lydell-node-pty-1.2.0-beta.18
    (openclaw-platform-package "@lydell/node-pty-" "1.2.0-beta.18"
      "0yws6pi2q8jddrz2wsqn7lmyp2kn8pqpf5cid5ayz61gk3az8k0r"
      "0xh62h11mbqbbm2vswb6np4pg9lyjf7p58bm0rq6n6nfrn398291" #:suffix "")))

(set! node-openclaw-fs-safe-0.27.1
  (with-openclaw-native node-openclaw-fs-safe-0.27.1
    (openclaw-platform-package "@openclaw/fs-safe-" "0.27.1"
      "14zsn8p21v782hgvcfvfw1z0qzq3l12f8giksw8sg47gyr39pdmr"
      "0gg643hdb1pcxq2drn2i3pk2cp27mxc54qv6q3m3xjqh7i2pvj47")
    (list node-jszip-3.10.2)))

(set! node-openclaw-proc-safe-0.4.2
  (with-openclaw-native node-openclaw-proc-safe-0.4.2
    (openclaw-platform-package "@openclaw/proc-safe-" "0.4.2"
      "123ikbhnnvx74pdrh22xgfimj1sxddjihqa5pmqx4w2hd6prjzdz"
      "0bjv3ysa8idrwqm265qks6kji5mhx8w7mcv5p0f31klw0g28q40y")))

(set! node-resvg-resvg-js-2.6.2
  (with-openclaw-native node-resvg-resvg-js-2.6.2
    (openclaw-platform-package "@resvg/resvg-js-" "2.6.2"
      "0sprpb6hxfrak6r3324p95npkxlz4mjlxbf645wg5j5h38823lpa"
      "0m00md1xla170fhlzxk1gbyw5dx2iz9jxqwg7vm79sn3mcbn0rjg" #:license license:mpl2.0)))

(set! node-ubjs-node-0.31.0-3
  (with-openclaw-native node-ubjs-node-0.31.0-3
    (openclaw-platform-package "@ubjs/node-" "0.31.0-3"
      "02hphcviy8ncrhdrchfjc8m3jm16bhaw6yp7sgyswgvbgj1mvq08"
      "0lkap52nhcgxfr5xy600bgs86y6yq2qnymq31ik4yj16ppncii1i" #:license license:mpl2.0)))

(set! node-trycua-cua-driver-0.37.0
  (with-openclaw-native node-trycua-cua-driver-0.37.0
    (openclaw-platform-package "@trycua/cua-driver-" "0.37.0"
      "12vzx1m4ryczrvkrpqryd0s7m1wav8qdsv72nfd04921zzdwl7i3"
      "1cb43h48jdjhwrq1yh2vv2k36mckl0saqwacg2s6s60qwcxw7qqc"
      #:extra-libraries (list libx11 libxi libxkbcommon))))

(set! node-esbuild-0.28.2
  (with-openclaw-native node-esbuild-0.28.2
    (openclaw-platform-package "@esbuild/" "0.28.2"
      "1xl88jw4szr62xmxcqfyd0bwq4v1falwrma7fvmgkc5a6cibnwwm"
      "15hmjgnaf0k4y1qai4v0x1kr5gl7a46w3c92xz8xpx9y3njbyvd9" #:suffix "")))

(define node-sqlite-vec-0.1.9
  (with-openclaw-native
    (package
      (name "node-sqlite-vec")
      (version "0.1.9")
      (source (origin
                (method url-fetch)
                (uri "https://registry.npmjs.org/sqlite-vec/-/sqlite-vec-0.1.9.tgz")
                (sha256 (base32 "0yrhcy5my1gq0pcmb5rgmxq86ir1xzc0fyvb32h2abdab4hqpblr"))))
      (build-system node-build-system)
      (arguments
       (list
        #:tests? #f
        #:phases
        #~(modify-phases %standard-phases
            (delete 'build))))
      (home-page "https://github.com/asg017/sqlite-vec")
      (synopsis "Vector search extension for SQLite")
      (description "SQLite vector search extension and its Node.js loader.")
      (license (list license:expat license:asl2.0)))
    (openclaw-platform-package "sqlite-vec-" "0.1.9"
      "0219vav97mgsn6kk2qy4i2i6nbyg79d2ix554b8r1riw5dk36p6p"
      "14nqmkp4ypwscnv5p3rvcw1gnxl0vl3j6kpchm806swhq0m3x84n" #:suffix "")))

;; PostgreSQL's optional libpq peer is not needed by the JavaScript client.
(set! node-pg-8.23.1
  (let ((base node-pg-8.23.1))
   (package
    (inherit base)
    (arguments
     (substitute-keyword-arguments (package-arguments base)
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-after 'patch-dependencies 'omit-optional-libpq
              (lambda _
                (modify-json (delete-dependencies '("pg-native"))))))))))))

(define (without-openclaw-peers base peers)
  (package
    (inherit base)
    (arguments
     (substitute-keyword-arguments (package-arguments base)
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-after 'patch-dependencies 'omit-unused-peers
              (lambda _
                (modify-json (delete-dependencies '#$peers))))))))))

;; pg supplies its Client to pg-pool; depending back on pg would form a cycle.
(set! node-pg-pool-3.14.0
  (without-openclaw-peers node-pg-pool-3.14.0 '("pg")))
(set! node-ws-8.22.0
  (without-openclaw-peers node-ws-8.22.0 '("bufferutil" "utf-8-validate")))
(set! node-ws-8.23.1
  (without-openclaw-peers node-ws-8.23.1 '("bufferutil" "utf-8-validate")))
(set! node-proxy-agent-negotiate-1.1.0
  (without-openclaw-peers node-proxy-agent-negotiate-1.1.0 '("kerberos")))

;; This tarball is already built; its maintainer-only pnpm bootstrap must not
;; cause npm to attempt a package-manager download during installation.
(set! node-obug-3.0.0
  (let ((base node-obug-3.0.0))
    (package
      (inherit base)
      (arguments
       (substitute-keyword-arguments (package-arguments base)
         ((#:phases phases)
          #~(modify-phases #$phases
              (add-after 'unpack 'omit-developer-package-manager
                (lambda _
                  (modify-json "package.json"
                               (delete-json-fields '("devEngines")
                                                   #:strict? #f)))))))))))

;; Pi TUI carries foreign prebuilds in its main tarball.  Its small Linux
;; clipboard addon can instead be compiled from the included C sources.
(set! node-earendil-works-pi-tui-1.4.0
  (let ((base node-earendil-works-pi-tui-1.4.0))
    (package
      (inherit base)
      (arguments
       (substitute-keyword-arguments (package-arguments base)
         ((#:phases phases)
          #~(modify-phases #$phases
              (add-after 'unpack 'remove-platform-prebuilds
                (lambda _
                  (for-each delete-file-recursively
                            '("native/darwin/prebuilds" "native/win32/prebuilds"
                              "native/linux/prebuilds"))))
              (add-before 'repack 'build-linux-clipboard-addon
                (lambda _
                  (setenv "CC" "gcc")
                  (invoke "bash" "native/linux/build.sh")))))))
      (inputs (append (package-inputs base) (list (list "libxcb" libxcb)))))))


(define-public node-openclaw
  (package
    (name "node-openclaw")
    (version "2026.11.11")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://registry.npmjs.org/openclaw/-/openclaw-"
                           version ".tgz"))
       (sha256
        (base32 "18fic63l2zdz5m5q1k6panyl5291h2q9zm5gncrg7ck9fvdzdrkw"))))
    (build-system node-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (delete 'configure)
          (delete 'repack)
          (delete 'link-bins)
          (add-after 'set-home 'complete-package-lifecycle
            (lambda _
              (invoke "node" "scripts/preinstall-package-manager-warning.mjs")
              (invoke "node"
                      #$(local-file
                         "aux-files/openclaw/complete-package-lifecycle.mjs")
                      ".")))
          (add-after 'complete-package-lifecycle 'patch-guix-runtime
            (lambda _
              (invoke "node"
                      #$(local-file
                         "aux-files/openclaw/patch-guix-runtime.mjs") "."
                      #$(local-file "aux-files/openclaw/shepherd-service.mjs"))
              (invoke "node"
                      #$(local-file
                         "aux-files/openclaw/patch-guix-host-tools.mjs")
                      "."
                      #$(file-append bash-minimal "/bin/sh")
                      #$(file-append coreutils "/bin")
                      #$(file-append sed "/bin/sed"))
              (invoke "node"
                      #$(local-file
                         "aux-files/openclaw/patch-guix-hook-assets.mjs") ".")
              (delete-file-recursively "node_modules")))
          (replace 'install
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (lib (string-append out "/lib/node_modules/openclaw")))
                (mkdir-p lib)
                (copy-recursively "." lib)
                (apply invoke "node"
                       #$(local-file
                          "aux-files/openclaw/install-dependencies.mjs") lib
                       (map cdr inputs))
                (mkdir-p (string-append out "/bin"))
                (chmod (string-append lib "/openclaw.mjs") #o555)
                (symlink (string-append lib "/openclaw.mjs")
                         (string-append out "/bin/openclaw"))))))))
    (inputs (list node-opentelemetry-semantic-conventions-1.44.0
                  (existing-node 'node-grammyjs-transformer-throttler-1.2.1)
                  node-modelcontextprotocol-server-2.4.0
                  node-modelcontextprotocol-client-2.4.0
                  (existing-node 'node-silvia-odwyer-photon-node-0.3.4)
                  node-modelcontextprotocol-node-2.1.2
                  node-modelcontextprotocol-core-2.4.0
                  node-modelcontextprotocol-sdk-1.32.2
                  node-agentclientprotocol-sdk-2.1.0
                  node-earendil-works-pi-tui-1.4.0
                  (existing-node 'node-mozilla-readability-0.6.0)
                  node-import-meta-resolve-4.2.0
                  node-chrome-devtools-mcp-1.12.0
                  node-openclaw-proxyline-0.4.1
                  node-openclaw-proc-safe-0.4.2
                  (existing-node 'node-zod-to-json-schema-3.25.2)
                  node-trycua-cua-driver-0.37.0
                  node-openclaw-fs-safe-0.27.1
                  node-anthropic-ai-sdk-0.137.0
                  node-lydell-node-pty-1.2.0-beta.18
                  node-homebridge-ciao-1.3.12
                  node-babel-generator-8.0.10
                  node-web-tree-sitter-0.27.1
                  node-playwright-core-1.64.1
                  node-hosted-git-info-10.1.1
                  node-resvg-resvg-js-2.6.2
                  node-babel-traverse-8.0.10
                  node-proxy-from-env-2.1.0
                  node-clack-prompts-1.8.1
                  node-node-edge-tts-1.2.12
                  node-google-genai-2.32.0
                  node-babel-parser-8.0.10
                  (existing-node 'node-partial-json-0.1.7)
                  node-openclaw-ai-2026.11.11
                  node-htmlparser2-12.0.0
                  node-clack-core-1.5.1
                  node-rastermill-0.4.1
                  node-iconv-lite-0.7.3
                  node-minimatch-10.2.6
                  node-file-type-22.3.0
                  node-commander-15.0.0
                  node-types-pg-8.23.1
                  (existing-node 'node-web-push-3.6.7)
                  node-linkedom-0.18.14
                  node-fast-uri-4.2.3
                  node-entities-9.0.0
                  node-typebox-1.4.3
                  node-p-limit-7.3.3
                  node-express-5.3.0
                  node-esbuild-0.28.2
                  node-clawpdf-0.3.2
                  node-undici-8.12.3
                  node-semver-7.8.5
                  (existing-node 'node-qrcode-1.5.4)
                  node-parse5-8.0.1
                  node-openai-7.47.0
                  node-kysely-0.29.7
                  node-ignore-7.0.14
                  node-grammy-1.46.0
                  node-dotenv-18.0.9
                  (existing-node 'node-croner-10.0.1)
                  node-tslog-5.4.0
                  node-p-map-7.1.1
                  node-jszip-3.10.2
                  (existing-node 'node-json5-2.2.3)
                  node-execa-10.2.1
                  node-chalk-6.0.1
                  node-acorn-8.19.0
                  node-yaml-2.9.1
                  (existing-node 'node-jiti-2.7.0)
                  node-diff-9.0.0
                  node-zod-4.6.7
                  node-tar-7.5.22
                  node-npm-12.2.1
                  node-ws-8.22.0
                  node-pg-8.23.1
                  node-sqlite-vec-0.1.9
                  bash-minimal
                  coreutils
                  sed))
    (supported-systems '("x86_64-linux" "aarch64-linux"))
    (home-page "https://github.com/openclaw/openclaw")
    (synopsis
     "Multi-channel AI gateway with extensible messaging integrations")
    (description
     "Multi-channel AI gateway with extensible messaging integrations.")
    (license license:expat)))
