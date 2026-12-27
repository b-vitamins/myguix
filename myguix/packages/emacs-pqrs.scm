(define-module (myguix packages emacs-pqrs)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (guix build-system cargo)
  #:use-module (guix packages)
  #:use-module (guix download)
  #:use-module (gnu packages emacs-build)
  #:use-module ((gnu packages emacs-xyz)
                #:hide (emacs-sly emacs-sly-asdf emacs-sly-quicklisp))
  #:use-module ((gnu packages emacs-xyz)
                #:select (emacs-sly emacs-sly-asdf emacs-sly-quicklisp)
                #:prefix upstream:)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages sqlite)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (guix git-download)
  #:use-module (guix build-system emacs)
  #:use-module (myguix packages rust-crates-pqrs))

(define-public emacs-mjolnir-mode
  (package
    (name "emacs-mjolnir-mode")
    (version "0.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/mjolnir")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1z9pki1x626afdcw5rq4vbzmskaqgqc6j1jd088b851q5dzc27i4"))))
    (arguments
     (list
      #:lisp-directory "lisp"
      #:test-command #~(list "make" "-C" ".." "check")))
    (build-system emacs-build-system)
    (home-page "https://github.com/b-vitamins/mjolnir")
    (synopsis
     "Whosoever holds this hammer, if he be worthy, shall possess the power of Thor.")
    (description
     "When wielding Mjölnir, nothing shall come in the way of your buffers as
they thunder through your windows.  Instead of moving over to the window
holding the buffer worthy of your attention, summon it into the window you're
already in.  However, you deem not all buffers as worthy - let be them smitten
under the might of Mjölnir - and they shall stay their ground.")
    (license license:gpl3+)))

(define-public emacs-org-fast-latex-preview
  (package
    (name "emacs-org-fast-latex-preview")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/org-fast-latex-preview")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "069v8vacp06k8iybma0gr1wykl3s1rhcv1prx5irpdjacfn640wg"))))
    (build-system emacs-build-system)
    (arguments
     (list
      #:lisp-directory "lisp"
      #:tests? #f))                    ;Tests require TeX, dvisvgm, and Python.
    (home-page "https://github.com/b-vitamins/org-fast-latex-preview")
    (synopsis "Fast asynchronous LaTeX previews for Org buffers")
    (description
     "org-fast-latex-preview provides batched asynchronous LaTeX previews for
Org buffers.  It renders SVG previews via dvisvgm, stores them in a persistent
cache, refreshes edited fragments after an idle delay, and reuses native Org
preview configuration by default.")
    (license license:gpl3+)))

(define-public emacs-nerd-icons-corfu
  (package
    (name "emacs-nerd-icons-corfu")
    (version "0.4.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/LuigiPiucco/nerd-icons-corfu")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mls7hz1c2f68lzj4g38plgxyndr3km8lpzyi91ssg4j61zmrbgm"))))
    (inputs (list emacs-nerd-icons))
    (build-system emacs-build-system)
    (home-page "https://github.com/LuigiPiucco/nerd-icons-corfu")
    (synopsis "Nerd Fonts integration with Emacs Corfu completion framework")
    (description
     "Adds Nerd Font icons to the Corfu completion framework in Emacs,
enhancing the visual experience by decorating completions with contextually
relevant icons.")
    (license license:gpl3+)))

(define-public emacs-flycheck-inline
  (package
    (name "emacs-flycheck-inline")
    (version "8e00b4c")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/flycheck/flycheck-inline")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1s505lk5rdc3p40w5g4cpzviaksclvfdisl457gpwjpjv0m7fwd4"))))
    (build-system emacs-build-system)
    (inputs (list emacs-flycheck))
    (home-page "https://github.com/flycheck/flycheck-inline")
    (synopsis "Flycheck errors using overlays.")
    (description
     "An extension for Flycheck.  It implements a minor-mode for displaying
errors from Flycheck right below their reporting location, using overlays.")
    (license license:gpl3+)))

(define-public emacs-lsp-jedi
  (package
    (name "emacs-lsp-jedi")
    (version "1.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/fredcamps/lsp-jedi")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kax988drrzsx103v71bz4vczh4bg0n80arrzm4r6sgrk01219j0"))))
    (build-system emacs-build-system)
    (inputs (list emacs-lsp-mode))
    (home-page "https://github.com/fredcamps/lsp-jedi")
    (synopsis
     "A Emacs client for Python Jedi Language Server (LSP client plugin for
lsp-mode Emacs extension).")
    (description
     "A Emacs client for Python Jedi Language Server.  Supported features:
@itemize
@item Renaming/Refactoring
@item Auto-completion
@item Definitions
@item References
@item Document Highlight
@item Document Symbols
@item Hover Request
@item Publish Diagnostics
@item Signature Help
@item Symbols
@end itemize")
    (license license:gpl3+)))

(define-public emacs-lsp-haskell
  (package
    (name "emacs-lsp-haskell")
    (version "47a1878")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/emacs-lsp/lsp-haskell")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13b4ikn392dm0d1f4i3lzb0gibljww2npvsbyxdkrn58gf1q4qfy"))))
    (build-system emacs-build-system)
    (inputs (list emacs-lsp-mode emacs-haskell-mode))
    (home-page "https://github.com/emacs-lsp/lsp-haskell")
    (synopsis "A Emacs client for @code{haskell-language-server}.")
    (description
     "An Emacs Lisp library for interacting with a Haskell language server
such as @code{haskell-language-server} using Microsoft's Language Server
Protocol.  The library acts as a client for @code{lsp-mode}.")
    (license license:gpl3+)))

(define-public emacs-arxiv-mode
  (package
    (name "emacs-arxiv-mode")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/fizban007/arxiv-mode")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dbsi5343zw7dn6qq8226iamb12nma8k9lqbvd9qlhq8k62pswas"))))
    (build-system emacs-build-system)
    (inputs (list emacs-hydra))
    (home-page "https://github.com/fizban007/arxiv-mode")
    (synopsis
     "arxiv-mode is an Emacs major mode for viewing updates on arXiv.org.")
    (description
     "@code{arxiv-mode} provides many functions for accessing arXiv.org.  To
browse the daily new submissions list in a category, run
@code{M-x arxiv-read-new}.  To browse the recent (weekly) submissions, run
@code{M-x arxiv-read-recent}.  Use @code{M-x arxiv-read-author} to search for
specific author(s).  Use @code{M-x arxiv-search} to perform a simple search on
the arXiv database.

For more complicated searches, use @code{M-x arxiv-complex-search}.  This
command allows user to dynamically refine and modify search conditions.  You
can also use @code{r} to refine search condition in the abstract list obtained
from a search.

In the article list, use @code{n} and @code{p} to navigate the article list.
Press @code{SPC} to toggle visibility of the abstract window.  Press
@code{RET} to open the entry in a web browser.  Press @code{d} to download the
pdf.  Press @code{b} to export the bibtex entry of current paper to your
specified .bib file.  Press B to export the bibtex entry to a new buffer.
Press @code{e} to download pdf and add a bibtex entry with a link to the
actual pdf file.

All available commands are listed in a hydra help menu accessible by pressing
@code{?} whenever you are in the article list.")
    (license license:gpl3+)))

(define-public emacs-org-roam-ui
  (package
    (name "emacs-org-roam-ui")
    (version "5ac7496")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/org-roam/org-roam-ui")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yic5rgp4f1rmi979if79kva7wn3rqnky423mqgf7sdw310h8akl"))))
    (build-system emacs-build-system)
    (inputs (list emacs-org-roam emacs-simple-httpd emacs-websocket))
    (home-page "https://github.com/org-roam/org-roam-ui")
    (synopsis
     "A graphical frontend for your @url{https://github.com/org-roam/org-roam,
org-roam} Zettelkasten.")
    (description
     "Org-Roam-UI is a frontend for exploring and interacting with your
@url{https://github.com/org-roam/org-roam, org-roam} notes.  It is meant to be
a successor of
@url{https://github.com/org-roam/org-roam-server, org-roam-server} that
extends functionality of org-roam with a Web app that runs side-by-side with
Emacs.")
    (license license:gpl3+)))

(define-public emacs-latex-snippets
  (package
    (name "emacs-latex-snippets")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/latex-snippets")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0i7g8gw1yikgm5j1zwz67z1612kxsbh8cknvxg63p6ljyjbkqq62"))))
    (build-system emacs-build-system)
    (arguments
     `(#:phases (modify-phases %standard-phases
                  (add-after 'install 'install-snippets
                    (lambda* (#:key outputs #:allow-other-keys)
                      ;; Define the destination directory for the snippets
                      (let ((snippet-dir (string-append (assoc-ref outputs
                                                                   "out")
                                          "/share/emacs/site-lisp/latex-snippets-"
                                          ,version "/org-mode")))
                        ;; Create the directory
                        (mkdir-p snippet-dir)
                        ;; Copy the org-mode directory from the source to the destination
                        (copy-recursively "org-mode" snippet-dir) #t))))))
    (inputs (list emacs-yasnippet))
    (home-page "https://github.com/b-vitamins/latex-snippets")
    (synopsis "LaTeX YASnippet collection")
    (description
     "LaTeX YASnippet collection (not only) following the 'Short Math Guide
for LaTeX' by Michael Downes and Barbara Beeton.")
    (license license:gpl3+)))


(define-public emacs-sly
  (hidden-package
   (package
     (inherit upstream:emacs-sly)
     (arguments
      (substitute-keyword-arguments (package-arguments upstream:emacs-sly)
        ;; Both suites compile Slynk into the same HOME/.sly/fasl cache.
        ((#:parallel-tests? _ #t) #f))))))

(define-public emacs-sly-asdf
  (hidden-package
   (package
     (inherit upstream:emacs-sly-asdf)
     (propagated-inputs
      (modify-inputs (package-propagated-inputs upstream:emacs-sly-asdf)
        (replace "emacs-sly" emacs-sly))))))

(define-public emacs-sly-quicklisp
  (hidden-package
   (package
     (inherit upstream:emacs-sly-quicklisp)
     (propagated-inputs
      (modify-inputs (package-propagated-inputs upstream:emacs-sly-quicklisp)
        (replace "emacs-sly" emacs-sly))))))

(define-public emacs-sly-repl-ansi-color
  (package
    (name "emacs-sly-repl-ansi-color")
    (version "20171020")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/PuercoPop/sly-repl-ansi-color")
             (commit "b9cd52d1cf927bf7e08582d46ab0bcf1d4fb5048")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fgcn6bwgz8yyjza07kfi86siargvpq4kp4j20hs6b67ckxjxx0x"))))
    (build-system emacs-build-system)
    (propagated-inputs (list emacs-sly))
    (home-page "https://github.com/PuercoPop/sly-repl-ansi-color")
    (synopsis "ANSI color support for SLY REPL")
    (description
     "This package adds ANSI color support to the SLY REPL, making output from
Common Lisp programs that use ANSI escape sequences display with proper
colors.")
    (license license:gpl3+)))

(define-public emacs-python-test
  (package
    (name "emacs-python-test")
    (version "20181018")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/emacs-pe/python-test.el")
             (commit "f899975b133539e19ba822e4b0bfd1a28572967e")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ww0qf9hsd8j31dc0p3fmsiqsir3mqbd4pwv4i29qidmbgrk3cv0"))))
    (build-system emacs-build-system)
    (arguments
     '(#:tests? #f)) ;Tests require 'cask' which isn't packaged
    (home-page "https://github.com/emacs-pe/python-test.el")
    (synopsis "Python testing integration for Emacs")
    (description
     "This package provides a unified interface for running Python tests using
various testing frameworks including pytest, unittest, and nose from within
Emacs.")
    (license license:gpl3+)))

(define-public emacs-pytest
  (package
    (name "emacs-pytest")
    (version "20230810")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ionrock/pytest-el")
             (commit "8692f965bf4ddf3d755cf1fbf77a7a768e22460e")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13s3zqxjlas4rq70gxgl8nrhasrx8j8ml9xls7lgghk12ppiqil9"))))
    (build-system emacs-build-system)
    (propagated-inputs (list emacs-s))
    (home-page "https://github.com/ionrock/pytest-el")
    (synopsis "Run pytest from Emacs")
    (description
     "This package provides a convenient interface for running pytest tests
from within Emacs, with support for running specific tests, test modules, and
viewing test output.")
    (license license:gpl3+)))

(define-public emacs-pyenv-mode
  (package
    (name "emacs-pyenv-mode")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pythonic-emacs/pyenv-mode")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1y3q1k195wp2kgp00a1y34i20zm80wdv2kxigh6gbn2r6qzkqrar"))))
    (build-system emacs-build-system)
    (propagated-inputs (list emacs-pythonic))
    (home-page "https://github.com/pythonic-emacs/pyenv-mode")
    (synopsis "Integrate pyenv with python-mode")
    (description
     "This package provides integration between pyenv and Emacs, allowing you
to automatically activate pyenv python versions and virtualenvs within Emacs.")
    (license license:gpl3+)))

(define-public emacs-pomidor
  (package
    (name "emacs-pomidor")
    (version "0.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/TatriX/pomidor")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qsgx1vh0xsk1wwpyx8lpnpa4879bzf0gil28v94sncbri2c6f7w"))))
    (build-system emacs-build-system)
    (propagated-inputs (list emacs-alert emacs-dash))
    (home-page "https://github.com/TatriX/pomidor")
    (synopsis "Pomodoro technique timer for Emacs")
    (description
     "Pomidor is a simple and cool Pomodoro technique timer for Emacs.  It
provides a clean interface for managing work sessions and breaks using the
Pomodoro technique.")
    (license license:gpl3+)))

(define-public emacs-poetry
  (package
    (name "emacs-poetry")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/cybniv/poetry.el")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1b473vpj5ac9pgkcgqgjqska5g6gr81djvixphb9r58334wyr9d2"))))
    (build-system emacs-build-system)
    (arguments
     `(#:phases (modify-phases %standard-phases
                  (add-after 'unpack 'update-transient-api
                    (lambda _
                      ;; Update to new transient API
                      (substitute* "poetry.el"
                        (("define-transient-command")
                         "transient-define-prefix")
                        (("define-infix-argument")
                         "transient-define-infix")) #t)))))
    (propagated-inputs (list emacs-transient emacs-pyvenv emacs-xterm-color))
    (home-page "https://github.com/cybniv/poetry.el")
    (synopsis "Python Poetry integration for Emacs")
    (description
     "This package provides integration with Python Poetry, allowing you to
manage Poetry projects, virtual environments, and dependencies from within
Emacs.")
    (license license:gpl3+)))

(define-public emacs-markdown-toc
  (package
    (name "emacs-markdown-toc")
    (version "0.1.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ardumont/markdown-toc")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1l49hi4nwralx5kg4aqjj2b592y71ba4i91vmlzk5rrcjmdnc6b0"))))
    (build-system emacs-build-system)
    (arguments
     '(#:tests? #f)) ;No 'check' target in Makefile
    (propagated-inputs (list emacs-markdown-mode emacs-dash emacs-s))
    (home-page "https://github.com/ardumont/markdown-toc")
    (synopsis "Generate and update table of contents for Markdown files")
    (description
     "This package provides functionality to generate and update a table of
contents for Markdown files within Emacs, making it easy to navigate large
documents.")
    (license license:gpl3+)))

(define-public emacs-justify-kp
  (package
    (name "emacs-justify-kp")
    (version "2024.01")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Fuco1/justify-kp")
             (commit "33a186e297c0359547820088669486afd7b5fddb")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14k75m10lxfknij5np5s4hhl9d7qbmkdcqkq145hkhgp81qgld73"))))
    (build-system emacs-build-system)
    (propagated-inputs (list emacs-dash emacs-s))
    (home-page "https://github.com/Fuco1/justify-kp")
    (synopsis "Text justification using Knuth & Plass algorithm")
    (description
     "This package provides text justification using the Knuth & Plass line
breaking algorithm, which produces better-looking justified text than the
standard Emacs fill commands.")
    (license license:gpl3+)))

(define-public emacs-info+
  (package
    (name "emacs-info+")
    (version "7580")
    (source
     (origin
       (method url-fetch)
       (uri "https://www.emacswiki.org/emacs/download/info+.el")
       (file-name "info+.el") ;Changed to match the expected name
       (sha256
        (base32 "1gnzsxdcc0rzrpb9fs62pzl5ygdfqx11bzjzcfrjswffi0b1fif7"))))
    (build-system emacs-build-system)
    (arguments
     `(#:phases (modify-phases %standard-phases
                  (add-after 'unpack 'fix-self-require
                    (lambda _
                      ;; Remove self-require that causes circular dependency
                      (substitute* "info+.el"
                        (("\\(require 'info\\+\\)")
                         "")) #t)))))
    (home-page "https://www.emacswiki.org/emacs/InfoPlus")
    (synopsis "Extensions to Emacs' Info mode")
    (description
     "Info+ extends the standard Emacs Info mode with many additional features
including better navigation, enhanced display, and additional commands for
working with Info documentation.")
    (license license:gpl3+)))

(define-public emacs-flyspell-correct-ivy
  (package
    (name "emacs-flyspell-correct-ivy")
    (version "0.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/d12frosted/flyspell-correct")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1m5da6r82hk0c2x3lw03qnkk79sx67875afw0ybblj3cmfk6szd1"))))
    (build-system emacs-build-system)
    (arguments
     '(#:include '("flyspell-correct-ivy.el" "flyspell-correct.el")))
    (propagated-inputs (list emacs-flyspell-correct emacs-ivy))
    (home-page "https://github.com/d12frosted/flyspell-correct")
    (synopsis "Ivy interface for flyspell-correct")
    (description
     "This package provides an Ivy interface for flyspell-correct, allowing
you to correct spelling errors using Ivy's completion interface.")
    (license license:gpl3+)))

(define-public emacs-embark-consult
  (package
    (name "emacs-embark-consult")
    (version "1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/oantolin/embark")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1361jvwr3wjbpmq6dfkrhhhv9vrmqpkp1j18syp311g6h8hzi3hg"))))
    (build-system emacs-build-system)
    (arguments
     '(#:include '("embark-consult.el")))
    (propagated-inputs (list emacs-embark emacs-consult))
    (home-page "https://github.com/oantolin/embark")
    (synopsis "Consult integration for Embark")
    (description
     "This package provides integration between Embark and Consult, including
exporters for Consult async search commands and support for Consult preview
with Embark collect buffers.")
    (license license:gpl3+)))

(define-public emacs-citar-embark
  (package
    (name "emacs-citar-embark")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/emacs-citar/citar")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07q94iplkx29lggrs5xfzj42rxfcn2cnbr90jgifk29jshcz30pv"))))
    (build-system emacs-build-system)
    (arguments
     '(#:tests? #f ;No 'check' target in Makefile
       #:include '("citar-embark.el")))
    (propagated-inputs (list emacs-citar emacs-embark))
    (home-page "https://github.com/emacs-citar/citar")
    (synopsis "Embark integration for Citar")
    (description
     "This package provides Embark actions for Citar, enabling contextual
actions on citations and bibliography entries through Embark's interface.")
    (license license:gpl3+)))

(define-public emacs-chronos
  (package
    (name "emacs-chronos")
    (version "20150602")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dxknight/chronos")
             (commit "b360d9dae57aa553cf2a14ffa0756a51ad71de09")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mqdz3rvx0jm80fgzw3s3lqn448kqrlrifdwcg36cqq4qmkpalq4"))))
    (build-system emacs-build-system)
    (home-page "https://github.com/dxknight/chronos")
    (synopsis "Multiple simultaneous countdown/countup timers for Emacs")
    (description
     "Chronos provides multiple simultaneous countdown/countup timers, with an
easy-to-use interface and notifications.  It's useful for time management,
pomodoro technique, or any timing needs.")
    (license license:gpl3+)))

(define-public emacs-auctex-latexmk
  (package
    (name "emacs-auctex-latexmk")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tom-tan/auctex-latexmk")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0slihygr74vyijnyzssckapscxmdd7zlgrs0wvmpw9hnjzwwzzql"))))
    (build-system emacs-build-system)
    (arguments
     '(#:phases (modify-phases %standard-phases
                  (add-after 'unpack 'patch-tex-buf-require
                    (lambda _
                      ;; In newer AUCTeX versions, tex-buf was merged into tex
                      (substitute* "auctex-latexmk.el"
                        (("\\(require 'tex-buf\\)")
                         "(require 'tex)")) #t))
                  (add-before 'build 'set-home
                    (lambda _
                      ;; Set HOME to a writable directory for the build phase
                      (setenv "HOME"
                              (getcwd)) #t)))))
    (propagated-inputs (list emacs-auctex))
    (home-page "https://github.com/tom-tan/auctex-latexmk")
    (synopsis "Add LatexMk support to AUCTeX")
    (description
     "This package adds LatexMk support to AUCTeX. LatexMk is a perl script
that runs LaTeX the correct number of times to resolve cross references, etc.
It can also run bibtex, makeindex, and other tools automatically.")
    (license license:gpl3+)))

(define-public emacs-python-pytest
  (package
    (name "emacs-python-pytest")
    (version "3.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/wbolster/emacs-python-pytest")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ahpzay6gbxrcin4ldcp1sm17fcvg94n729haj3zgcalsmhjlx90"))))
    (build-system emacs-build-system)
    (propagated-inputs (list emacs-dash emacs-transient emacs-s))
    (home-page "https://github.com/wbolster/emacs-python-pytest")
    (synopsis "Run pytest inside Emacs")
    (description
     "This package provides a simple interface for running pytest tests from
within Emacs.  It offers:
@itemize
@item Run pytest on the entire test suite, a single test file, or a single test
@item Jump to the first error
@item Integrated with Emacs' compilation mode for error navigation
@item Customizable pytest flags and options
@item Support for running tests at point
@item Integration with project.el and projectile for finding project roots
@end itemize")
    (license license:bsd-3)))

(define-public emacs-eslint-fix
  (let ((commit "636bf8d8797bdd58f1b543c9d3f4910e3ce879ab"))
    (package
      (name "emacs-eslint-fix")
      (version "1.0")
      (home-page "https://github.com/codesuki/eslint-fix")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url home-page)
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "02hjm685fl4f33s5fi8nc088wwfzhyy6abx5g4i93b2dx3hr2lyi"))))
      (build-system emacs-build-system)
      (synopsis "Fix current file using ESLint --fix")
      (description
       "This package provides @code{eslint-fix}, which fixes the current file
using ESLint.")
      (license license:gpl3+))))

(define-public emacs-flymake-eslint
  (let ((commit "6ab909b85a8e97815db9831cdd5f283a7830177f"))
    (package
      (name "emacs-flymake-eslint")
      (version "1.7.0")
      (home-page "https://github.com/orzechowskid/flymake-eslint")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url home-page)
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "19jyim5rrmv8bdskaw8gxb6fch3jj3irqhddi2aaxvgdxn321yxm"))))
      (build-system emacs-build-system)
      (synopsis "Flymake backend for Javascript using eslint")
      (description
       "A backend for Flymake which uses eslint.  Enable it with M-x
flymake-eslint-enable RET.")
      (license license:gpl3+))))

(define-public emacs-json-simple-flymake
  (let ((commit "f3dacf070d1e04d5805323b0a95d58c5b9b7f607"))
    (package
      (name "emacs-json-simple-flymake")
      (version "20230802")
      (home-page "https://github.com/mokrates/json-simple-flymake")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url home-page)
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "052c7xivwd2grxwpspjnfj3hzla2lgc3r8yq24i5jbyasdnpghbc"))))
      (build-system emacs-build-system)
      (synopsis "Really simple but standalone json flymake utilizing the
builtin json parser")
      (description
       "Really simple but standalone json flymake utilizing the builtin json
parser.")
      (license license:gpl3+))))

(define-public emacs-hide-header-line
  (hidden-package
   (package
     (inherit emacs-hide-mode-line)
     (arguments
      `(#:phases (modify-phases %standard-phases
                   (add-after 'unpack 'make-it-update-header-line
                     (lambda* (#:key outputs #:allow-other-keys)
                       (substitute* "hide-mode-line.el"
                         ((" mode-line-format")
                          " header-line-format")) #t))))))))

(define-public emacs-header-minions
  (hidden-package
   (package
     (inherit emacs-minions)
     (arguments
      (substitute-keyword-arguments (package-arguments emacs-minions)
        ((#:phases phases
          #~%standard-phases)
         #~(modify-phases #$phases
             (add-after 'unpack 'make-it-update-header-line
               (lambda* (#:key outputs #:allow-other-keys)
                 (substitute* "minions.el"
                   (("mode-line-format")
                    "header-line-format")))))))))))

(define-public emacs-clojure-ts-mode
  (package
    (name "emacs-clojure-ts-mode")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/clojure-emacs/clojure-ts-mode.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "101c1xwrmkb9rq713jij105117y2d0ffiplxsnb3z1h2pgcil0p8"))))
    (build-system emacs-build-system)
    (license license:gpl3+)
    (home-page "https://github.com/clojure-emacs/clojure-ts-mode.git")
    (synopsis "Major mode for Clojure code backed up by Tree-sitter")
    (description
     "clojure-ts-mode is an Emacs major mode that provides font-lock (syntax
highlighting), indentation, and navigation support for the Clojure(Script)
programming language, powered by the tree-sitter-clojure tree-sitter grammar.")))

(define-public emacs-latex-templates
  (package
    (name "emacs-latex-templates")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/latex-templates")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0j7ay4r0r150xfppkdlw66nigdw8cgrxa7n67r22lc8bbaz42p6r"))))
    (build-system emacs-build-system)
    (arguments
     `(#:include '("\\.el$" "\\.eld$")))
    (propagated-inputs (list emacs-tempel emacs-hydra))
    (home-page "https://github.com/b-vitamins/latex-templates")
    (synopsis "Fast LaTeX input using tempel")
    (description
     "Type LaTeX math fast.  Really fast.  This package provides a
comprehensive set of templates for rapid LaTeX math input using the tempel
template system.  It includes templates for Greek letters, fractions,
integrals, mathematical operators, relations, symbols, environments, and more.
The templates work in both LaTeX and Org modes and support context-aware
expansions.")
    (license license:gpl3+)))

(define-public refbox
  (package
    (name "refbox")
    (version "0.8.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/refbox")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "118kjf0pk7i9w2408hiy6m7ayicjbkgc08n256q28npisx8132rj"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:install-source? #f
      #:cargo-build-flags '(list "--release")
      #:cargo-test-flags '(list "--workspace")
      #:phases
      #~(modify-phases %standard-phases
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let ((out (assoc-ref outputs "out")))
                (mkdir-p out)
                (setenv "CARGO_TARGET_DIR" "./target")
                (invoke "cargo" "install" "--offline" "--no-track"
                        "--path" "." "--root" out)))))))
    (native-inputs
     (list pkg-config))
    (inputs
     (cons sqlite
           (lookup-cargo-inputs 'refbox)))
    (home-page "https://github.com/b-vitamins/refbox")
    (synopsis "Local-first bibliography engine")
    (description
     "Refbox is a local-first bibliography engine.  It keeps BibTeX files as
the source of truth, builds a derived SQLite index, and serves fast search,
lookup, source-location, resource, and formatting operations over JSON-RPC.")
    (license license:gpl3+)))

(define-public emacs-refbox
  (package
    (name "emacs-refbox")
    (version "0.8.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/refbox")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "118kjf0pk7i9w2408hiy6m7ayicjbkgc08n256q28npisx8132rj"))))
    (build-system emacs-build-system)
    (arguments
     (list
      #:test-command
      #~(list "emacs" "-Q" "--batch"
              "-L" "."
              "-l" "tests/test-init.el"
              "-l" "refbox.el"
              "-l" "tests/test-refbox.el"
              "-f" "ert-run-tests-batch-and-exit")))
    (propagated-inputs
     (list refbox))
    (home-page "https://github.com/b-vitamins/refbox")
    (synopsis "Emacs interface for Refbox")
    (description
     "emacs-refbox provides bibliography commands for Emacs backed by the
Refbox daemon.  It includes reference selection, citation insertion and
editing for Org, LaTeX, and Markdown, resource and source opening, local
bibliography export, Embark integration, and completion-at-point support.")
    (license license:gpl3+)))

(define-public slipbox
  (package
    (name "slipbox")
    (version "0.17.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/org-slipbox")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "12rg4pgmzzdfr1fxnibxxzxqcnm4wryymgwqa30cwsk7l6jvys19"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:install-source? #f
      #:features '(list "system-sqlite")
      #:cargo-build-flags '(list "--release" "--no-default-features")
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (invoke "cargo" "test" "--offline"
                        "--no-default-features"
                        "--features=system-sqlite"))))
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let ((out (assoc-ref outputs "out")))
                (mkdir-p out)
                (setenv "CARGO_TARGET_DIR" "./target")
                (invoke "cargo" "install" "--offline" "--no-track"
                        "--path" "." "--root" out
                        "--no-default-features"
                        "--features" "system-sqlite")))))))
    (native-inputs
     (list pkg-config procps))
    (inputs
     (cons sqlite
           (lookup-cargo-inputs 'slipbox)))
    (home-page "https://github.com/b-vitamins/org-slipbox")
    (synopsis "Indexed Org knowledge engine daemon")
    (description
     "Slipbox is a companion daemon for org-slipbox.  It indexes Org files
into a derived SQLite database and serves query and write operations over a
JSON-RPC stdio interface.")
    (license license:gpl3+)))

(define-public emacs-org-slipbox
  (package
    (name "emacs-org-slipbox")
    (version "0.17.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/org-slipbox")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "12rg4pgmzzdfr1fxnibxxzxqcnm4wryymgwqa30cwsk7l6jvys19"))))
    (build-system emacs-build-system)
    (arguments
     (list
      #:test-command
      #~(list "emacs" "-Q" "--batch"
              "-L" "."
              "-l" "org-slipbox.el"
              "-l" "tests/test-org-slipbox.el"
              "-f" "ert-run-tests-batch-and-exit")))
    (propagated-inputs
     (list slipbox))
    (home-page "https://github.com/b-vitamins/org-slipbox")
    (synopsis "Personal knowledge management with interconnected Org notes")
    (description
     "org-slipbox is an Emacs front-end for working with interconnected Org
notes.  It provides indexed node finding and insertion, capture templates,
backlinks, refs and citations, dailies, agenda views, an optional current-node
context buffer, and optional protocol, export, and graph surfaces.  The package
uses the companion slipbox daemon for indexing, querying, and structural file
writes.")
    (license license:gpl3+)))

(define-public emacs-refbox-org-slipbox
  (package
    (name "emacs-refbox-org-slipbox")
    (version "0.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/refbox-org-slipbox")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jzmk2wkf7vagkdgk6bpwp876ihbw0644vr4xk2jgd5vknv81jd4"))))
    (build-system emacs-build-system)
    (arguments
     (list
      #:test-command
      #~(list "emacs" "-Q" "--batch"
              "-L" "."
              "-l" "tests/test-refbox-org-slipbox.el"
              "-f" "ert-run-tests-batch-and-exit")))
    (propagated-inputs
     (list emacs-refbox emacs-org-slipbox))
    (home-page "https://github.com/b-vitamins/refbox-org-slipbox")
    (synopsis "Org-slipbox note integration for Refbox")
    (description
     "refbox-org-slipbox connects Refbox bibliography references to
org-slipbox notes.  It registers an org-slipbox-backed Refbox note source,
maps bibliography keys to indexed org-slipbox refs, opens and creates notes
through org-slipbox, and provides helpers for adding and opening current-node
reference links.")
    (license license:gpl3+)))

(define-public emacs-consult-org-slipbox
  (package
    (name "emacs-consult-org-slipbox")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/consult-org-slipbox")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yf8kqjfjpzixahd90dvlm8z9jpxn0x5wky5gwl63x90v4acp4s3"))))
    (build-system emacs-build-system)
    (arguments
     (list
      #:test-command
      #~(list "emacs" "-Q" "--batch"
              "-L" "."
              "-l" "tests/test-consult-org-slipbox.el"
              "-f" "ert-run-tests-batch-and-exit")))
    (propagated-inputs
     (list emacs-consult emacs-org-slipbox))
    (home-page "https://github.com/b-vitamins/consult-org-slipbox")
    (synopsis "Consult integration for org-slipbox")
    (description
     "consult-org-slipbox provides Consult-powered interactive commands for
org-slipbox.  It adds indexed node, file, ref, occurrence, agenda, backlink,
forward-link, reflink, unlinked-reference, and saved-artifact workflows, along
with an optional mode that overrides org-slipbox readers and a consult-buffer
source for open slipbox note buffers.")
    (license license:gpl3+)))
