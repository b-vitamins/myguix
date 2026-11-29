(define-module (myguix packages machine-learning)
  #:use-module (gnu packages)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bootstrap)
  #:use-module (gnu packages audio)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages assembly)
  #:use-module ((gnu packages bioinformatics)
                #:hide (seek))
  #:use-module (gnu packages c)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages cpp)
  #:use-module (gnu packages check)
  #:use-module ((gnu packages compression)
                #:hide (miniz-for-pytorch))
  #:use-module (gnu packages curl)
  #:use-module (gnu packages databases)
  #:use-module (gnu packages docker)
  #:use-module (gnu packages documentation)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages game-development)
  #:use-module (gnu packages golang)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages icu4c)
  #:use-module (gnu packages image)
  #:use-module (gnu packages image-processing)
  #:use-module (gnu packages imagemagick)
  #:use-module (gnu packages java)
  #:use-module (gnu packages jupyter)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages libevent)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages llvm)
  #:use-module ((gnu packages machine-learning)
                #:hide (dlpack python-safetensors python-transformers))
  #:use-module (gnu packages maths)
  #:use-module (gnu packages mpi)
  #:use-module (gnu packages monitoring)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages oneapi)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages xorg)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages package-management)
  #:use-module (gnu packages parallel)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages pretty-print)
  #:use-module (gnu packages protobuf)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-compression)
  #:use-module (gnu packages python-crypto)
  #:use-module (gnu packages python-graphics)
  #:use-module (gnu packages python-science)
  #:use-module ((gnu packages python-web)
                #:hide (python-huggingface-hub python-jose))
  #:use-module ((gnu packages python-xyz)
                #:hide (python-future python-types-pyyaml))
  #:use-module (gnu packages rpc)
  #:use-module (gnu packages rust)
  #:use-module ((gnu packages rust-apps)
                #:select (just))
  #:use-module (gnu packages sdl)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages sphinx)
  #:use-module (gnu packages swig)
  #:use-module (gnu packages time)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages valgrind)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages video)
  #:use-module (gnu packages vulkan)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xml)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system cmake)
  #:use-module ((guix build-system python)
                #:hide (pypi-uri))
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system cargo)
  #:use-module (guix gexp)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (guix modules)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (myguix build-system bazel)
  #:use-module (myguix packages)
  #:use-module (myguix packages compression)
  #:use-module (myguix packages llm)
  #:use-module (myguix packages llvm-pqrs)
  #:use-module (myguix packages maths)
  #:use-module (myguix packages python-pqrs)
  #:use-module (myguix packages nvidia)
  #:use-module (myguix packages bazel)
  #:use-module (myguix packages huggingface)
  #:use-module ((myguix utils)
                #:select (myguix-cargo-inputs))
  #:use-module (ice-9 match))

(define (%package-from modules name)
  (if (null? modules)
      (error "package not found" name)
      (let ((variable (module-variable (resolve-interface (car modules)) name)))
        (if variable
            (variable-ref variable)
            (%package-from (cdr modules) name)))))

(define maturin
  (%package-from '((gnu packages build-tools)
                   (gnu packages rust-apps))
                 'maturin))

(define-public static-protobuf
  (package
    (inherit protobuf)
    (name "protobuf-static")
    (outputs (list "out"))
    (arguments
     (substitute-keyword-arguments (package-arguments protobuf)
       ((#:configure-flags flags)
        #~(list "-DBUILD_SHARED_LIBS=OFF" "-Dprotobuf_USE_EXTERNAL_GTEST=ON"))
       ((#:phases phases)
        #~(modify-phases #$phases
            (delete 'move-static-libraries)))))))

(define-public eigen-for-python-ml-dtypes
  (let ((commit "7bf2968fed5f246c0589e1111004cb420fcd7c71")
        (revision "1"))
    (package
      (inherit eigen)
      (name "eigen-for-python-ml-dtypes")
      (version (git-version "3.4.90" revision commit))
      (source
       (origin
         (inherit (package-source eigen))
         (method git-fetch)
         (uri (git-reference
               (url "https://gitlab.com/libeigen/eigen.git")
               (commit commit)))
         (sha256
          (base32 "0yq69h7pasbzq5r83d974xi031r0z2y2x0my1rz5crky54i1j0r7"))
         (patches '())
         (file-name (git-file-name name version))))
      (arguments
       (substitute-keyword-arguments (package-arguments eigen)
         ((#:tests? flag #f)
          #f))))))

(define-public python-ml-dtypes
  (package
    (name "python-ml-dtypes")
    (version "0.5.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ml_dtypes" version))
       (sha256
        (base32 "0lrl0qnf5y1sdhmggkqyyg00lazsfr3gnpgys1nndycvzd86mc4a"))
       (modules '((guix build utils)))
       (snippet
        ;; Do not use bundled eigen.
        '(delete-file-recursively "third_party/eigen"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;there are none
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'use-eigen-package
            (lambda _
              (substitute* "setup.py"
                (("third_party/eigen")
                 (string-append #$(this-package-input
                                   "eigen-for-python-ml-dtypes")
                                "/include/eigen3"))))))))
    (inputs (list eigen-for-python-ml-dtypes))
    (propagated-inputs (list python-numpy))
    (native-inputs (list pybind11
                         python-absl-py
                         python-pylint
                         python-pytest
                         python-pytest-xdist
                         python-setuptools
                         python-wheel))
    (home-page "https://github.com/jax-ml/ml_dtypes")
    (synopsis "NumPy dtype extensions used in machine learning")
    (description
     "This package is a stand-alone implementation of several
NumPy @code{dtype} extensions used in machine learning libraries, including:

@itemize
@item @code{bfloat16}: an alternative to the standard @code{float16} format
@item @code{float8_*}: several experimental 8-bit floating point
  representations including:
  @itemize
  @item @code{float8_e4m3b11fnuz}
  @item @code{float8_e4m3fn}
  @item @code{float8_e4m3fnuz}
  @item @code{float8_e5m2}
  @item @code{float8_e5m2fnuz}
  @end itemize
@item @code{int4} and @code{uint4}: low precision integer types.
@end itemize
")
    (license license:asl2.0)))

;; This one is self-contained to avoid problems when using a
;; mismatched version of the protobuf library.
(define-public python-protobuf-for-tensorflow
  (package
    (name "python-protobuf-for-tensorflow")
    ;; This matches the C++ version 3.21.9.  I don't make the rules.
    (version "4.21.9")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "protobuf" version))
       (sha256
        (base32 "16asi3sdq3mqir2irlkixyshlmbjb08gmzl4rbwpfakdv69i9wk1"))))
    (build-system python-build-system)
    (home-page "https://github.com/google/protobuf")
    (synopsis "Protocol buffers is a data interchange format")
    (description
     "Protocol buffers are a language-neutral, platform-neutral extensible
mechanism for serializing structured data.")
    (license license:bsd-3)))

(define-public python-google-pasta
  (package
    (name "python-google-pasta")
    (version "0.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "google-pasta" version))
       (sha256
        (base32 "0vm1r1jlaiagj0l9yf7j6zn9w3733dr2169911c0svgrr3gwiwn9"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-tests
            (lambda _
              (substitute* "pasta/augment/inline_test.py"
                (("assertRaisesRegexp") "assertRaisesRegex")))))))
    (propagated-inputs (list python-six))
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://github.com/google/pasta")
    (synopsis "AST-based Python refactoring library")
    (description "This package provides \"pasta\", an AST-based Python
refactoring library.")
    (license license:asl2.0)))

(define-public python-simple-parsing
  (package
    (name "python-simple-parsing")
    (version "0.1.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "simple_parsing" version))
       (sha256
        (base32 "1s0s6hc6qz66x4rzfrnshf5vwdfk7d1015a1nrhyn2wgglr008ri"))))
    (build-system pyproject-build-system)
    ;; TODO: There is some sort of path issue, because most tests fail
    ;; outright with this error: ImportError: attempted relative
    ;; import with no known parent package
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-docstring-parser python-typing-extensions))
    (native-inputs (list python-numpy
                         python-pytest
                         python-pytest-benchmark
                         python-pytest-regressions
                         python-pytest-xdist
                         python-setuptools
                         python-wheel))
    (home-page "https://github.com/lebrice/SimpleParsing")
    (synopsis
     "Utility for simplifying and cleaning up argument parsing scripts")
    (description "This package provides a small utility for simplifying and
cleaning up argument parsing scripts.")
    (license license:expat)))

(define-public python-bitsandbytes
  (package
    (name "python-bitsandbytes")
    (version "0.44.1")
    (home-page "https://github.com/bitsandbytes-foundation/bitsandbytes")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jd7nsih9z2zp0aa82sl5kgxaqyjzlgv7hhfbrw9lawc57kl7z6a"))))
    (build-system python-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'configure
            (lambda _
              (invoke "cmake" "-DCOMPUTE_BACKEND=cpu" "-S" ".")
              (invoke "make")))
          (delete 'strip-binaries)
          (add-after 'install 'add-libbitsandbytes_cpu.so
            (lambda _
              (let* ((site (string-append #$output "/lib/python"
                                          #$(version-major+minor (package-version
                                                                  python))
                                          "/site-packages/bitsandbytes")))
                (install-file "bitsandbytes/libbitsandbytes_cpu.so" site)))))))
    (inputs (list python-setuptools
                  python-pytest
                  python-lion-pytorch
                  python-einops
                  python-wheel
                  python-scipy
                  python-pandas
                  python-matplotlib))
    (native-inputs (list cmake-minimal))
    (synopsis "Fuzzy matching library for Python")
    (description
     "The @code{bitsandbytes} library is a lightweight Python wrapper around CUDA custom functions, in particular 8-bit optimizers, matrix multiplication (LLM.int8()), and 8 & 4-bit quantization functions.

The library includes quantization primitives for 8-bit & 4-bit operations, through @code{bitsandbytes.nn.Linear8bitLt} and @code{bitsandbytes.nn.Linear4bit} and 8-bit optimizers through @code{bitsandbytes.optim module}.

There are ongoing efforts to support further hardware backends, i.e. Intel CPU + GPU, AMD GPU, Apple Silicon. Windows support is quite far along and is on its way as well.

Please head to the official documentation page: @url{https://huggingface.co/docs/bitsandbytes/main}")
    (license license:asl2.0)))

(define-public python-bitsandbytes-cuda
  (package
    (inherit python-bitsandbytes)
    (name "python-bitsandbytes-cuda")
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'configure
            (lambda _
              (invoke "cmake" "-DCOMPUTE_BACKEND=cuda"
                      "-DCOMPUTE_CAPABILITY=80;86" "-S" ".")
              (invoke "make")))
          (delete 'strip-binaries)
          (add-after 'install 'add-libbitsandbytes_cuda124.so
            (lambda _
              (let* ((site (string-append #$output "/lib/python"
                                          #$(version-major+minor (package-version
                                                                  python))
                                          "/site-packages/bitsandbytes")))
                (install-file "bitsandbytes/libbitsandbytes_cuda124.so" site)
                (install-file (string-append #$(this-package-input
                                                "python-bitsandbytes")
                               "/lib/python"
                               #$(version-major+minor (package-version python))
                               "/site-packages/bitsandbytes/libbitsandbytes_cpu.so")
                              site)))))))
    (inputs (modify-inputs (package-inputs python-bitsandbytes)
              (replace "python-lion-pytorch" python-lion-pytorch-cuda)
              (append python-bitsandbytes)))
    (propagated-inputs (list cuda-toolkit))))

(define-public python-sarif-om
  (package
    (name "python-sarif-om")
    (version "1.0.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "sarif_om" version))
       (sha256
        (base32 "167gb8xjm0310km3w1s12bqldbv7zyklkr4j5900vq4361ml2pyd"))))
    (build-system python-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-attrs))
    (native-inputs (list python-pbr))
    (home-page "https://github.com/microsoft/sarif-python-om")
    (synopsis "Python implementation of the SARIF 2.1.0 object model")
    (description
     "This module contains classes for the object model defined
by the @url{https://sarifweb.azurewebsites.net,Static Analysis Results
Interchange Format (SARIF)} file format.")
    (license license:expat)))

(define-public python-tensorstore
  (package
      (name "python-tensorstore")
      (version "0.1.84")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/google/tensorstore")
               (commit (string-append "v" version))))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1dp188j50vq6cjg77hla7n6yd0q5iqivw0bx6ryc15riw6qdp8xc"))
         (patches (myguix-patches
                   "tensorstore-reproducible-pypa-repositories.patch"))
         (modules '((guix build utils)
                    (ice-9 textual-ports)
                    (srfi srfi-13)))
         (snippet
          ;; We need to patch the build system to avoid embedding
          ;; /gnu/store locations for a handful of numpy headers.
          '(begin
             (substitute* "bazel/repo_rules/py_utils.bzl"
               (("numpy_include = exec_result.stdout.splitlines\\(\\)\\[0\\],")
                "numpy_include = \"/tmp/numpy-include\","))
             (substitute* "bazel/repo_rules/local_python_runtime.bzl"
               (("include_path\\.exists and include_path\\.is_dir")
                "include_path.exists"))
             (substitute* ".bazelrc"
               (("^common +--downloader_config=.*")
                ""))
             (substitute* "WORKSPACE"
               (("tensorstore_dependencies\\(\\)\n")
                (string-append
                 "tensorstore_dependencies()\n\n"
                 "load(\"@platforms//host:extension.bzl\", "
                 "\"host_platform_repo\")\n"
                 "host_platform_repo(name = \"host_platform\")\n")))
             (chmod "third_party/rules_python" #o755)
             (call-with-output-file
                 "third_party/rules_python/bazel6-py-internal.patch"
               (lambda (port)
                 (display
                  (string-append
                   "diff --git a/python/private/internal_config_repo.bzl b/python/private/internal_config_repo.bzl\n"
                   "--- a/python/private/internal_config_repo.bzl\n"
                   "+++ b/python/private/internal_config_repo.bzl\n"
                   "@@ -124,2 +124,6 @@ def _internal_config_repo_impl(rctx):\n"
                   "-    shim_content = _PY_INTERNAL_SHIM\n"
                   "-    py_internal_dep = '\"@rules_python//tools/build_defs/python/private:py_internal_renamed_bzl\"'\n"
                   "+    if bazel_major_version >= 7:\n"
                   "+        shim_content = _PY_INTERNAL_SHIM\n"
                   "+        py_internal_dep = '\"@rules_python//tools/build_defs/python/private:py_internal_renamed_bzl\"'\n"
                   "+    else:\n"
                   "+        shim_content = \"py_internal_impl = None\\n\"\n"
                   "+        py_internal_dep = \"\"\n")
                  port)))
             (make-file-writable "third_party/rules_python/workspace.bzl")
             (substitute* "third_party/rules_python/workspace.bzl"
               (("        sha256 = \"94a2b4c5d9c45323a9737f8de8f841923bb628cace1e8e51fec5525ed9ccfb2d\",")
                (string-append
                 "        sha256 = \"94a2b4c5d9c45323a9737f8de8f841923bb628cace1e8e51fec5525ed9ccfb2d\",\n"
                 "        patches = [Label(\"//third_party:rules_python/bazel6-py-internal.patch\")],\n"
                 "        patch_args = [\"-p1\"],")))
             ;; The LLVM toolchain is only used for extracting C++ API
             ;; documentation.  Registering it still causes Bazel to fetch and
             ;; configure it for the Python extension target, and the repository
             ;; rule expects /etc/os-release to exist.
             (let* ((workspace (call-with-input-file "WORKSPACE"
                                 get-string-all))
                    (start (string-contains
                            workspace
                            "# Define LLVM toolchain used for extracting C++ API documentation information"))
                    (end-marker "llvm_register_toolchains()\n")
                    (end (and start
                              (string-contains (substring workspace start)
                                               end-marker))))
               (unless (and start end)
                 (error "failed to locate LLVM toolchain block"))
               (make-file-writable "WORKSPACE")
               (call-with-output-file "WORKSPACE"
                 (lambda (port)
                   (display
                    (string-append
                     (substring workspace 0 start)
                     (substring workspace
                                (+ start end (string-length end-marker))))
                    port))))))))
      (build-system bazel-build-system)
      (arguments
       (list
        #:modules '((myguix build bazel-build-system)
                    ((guix build pyproject-build-system)
                     #:prefix pyproject:)
                    (guix build utils))
        #:imported-modules `(,@%bazel-build-system-modules ,@%pyproject-build-system-modules)
        #:tests? #t
        #:bazel bazel-8.5.1
        #:jdk openjdk21
        #:fetch-targets '(list
                          "//python/tensorstore:_tensorstore__shared_objects")
        #:build-targets '(list
                          "//python/tensorstore:_tensorstore__shared_objects")
        #:bazel-configuration
        #~(begin
            ;; Make numpy headers available at expected location.  See
            ;; snippet above for more information.
            (let ((python-version #$(version-major+minor (package-version (this-package-input
                                                                           "python-wrapper")))))
              (copy-recursively (string-append #$(this-package-input
                                                  "python-numpy")
                                 "/lib/python" python-version
                                 "/site-packages/numpy/_core/include/numpy")
                                "/tmp/numpy-include"))
            ;; You can get the list of possible values of
            ;; TENSORSTORE_SYSTEM_PYTHON_LIBS and
            ;; TENSORSTORE_SYSTEM_LIBS by searching the tensorstore
            ;; checkout for system_build_file.  Any match is a possible
            ;; replacement.
            (setenv "TENSORSTORE_SYSTEM_PYTHON_LIBS" "numpy")
            (setenv "TENSORSTORE_SYSTEM_LIBS"
                    (string-join (list
                                  ;; We don't seem to have a
                                  ;; conventional library with headers,
                                  ;; even though we use rust-blake3
                                  ;; successfully in python-blake3.
                                  ;; "blake3"
                                  ;; when building with our variant we
                                  ;; get this error: reference to
                                  ;; ‘basic_json’ is ambiguous
                                  ;; "com_github_nlohmann_json"
                                  "com_github_pybind_pybind11"
                                  "boringssl"
                                  "com_google_brotli"
                                  "com_google_snappy"
                                  "jpeg"
                                  "libtiff"
                                  "libwebp"
                                  "net_zlib"
                                  "net_zstd"
                                  "org_aomedia_avif"
                                  "org_blosc_cblosc"
                                  "org_lz4"
                                  "org_nghttp2"
                                  "org_sourceware_bzip2"
                                  "org_tukaani_xz"
                                  "png"
                                  "se_curl") ",")))
        #:bazel-arguments
        #~(list "-c"
           "opt"
           ;; We need a more recent version of platforms, because the
           ;; included cpu package does not define cpu:wasm32.
           (string-append "--override_repository=platforms="
                          #$(this-package-native-input "bazel-platforms"))
           "--action_env=GUIX_PYTHONPATH"
           "--host_action_env=GUIX_PYTHONPATH"
           "--action_env=TENSORSTORE_SYSTEM_PYTHON_LIBS"
           "--host_action_env=TENSORSTORE_SYSTEM_PYTHON_LIBS"
           "--action_env=TENSORSTORE_SYSTEM_LIBS"
           "--host_action_env=TENSORSTORE_SYSTEM_LIBS"
           "--action_env=PYTHON_LIB_PATH"
           "--host_action_env=PYTHON_LIB_PATH"
           "--action_env=PYTHON_BIN_PATH"
           "--host_action_env=PYTHON_BIN_PATH"
           (string-append "--python_path="
                          #$(this-package-input "python-wrapper")
                          "/bin/python"))
        #:vendored-inputs-hash
        "0rq44zb0q9gjr4j6ybxc2livml42v90icd65zn3gsjcgfgish4fc"
        #:phases
        #~(modify-phases (@ (myguix build bazel-build-system) %standard-phases)
            (replace 'check
              (lambda* (#:key tests? #:allow-other-keys)
                (when tests?
                  (invoke "python" "-m" "unittest" "discover"
                          "-s" "bazel/repo_rules"
                          "-p" "pypa_postinstall_fix_test.py" "-v"))))
            (add-after 'unpack 'patch-python-build-system
              (lambda _
                (substitute* "python/tensorstore/numpy.h"
                  (("#include \"numpy/ufuncobject\\.h\"")
                   (string-append
                    "#include \"numpy/ufuncobject.h\"\n\n"
                    "#ifndef NPY_NTYPES\n"
                    "#define NPY_NTYPES NPY_NTYPES_LEGACY\n"
                    "#endif\n"
                    "#ifdef NPY_MAXDIMS_LEGACY_ITERS\n"
                    "#define TENSORSTORE_NPY_MAXDIMS NPY_MAXDIMS_LEGACY_ITERS\n"
                    "#else\n"
                    "#define TENSORSTORE_NPY_MAXDIMS NPY_MAXDIMS\n"
                    "#endif")))
                (substitute* "python/tensorstore/array_type_caster.cc"
                  (("NPY_MAXDIMS")
                   "TENSORSTORE_NPY_MAXDIMS"))
                (substitute* "python/tensorstore/index_space.cc"
                  (("\\[\\]\\(const OutputIndexMap& self\\) \\{")
                   "[](const OutputIndexMap& self) -> py::tuple {")
                  (("\"method\", \\[\\]\\(const OutputIndexMap& self\\) -> py::tuple \\{ return self\\.method; \\}\\);")
                   "\"method\", [](const OutputIndexMap& self) -> OutputIndexMethod { return self.method; });")
                  (("\"offset\", \\[\\]\\(const OutputIndexMap& self\\) -> py::tuple \\{ return self\\.offset; \\}\\);")
                   "\"offset\", [](const OutputIndexMap& self) -> Index { return self.offset; });"))
                (substitute* "pyproject.toml"
                  (("oldest-supported-numpy")
                   "numpy")
                  (("fallback_version = \"0\\.0\\.0\"")
                   (string-append "fallback_version = \""
                                  #$version "\"")))
                ;; This rule expects that
                ;; _tensorstore.cpython-310-x86_64-linux-gnu.so exists,
                ;; but we've only built _tensorstore.so.
                (substitute* "setup.py"
                  (("os.path.basename\\(ext_full_path\\)")
                   "'_tensorstore.so'"))
                ;; Make numpy headers available at expected location.  See
                ;; snippet above for more information.
                (let ((python-version #$(version-major+minor (package-version (this-package-input
                                                                               "python-wrapper")))))
                  (copy-recursively (string-append #$(this-package-input
                                                      "python-numpy")
                                     "/lib/python" python-version
                                     "/site-packages/numpy/_core/include/numpy")
                                    "/tmp/numpy-include"))))
            (add-after 'build 'prepare-python
              (lambda _
                (setenv "TENSORSTORE_PREBUILT_DIR"
                        (string-append (getcwd) "/bazel-bin/python/"))))
            (add-after 'prepare-python 'build-python
              (lambda args
                (let ((guile-json #$(this-package-native-input "guile-json")))
                  (set! %load-path
                        (cons (string-append guile-json
                                             "/share/guile/site/3.0")
                              %load-path))
                  (set! %load-compiled-path
                        (cons (string-append guile-json
                                             "/lib/guile/3.0/site-ccache")
                              %load-compiled-path)))
                (apply (assoc-ref pyproject:%standard-phases
                                  'build)
                       args)))
            (add-after 'build-python 'install-python
              (assoc-ref pyproject:%standard-phases
                         'install))
            (add-after 'install-python 'create-entrypoints
              (assoc-ref pyproject:%standard-phases
                         'create-entrypoints))
            (add-after 'create-entrypoints 'compile-bytecode
              (assoc-ref pyproject:%standard-phases
                         'compile-bytecode)))))
      (propagated-inputs (list python-ml-dtypes
                               python-numpy))
      (inputs (list brotli
                    c-blosc
                    curl
                    libavif
                    libjpeg-turbo
                    libpng
                    libtiff
                    libwebp
                    lz4
                    nasm
                    `(,nghttp2 "lib")
                    openssl
                    ;; nlohmann-json ;our version seems to be too old
                    python-wrapper
                    snappy
                    xz
                    `(,zstd "lib")))
      (native-inputs `(("pybind11" ,pybind11)
                       ("guile-json" ,guile-json-4)
                       ("python-pytest" ,python-pytest)
                       ("python-setuptools" ,python-setuptools)
                       ("python-setuptools-scm" ,python-setuptools-scm)
                       ("python-wheel" ,python-wheel)
                       ("bazel-platforms" ,(origin
                                             (method git-fetch)
                                             (uri (git-reference (url
                                                                  "https://github.com/bazelbuild/platforms")
                                                                 (commit
                                                                  "0.0.11")))
                                             (file-name (git-file-name
                                                         "bazel-platforms"
                                                         "0.0.11"))
                                             (sha256 (base32
                                                      "133rps8zq0xg8bl794b3vli7aj71l086xzalmm419si261zm5ry8"))))))
      (home-page "https://github.com/google/tensorstore")
      (synopsis
       "Library for reading and writing large multi-dimensional arrays")
      (description
       "TensorStore is a C++ and Python software library
designed for storage and manipulation of large multi-dimensional
arrays that:

@itemize
@item Provides advanced, fully composable indexing operations and
  virtual views.
@item Provides a uniform API for reading and writing multiple array
  formats, including zarr and N5.
@item Natively supports multiple storage systems, such as local and
  network filesystems, Google Cloud Storage, Amazon S3-compatible object
  stores, HTTP servers, and in-memory storage.
@item Offers an asynchronous API to enable high-throughput access even
  to high-latency remote storage.
@item Supports read caching and transactions, with strong atomicity,
  isolation, consistency, and durability (ACID) guarantees.
@item Supports safe, efficient access from multiple processes and
  machines via optimistic concurrency.
@end itemize
")
      (license license:asl2.0)))

;; Remember to update python-keras-for-tensorflow when upgrading this
;; package.  The versions must match.
(define-public tensorflow
  (let ((tensorflow-system-libs (list
                                 ;; "absl_py"
                                 ;; "astor_archive"
                                 ;; "astunparse_archive"
                                 ;; "boringssl"
                                 ;; "com_github_googlecloudplatform_google_cloud_cpp"
                                 "com_github_grpc_grpc"
                                 ;; "com_google_absl"
                                 ;; "com_google_protobuf"
                                 ;; "com_googlesource_code_re2"
                                 "curl"
                                 "cython"
                                 ;; "dill_archive"
                                 "double_conversion"
                                 "flatbuffers"
                                 ;; "functools32_archive"
                                 "gast_archive"
                                 "gif"
                                 "hwloc"
                                 "icu"
                                 "jsoncpp_git"
                                 "libjpeg_turbo"
                                 "nasm"
                                 "nsync"
                                 "opt_einsum_archive"
                                 ;; "org_sqlite"
                                 "pasta"
                                 "png"
                                 ;; "pybind11" ;Our 2.8.1 does not support "const_name" attribute
                                 "six_archive"
                                 ;; "snappy"
                                 ;; "tblib_archive"
                                 "termcolor_archive"
                                 "typing_extensions_archive"
                                 "wrapt"
                                 "zlib")))
    (package
      (name "tensorflow")
      (version "2.13.1")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/tensorflow/tensorflow/")
               (commit (string-append "v" version))))
         (file-name (git-file-name name version))
         (sha256
          (base32 "09mfskmpvpbq919wibnw3bnhi1y3hkx3qrzm72gdr0gsivn1yb3w"))))
      (build-system bazel-build-system)
      (arguments
       (list
        #:tests? #f ;there are none
        #:bazel-configuration
        ;; TODO: is the union build *really* necessary?
        (with-imported-modules (source-module-closure '((guix build utils)
                                                        (guix build union)
                                                        (guix build
                                                         gnu-build-system)))
                               #~(begin
                                   (use-modules (guix build union))
                                   (union-build (string-append (getenv
                                                                "NIX_BUILD_TOP")
                                                 "/site-packages")
                                                (parse-path (getenv
                                                             "GUIX_PYTHONPATH")))
                                   (setenv "PYTHON_LIB_PATH"
                                           (string-append (getenv
                                                           "NIX_BUILD_TOP")
                                                          "/site-packages"))
                                   (setenv "PYTHON_BIN_PATH"
                                           (string-append #$(this-package-input
                                                             "python-wrapper")
                                                          "/bin/python"))
                                   (setenv "TF_PYTHON_VERSION"
                                           #$(version-major+minor (package-version
                                                                   (this-package-input
                                                                    "python-wrapper"))))
                                   (setenv "TF_SYSTEM_LIBS"
                                           (string-join '#$tensorflow-system-libs
                                                        ","))))
        #:fetch-targets '(list
                          "//tensorflow/tools/pip_package:build_pip_package"
                          "//tensorflow/tools/lib_package:libtensorflow")
        #:build-targets '(list
                          "//tensorflow/tools/pip_package:build_pip_package"
                          "//tensorflow/tools/lib_package:libtensorflow")
        #:bazel-arguments
        #~(list
           "--extra_toolchains=@bazel_tools//tools/python:autodetecting_toolchain_nonstrict"
           "--action_env=PYTHON_LIB_PATH"
           "--host_action_env=PYTHON_LIB_PATH"
           "--action_env=PYTHON_BIN_PATH"
           "--host_action_env=PYTHON_BIN_PATH"
           (string-append "--python_path="
                          #$(this-package-input "python-wrapper")
                          "/bin/python"))
        #:vendored-inputs-hash
        "0bqlwf9br68mrm5ambnm3dg31gnpsa12wfm2q2gqszknhmk1nyj8"
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack-vendored-inputs 'configure
              (lambda _
                (define bazel-out
                  (string-append (getenv "NIX_BUILD_TOP") "/output"))
                ;; XXX: Our version of protobuf leads to "File already
                ;; exists in database" when loading in Python.
                (substitute* (string-append bazel-out
                              "/external/tf_runtime/third_party/systemlibs/protobuf.BUILD")
                  (("-lprotobuf")
                   "-l:libprotobuf.a")
                  (("-lprotoc")
                   "-l:libprotoc.a"))
                ;; Do not mess with RUNPATH
                (substitute* "tensorflow/tools/pip_package/build_pip_package.sh"
                  (("patchelf ")
                   "echo -- "))
                (setenv "BAZEL_USE_CPP_ONLY_TOOLCHAIN" "1")
                (setenv "USER" "homeless-shelter")
                (setenv "TF_SYSTEM_LIBS"
                        (string-join '#$tensorflow-system-libs ","))))
            (add-after 'build 'install
              (lambda _
                ;; Install library
                (mkdir-p #$output)
                (invoke "tar" "-xf"
                 "bazel-bin/tensorflow/tools/lib_package/libtensorflow.tar.gz"
                 "-C"
                 #$output)

                ;; Write pkgconfig file
                (mkdir-p (string-append #$output "/lib/pkgconfig"))
                (call-with-output-file (string-append #$output
                                        "/lib/pkgconfig/tensorflow.pc")
                  (lambda (port)
                    (format port
                     "Name: TensorFlow
Version: ~a
Description: Library for computation using data flow graphs for scalable machine learning
Requires:
Libs: -L~a/lib -ltensorflow
Cflags: -I~a/include/tensorflow
"
                     #$version
                     #$output
                     #$output)))

                ;; Install python bindings
                ;; Build the source code, then copy it to the "python" output.
                ;;
                ;; TODO: build_pip_package includes symlinks so we must
                ;; dereference them.
                (let ((here (string-append (getcwd) "/dist")))
                  (invoke
                   "bazel-bin/tensorflow/tools/pip_package/build_pip_package"
                   "--src" here)
                  (copy-recursively here
                                    #$output:python)))))))
      (outputs '("out" "python"))
      (inputs (list curl
                    double-conversion
                    flatbuffers
                    giflib
                    grpc
                    hwloc
                    icu4c
                    jsoncpp
                    libjpeg-turbo
                    libpng
                    nasm
                    nsync
                    openssl
                    static-protobuf
                    pybind11
                    python-absl-py
                    python-cython
                    python-numpy
                    python-scipy
                    python-six
                    python-wrapper
                    ;; Wrong version of snappy?
                    ;; external/tsl/tsl/platform/default/port.cc:328:11: error:
                    ;; 'RawCompressFromIOVec' is not a member of 'snappy'; did
                    ;; you mean 'RawUncompressToIOVec'?
                    ;; snappy
                    zlib))
      ;; TODO: these inputs probably should not be propagated.  They are
      ;; only needed for building the Python sources.
      (propagated-inputs (list python-absl-py
                               python-cachetools
                               python-certifi
                               python-charset-normalizer
                               python-flatbuffers
                               python-gast
                               python-google-pasta
                               python-grpcio
                               python-h5py
                               python-idna
                               python-jax
                               python-markdown
                               python-markupsafe
                               python-ml-dtypes
                               python-numpy
                               python-oauthlib
                               python-opt-einsum
                               python-packaging
                               python-portpicker
                               python-protobuf-for-tensorflow
                               python-psutil
                               python-pyasn1
                               python-requests
                               python-requests-oauthlib
                               python-rsa
                               python-scipy
                               python-six
                               python-termcolor
                               python-typing-extensions
                               python-urllib3
                               python-werkzeug
                               python-wrapt))
      (native-inputs (list perl python-lit python-pypa-build python-setuptools
                           python-wheel))
      (home-page "https://tensorflow.org")
      (synopsis "Machine learning framework")
      (description
       "TensorFlow is a flexible platform for building and
training machine learning models.  It provides a library for high
performance numerical computation and includes high level Python APIs,
including both a sequential API for beginners that allows users to
build models quickly by plugging together building blocks and a
subclassing API with an imperative style for advanced research.")
      (license license:asl2.0))))

(define-public tensorflow-cuda
  (package
    (inherit tensorflow)
    (name "tensorflow-cuda")
    (version (package-version tensorflow))
    (arguments
     (substitute-keyword-arguments (package-arguments tensorflow)
       ((#:bazel _ #f)
        bazel-6.1)
       ((#:vendored-inputs-hash _)
        "02hypf92w8sp8f2bpc9x2xb0px18i0vsw5022xgwdq1l8vs0cap9")
       ((#:bazel-configuration conf)
        #~(begin
            #$conf
            ;; When building with CUDA, Bazel uses ldconfig and
            ;; complains that it can't open /etc/ld.so.cache.
            ;; So we fake ldconfig.
            (mkdir-p "/tmp/dummy-ldconfig")
            (symlink (which "true") "/tmp/dummy-ldconfig/ldconfig")
            (setenv "PATH"
                    (string-append "/tmp/dummy-ldconfig:"
                                   (getenv "PATH")))))
       ((#:bazel-arguments args)
        #~(append #$args
                  (list "--config=cuda"
                        "--local_ram_resources=8192"
                        "--action_env=TF_NEED_CUDA=1"
                        (string-append "--action_env=TF_CUDA_PATHS="
                                       #$(this-package-input "cuda-toolkit")
                                       ","
                                       #$(this-package-input "cudnn"))
                        (string-append "--action_env=TF_CUDA_VERSION="
                                       #$(version-major+minor (package-version
                                                               (this-package-input
                                                                "cuda-toolkit"))))
                        (string-append "--action_env=TF_CUDNN_VERSION="
                                       #$(version-major (package-version (this-package-input
                                                                          "cudnn")))))))
       ((#:phases phases)
        (with-imported-modules (source-module-closure '((guix build utils)
                                                        (guix build union)
                                                        (guix build
                                                         gnu-build-system)
                                                        (guix-science build
                                                         bazel-build-system)))
                               #~(modify-phases #$phases
                                   (add-before 'configure 'patch-compiler-wrapper
                                     (lambda _
                                       (let ((bazel-out (string-append (getenv
                                                                        "NIX_BUILD_TOP")
                                                         "/output")))
                                         (patch-shebang
                                          "third_party/gpus/crosstool/clang/bin/crosstool_wrapper_driver_is_not_gcc.tpl")

                                         ;; This wrapper insists on passing
                                         ;; no-canonical-prefixes, which makes it
                                         ;; impossible for GCC to find
                                         ;; architecture-specific headers like
                                         ;; bits/c++config.h.
                                         (substitute* "third_party/gpus/crosstool/cc_toolchain_config.bzl.tpl"
                                           (("\"-no-canonical-prefixes\",")
                                            "")))))
                                   ;; XXX: this should be a function of the features
                                   ;; supported by the given CUDA library version.  Our
                                   ;; CUDA 11 version does not support the virtual
                                   ;; architecture "compute_90", for example.
                                   (add-after 'configure 'set-cuda-capabilities
                                     (lambda _
                                       (setenv "TF_CUDA_COMPUTE_CAPABILITIES"
                                        "sm_52,sm_60,sm_70,sm_80,compute_90")))
                                   (add-after 'set-cuda-capabilities 'configure-with-cuda
                                     (lambda _
                                       ;; When building with CUDA, Bazel uses ldconfig and
                                       ;; complains that it can't open /etc/ld.so.cache.
                                       ;; So we fake ldconfig.
                                       (mkdir-p "/tmp/dummy-ldconfig")
                                       (symlink (which "true")
                                        "/tmp/dummy-ldconfig/ldconfig")
                                       (setenv "PATH"
                                               (string-append
                                                "/tmp/dummy-ldconfig:"
                                                (getenv "PATH")))
                                       ;; Bazel expects the GCC and CUDA toolchains to be
                                       ;; under the same prefix.
                                       (use-modules (guix build union))
                                       (let ((toolchain (string-append (getenv
                                                                        "NIX_BUILD_TOP")
                                                         "/toolchain")))
                                         (union-build toolchain
                                                      (cons #$(this-package-input
                                                               "cuda-toolkit")
                                                            (match '#$(standard-packages)
                                                              (((labels directories . rest)
                                                                ...)
                                                               directories))))
                                         (setenv "GCC_HOST_COMPILER_PREFIX"
                                                 (string-append toolchain
                                                                "/bin"))
                                         (setenv "GCC_HOST_COMPILER_PATH"
                                                 (string-append toolchain
                                                                "/bin/gcc")))))
                                   (replace 'install
                                     (lambda _
                                       ;; Install library
                                       (mkdir-p #$output)
                                       (invoke "tar" "-xf"
                                        "bazel-bin/tensorflow/tools/lib_package/libtensorflow.tar.gz"
                                        "-C"
                                        #$output)

                                       ;; Write pkgconfig file
                                       (mkdir-p (string-append #$output
                                                 "/lib/pkgconfig"))
                                       (call-with-output-file (string-append #$output
                                                               "/lib/pkgconfig/tensorflow.pc")
                                         (lambda (port)
                                           (format port
                                            "Name: TensorFlow CUDA
Version: ~a
Description: Library for computation using data flow graphs for scalable machine learning
Requires:
Libs: -L~a/lib -ltensorflow
Cflags: -I~a/include/tensorflow
"
                                            #$version
                                            #$output
                                            #$output)))

                                       ;; Install python bindings
                                       ;; Build the source code, then copy it to the "python" output.
                                       ;;
                                       ;; TODO: build_pip_package includes symlinks so we must
                                       ;; dereference them.
                                       (let ((here (string-append (getcwd)
                                                                  "/dist")))
                                         (invoke
                                          "bazel-bin/tensorflow/tools/pip_package/build_pip_package"
                                          "--gpu" "--src" here)
                                         (copy-recursively here
                                                           #$output:python)))))))))
    (inputs (modify-inputs (package-inputs tensorflow)
              (replace "python-jax" python-jax-cuda)
              ;; See compatibility matrix here:
              ;; https://www.tensorflow.org/install/source#gpu
              (append cuda-toolkit-11.8 cudnn-8.6)))
    ;; For crosstool_wrapper_driver_is_not_gcc
    (native-inputs (modify-inputs (package-native-inputs tensorflow)
                     (append python-wrapper)))))

(define python-keras-for-tensorflow
  (package
    (name "python-keras")
    (version "2.13.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "keras" version))
       (sha256
        (base32 "0s6ciib94x5qinj4pdfr4774yx5jxv055d6xclds25d08712rwax"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;needs tensorflow
      #:phases
      ;; We need this for tensorflow, so we can't have tensorflow
      ;; here, and this causes the sanity check to fail.  That fine,
      ;; because this is not sane.
      '(modify-phases %standard-phases
         (delete 'sanity-check))))
    (propagated-inputs (list python-absl-py
                             python-dm-tree
                             python-h5py
                             python-namex
                             python-numpy
                             python-rich
                             python-setuptools))
    (home-page "https://github.com/keras-team/keras")
    (synopsis "Deep learning API")
    (description
     "Keras is a deep learning API written in Python,
running on top of the machine learning platform TensorFlow.  It was
developed with a focus on enabling fast experimentation and providing
a delightful developer experience.")
    (license license:asl2.0)))

(define-public python-tensorflow
  (package
    (inherit tensorflow)
    (name "python-tensorflow")
    (source
     #f)
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda _
              (mkdir-p "source")
              (copy-recursively #$tensorflow:python "source")
              (chdir "source")
              ;; XXX: the "python" output of the tensorflow package
              ;; contains broken symlinks.
              (delete-file-recursively "third_party/eigen3")
              (mkdir-p "third_party/eigen3")
              (copy-recursively #$eigen-for-python-ml-dtypes
                                "third_party/eigen3")
              (with-output-to-file "third_party/eigen3/LICENSE"
                (lambda ()
                  (display "")))))
          (add-after 'unpack 'relax-dependencies
            (lambda _
              (substitute* "setup.py"
                (("numpy >= 1.22, <= 1.24.3")
                 "numpy >= 1.22")
                ;; We don't have tensorflow-io yet
                (("'tensorflow-io-gcs-filesystem.*")
                 "None,")
                (("'platform_system.*")
                 "")
                ;; Versions above 0.4 break tests, but that's okay
                ;; because we aren't running them.
                (("gast >= 0.2.1, <= 0.4.0")
                 "gast >= 0.2.1")
                (("'typing_extensions>=3.6.6,<4.6.0'")
                 "'typing_extensions>=3.6.6'")
                ;; Drop all of tensorboard and tensorflow_estimator
                (("'(tensorboard|tensorflow_estimator) >.*',")
                 " None,")
                ;; Our clang bindings have a different name.
                (("libclang")
                 "clang")
                ;; No tensorboard, sorry.
                (("standard_or_nightly\\('tensorboard = tensorboard.main:run_main', None\\),")
                 "")
                (("'import_pb_to_tensorboard = tensorflow.python.tools.import_pb_to_tensorboard:main',")
                 "")
                ;; We don't have tensorflow-estimator yet.
                (("'estimator_ckpt_converter = '")
                 "")
                (("'tensorflow_estimator.python.estimator.tools.checkpoint_converter:main',")
                 ""))))
          ;; XXX: this is really ugly, but many shared objects cannot
          ;; find libtensorflow_framework.so.2 and libbfloat16.so.so
          (add-after 'unpack 'find-tensorflow-libraries
            (lambda _
              ;; XXX: not all .so files need this.
              (let* ((python-version
                      #$(version-major+minor (package-version python)))
                     (bfloat16-directory
                      (string-append
                       #$output "/lib/python" python-version
                       "/site-packages/tensorflow/tsl/python/lib/core/"))
                     (libraries (find-files "." ".*\\.so$")))
                (for-each (lambda (lib)
                            (make-file-writable lib)
                            (system (format #f
                                     "patchelf --set-rpath ~a:~a:$(patchelf --print-rpath ~a) ~a"
                                     ;; for libtensorflow_framework.so.2
                                     (string-append #$(this-package-input
                                                       "tensorflow") "/lib")
                                     ;; for libbfloat16.so.so
                                     bfloat16-directory
                                     lib
                                     lib))) libraries))))
          (add-after 'install 'install-missing-libraries
            (lambda _
              ;; libtensorflow_cc.so.2 is not installed.  See
              ;; https://github.com/tensorflow/tensorflow/issues/60326.
              (let ((dir (string-append
                          #$output "/lib/python"
                          #$(version-major+minor (package-version python))
                          "/site-packages/tensorflow/"))
                    (lib (string-append "libtensorflow_cc.so."
                                        #$(package-version this-package))))
                (install-file (string-append "tensorflow/" lib) dir)
                (with-directory-excursion dir
                  (symlink lib "libtensorflow_cc.so.2"))))))))
    (outputs '("out"))
    (propagated-inputs (modify-inputs (package-propagated-inputs tensorflow)
                         (append python-astunparse python-clang-13
                                 python-keras-for-tensorflow)))
    (inputs (list tensorflow))
    (native-inputs (list eigen-for-python-ml-dtypes patchelf
                         `(,tensorflow "python") python-setuptools
                         python-wheel))))

(define-public python-tensorflow-cuda
  (package
    (inherit tensorflow-cuda)
    (name "python-tensorflow-cuda")
    (source
     #f)
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda _
              (mkdir-p "source")
              (copy-recursively #$tensorflow-cuda:python "source")
              (chdir "source")
              ;; XXX: the "python" output of the tensorflow package
              ;; contains broken symlinks.
              (delete-file-recursively "third_party/eigen3")
              (mkdir-p "third_party/eigen3")
              (copy-recursively #$eigen-for-python-ml-dtypes
                                "third_party/eigen3")
              (with-output-to-file "third_party/eigen3/LICENSE"
                (lambda ()
                  (display "")))))
          (add-after 'unpack 'relax-dependencies
            (lambda _
              (substitute* "setup.py"
                ;; We don't have tensorflow-io yet
                (("'tensorflow-io-gcs-filesystem.*")
                 "None,")
                (("'platform_system.*")
                 "")
                ;; Versions above 0.4 break tests, but that's okay
                ;; because we aren't running them.
                (("gast >= 0.2.1, <= 0.4.0")
                 "gast >= 0.2.1")
                ;; Drop all of tensorboard and tensorflow_estimator
                (("'(tensorboard|tensorflow_estimator) >.*',")
                 " None,")
                ;; Our clang bindings have a different name.
                (("libclang")
                 "clang")
                ;; No tensorboard, sorry.
                (("standard_or_nightly\\('tensorboard = tensorboard.main:run_main', None\\),")
                 "")
                (("'import_pb_to_tensorboard = tensorflow.python.tools.import_pb_to_tensorboard:main',")
                 "")
                ;; We don't have tensorflow-estimator yet.
                (("'estimator_ckpt_converter = '")
                 "")
                (("'tensorflow_estimator.python.estimator.tools.checkpoint_converter:main',")
                 ""))))
          ;; XXX: this is really ugly, but many shared objects cannot
          ;; find libtensorflow_framework.so.2 and libbfloat16.so.so
          (add-after 'unpack 'find-tensorflow-libraries
            (lambda _
              ;; XXX: not all .so files need this.
              (let* ((python-version
                      #$(version-major+minor (package-version python)))
                     (bfloat16-directory
                      (string-append
                       #$output "/lib/python" python-version
                       "/site-packages/tensorflow/tsl/python/lib/core/"))
                     (libraries (find-files "." ".*\\.so$")))
                (for-each (lambda (lib)
                            (make-file-writable lib)
                            (system (format #f
                                     "patchelf --set-rpath ~a:~a:$(patchelf --print-rpath ~a) ~a"
                                     ;; for libtensorflow_framework.so.2
                                     (string-append #$(this-package-input
                                                       "tensorflow-cuda")
                                                    "/lib")
                                     ;; for libbfloat16.so.so
                                     bfloat16-directory
                                     lib
                                     lib))) libraries))))
          (add-after 'install 'install-missing-libraries
            (lambda _
              ;; libtensorflow_cc.so.2 is not installed.  See
              ;; https://github.com/tensorflow/tensorflow/issues/60326.
              (let ((dir (string-append
                          #$output "/lib/python"
                          #$(version-major+minor (package-version python))
                          "/site-packages/tensorflow/"))
                    (lib (string-append "libtensorflow_cc.so."
                                        #$(package-version this-package))))
                (install-file (string-append "tensorflow/" lib) dir)
                (with-directory-excursion dir
                  (symlink lib "libtensorflow_cc.so.2"))))))))
    (outputs '("out"))
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       tensorflow-cuda)
                         (append python-clang-13 python-keras-for-tensorflow)))
    (inputs (list tensorflow-cuda))
    (native-inputs (list eigen-for-python-ml-dtypes patchelf
                         `(,tensorflow-cuda "python")))))

(define* (pypi-wheel-url name
                         version
                         #:optional (dist "py3")
                         (python "py3")
                         (abi "none")
                         (platform "any"))
  (string-append "https://files.pythonhosted.org/packages"
                 "/"
                 dist
                 "/"
                 (string-take name 1)
                 "/"
                 name
                 "/"
                 name
                 "-"
                 version
                 "-"
                 python
                 "-"
                 abi
                 "-"
                 platform
                 ".whl"))

;; This package is a stop-gap that builds Tensorboard from the pre-built wheels, instead of
;; packaging it from scratch, which requires a Bazel+NPM build
(define-public python-tensorboard-data-server
  (package
    (name "python-tensorboard-data-server")
    (version "0.7.2")
    (build-system pyproject-build-system)
    (source
     (origin
       (method url-fetch)
       (uri (pypi-wheel-url "tensorboard_data_server" version))
       (sha256
        (base32 "1nqdimbqzdzbjklzggvvgrxzk04f17f0bv1n72c8i5c80p9101ky"))
       (file-name (string-append name "-" version ".whl"))))
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist"))))))
    (home-page "https://www.tensorflow.org")
    (synopsis "Fast data loading for TensorBoard")
    (description
     "The Tensorboard Data Server is the backend component of TensorBoard that efficiently processes
and serves log data. It improves TensorBoard's performance by handling large-scale event files
asynchronously, enabling faster data loading and reduced memory usage.")
    (license license:asl2.0)))

;; This package is a stop-gap that builds Tensorboard from the pre-built wheels, instead of
;; packaging it from scratch, which requires a Bazel+NPM build
(define-public python-tensorboard
  (package
    (name "python-tensorboard")
    (version "2.18.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-wheel-url "tensorboard" version))
       (sha256
        (base32 "1asyfhkd7xw2yvk122vrkzrr9dm9f3zm0b50xwm3xxs52y1a8z0h"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))

          (add-before 'sanity-check 'relax-dependencies
            (lambda* (#:key outputs #:allow-other-keys)
              (for-each (lambda (metadata)
                          (substitute* metadata
                            ;; Current grpcio in Guix is 1.47
                            (("grpcio>=1.48.2")
                             "grpcio")))
                        (find-files (string-append #$output "/lib") "METADATA")))))))

    (propagated-inputs (list python-absl-py
                             python-grpcio
                             python-markdown
                             python-numpy
                             python-packaging
                             python-protobuf
                             python-six
                             python-tensorboard-data-server
                             python-werkzeug
                             python-setuptools)) ;Not declared, but used at runtime
    (home-page "https://www.tensorflow.org")
    (synopsis "TensorFlow's Visualization Toolkit")
    (description
     "Tensorboard is a visualization toolkit for TensorFlow, designed to provide metrics tracking,
model visualization, and performance analysis. It allows users to generate interactive dashboards
for monitoring training progress, visualizing computational graphs, and analyzing data distributions.")
    (license license:asl2.0)))

;; This package provides *independent* modules that are meant to be
;; imported selectively.  Each module has its own Bazel BUILD file,
;; but no separate pyproject.toml.  Bundling everything up as a single
;; package defeats the original purpose.  We should probably split
;; this up into as many packages as there are modules.
(define-public python-etils
  (package
    (name "python-etils")
    (version "1.14.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/etils/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0lypn97www8k4b8159gk46syz4k42kwcbhhw71k2hpjx5pxq0dc2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (inputs (list ffmpeg-5)) ;for mediapy
    (propagated-inputs (list jupyter
                             python-absl-py
                             python-dm-tree
                             python-fsspec
                             python-importlib-resources
                             python-mediapy
                             python-numpy
                             python-optree
                             python-packaging
                             python-protobuf
                             python-pylint
                             python-pytorch-cuda
                             python-simple-parsing
                             python-tqdm
                             python-typing-extensions
                             python-zipp))
    (native-inputs (list python-flit-core python-pytest python-pytest-xdist))
    (home-page "https://github.com/google/etils/")
    (synopsis "Collection of common Python utils")
    (description "This is a collection of independent Python modules
providing utilities for various projects.")
    (license license:asl2.0)))

(define-public python-etils-cuda
  (package
    (inherit python-etils)
    (name "python-etils-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs python-etils)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define python-ml-dtypes-jax
  (package
    (inherit python-ml-dtypes)
    (name "python-ml-dtypes-jax")
    (version "0.5.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ml_dtypes" version))
       (sha256
        (base32 "0lrl0qnf5y1sdhmggkqyyg00lazsfr3gnpgys1nndycvzd86mc4a"))
       (modules '((guix build utils)))
       (snippet
        ;; Do not use bundled eigen.
        '(delete-file-recursively "third_party/eigen"))))))

(define (jax-bazel-distdir-source url hash)
  "Return an origin for a Bazel distdir archive used by python-jaxlib."
  (origin
    (method url-fetch)
    (uri url)
    ;; Bazel matches distdir files by the original URL basename.
    (file-name (basename url))
    (sha256 (base32 hash))))

(define jax-bazel-distdir-sources
  (list
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/rules_python/releases/download/1.6.3/rules_python-1.6.3.tar.gz"
                             "145mi1acvh4xx1v2k80zbp5cpyh6q0zmglrj4rf091jfpd7jhp1g")
   (jax-bazel-distdir-source "https://files.pythonhosted.org/packages/88/ef/eb23f262cca3c0c4eb7ab1933c3b1f03d021f2c48f54763065b6f0e321be/packaging-24.2-py3-none-any.whl"
                             "0nd7a421brjgd4prm8fbs8a6bcv4n1yplgxalgs02p16rnyb3aq9")
   (jax-bazel-distdir-source "https://storage.googleapis.com/ml-sysroot-testing/xz_x86_64-5.8.1.tar.xz"
                             "0mfk8w4kgl3vhadl95plb8m8xbkywif8gmh8g6h9b8ra3dlgdfar")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/rules_cc/archive/refs/tags/0.1.0.tar.gz"
                             "0n8fg3qcpjgsjrp2kr42rr93arwxwc2fkl4gd8qbipqx0jd184jb")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/bazel-skylib/releases/download/1.7.1/bazel-skylib-1.7.1.tar.gz"
                             "0vvma8bcazc3n16hpccqm3pm51i9pjjcsy8j431m4sjjrpgkqa5w")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazel-contrib/bazel_features/releases/download/v1.25.0/bazel_features-v1.25.0.tar.gz"
                             "0rjxqrjybz87ic6srdn6rpvlg8gzrhlgmklgzl7q51j68qnr5nag")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/rules_closure/archive/308b05b2419edb5c8ee0471b67a40403df940149.tar.gz"
                             "1abbgk05f9flpv35zzw9fjjdvd3g1d8b0vbk0f2z4wfx10ykh02v")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/rules_pkg/releases/download/0.7.1/rules_pkg-0.7.1.tar.gz"
                             "0zw65gr4zfj4aicmbw6hfv8b2dmq2g46wc7rldpw1249syj0h7j5")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/rules_license/releases/download/0.0.7/rules_license-0.0.7.tar.gz"
                             "0q63wxgkg17jj37xhxgbvac5d1sx9l2jllf7wlq9qqqkp76dwca5")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/rules_jvm_external/archive/4.3.zip"
                             "0x3fgkgkpr1xxznzks64kgwy2g6yc3nz38jnkxc3ny65dxznhx32")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/platforms/releases/download/0.0.11/platforms-0.0.11.tar.gz"
                             "03zzdf9ckfws3hi9fz86ndapmk30d7c08bywk3jva2aq4y3jwx19")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/google/flatbuffers/archive/v23.5.26.tar.gz"
                             "1wzksc64qv7imi38m8by9pgvhkr5dbilgh1wsyv9dn6xgjqhdkhw")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/wjakob/nanobind/archive/refs/tags/v2.11.0.tar.gz"
                             "0j848vx7snim8zm1p5gabinaf5yciizsgcka1m8nrir0yzjhbfk2")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/pybind/pybind11/archive/v2.13.6.tar.gz"
                             "087cy38qf1fsyri3wxymhxnnbg1sfvl5s0szggx9gnkk8xzvi370")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/abseil/abseil-cpp/archive/d38452e1ee03523a208362186fd42248ff2609f6.tar.gz"
                             "0dx8zscjwpggkdmcdija9wpl4ir0wp9wxc0rfsywprh343dfkayi")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/facebookincubator/gloo/archive/54cbae0d3a67fa890b4c3d9ee162b7860315e341.tar.gz"
                             "0h29ysi4rrycaszf33dpwsiibxhkkcv4hw99bvvxdjfvvdhr6231")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/Tessil/robin-map/archive/refs/tags/v1.3.0.tar.gz"
                             "0dkj9k4v257njzs8j87gybhz014nlbcg7w16xmblrzdgn39llhm8")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/grpc/grpc/archive/refs/tags/v1.78.0.tar.gz"
                             "1nf5lkd5hzlj9l48cbnz6km17c1kda0hlffib4rgil7jln8fgb72")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/llvm/llvm-project/archive/d3081aafc47eccba242ffc3cc43ecfcb545a51bb.tar.gz"
                             "07n7w52idf9377787hlc34f17bgrgcwckcjbm4j0fz864sb3yngk")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/openxla/stablehlo/archive/bdbe31e8a1a2f4884c29c1c685de36e74ba6a68d.zip"
                             "0bpf42b3qs1kc9l8117wci125lh799jdl3c80dh24wp0c9pzgf4q")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/openxla/shardy/archive/feb6d40598ed4d777bf83a9ef5c1e4147b94a96c.zip"
                             "18f0xv2a551lsh1lygwpvyba7pv14d8ysh466hfs6xkk1jbbdysx")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/triton-lang/triton/archive/9cdd0c375eb109e6cb071c4e7af7b090815e8769.tar.gz"
                             "08ji90z509px15rvzzlzh0nl0977snivs5spgpjnhac3a3bp5bdn")
   (jax-bazel-distdir-source "https://storage.googleapis.com/grpc-bazel-mirror/github.com/bazelbuild/rules_shell/releases/download/v0.3.0/rules_shell-v0.3.0.tar.gz"
                             "0lqcd91snq4v1bsy6dv433vhkwfy15gnasvx9j6wc7gwj4x4mkfq")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/bazel-toolchains/archive/8c717f8258cd5f6c7a45b97d974292755852b658.tar.gz"
                             "1ysmxbxjmacxhaiw3ys6phzni24c8269f0a33l8azz2pks2xsk19")
   (jax-bazel-distdir-source "https://storage.googleapis.com/grpc-bazel-mirror/github.com/bazelbuild/rules_java/releases/download/8.7.0/rules_java-8.7.0.tar.gz"
                             "1n3x70bxgd78b9wv72dkhpr4060krlrfbc7lv6fmfs8jsqvfsjal")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/google/benchmark/archive/f7547e29ccaed7b64ef4f7495ecfff1c9f6f3d03.tar.gz"
                             "0w668r4g145dwp0mmbvb1laj9ahmcc4zg03rj2qywjxgs7aa6b2m")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/apple_support/releases/download/1.24.5/apple_support.1.24.5.tar.gz"
                             "045gvzdx0spxvpfzs1snlxdjxzzgs0dgjdknf6myvwyghgwzrrhs")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/rules_swift/releases/download/1.18.0/rules_swift.1.18.0.tar.gz"
                             "1qiq70r5pldps212gb967j1cym86jsqs18a9mpw0f53sgiy0j0dv")
   (jax-bazel-distdir-source "https://storage.googleapis.com/grpc-bazel-mirror/github.com/bufbuild/protoc-gen-validate/archive/refs/tags/v1.2.1.zip"
                             "0iax58rj5xiippdmfd8475imixizdx4wcbx1wxmy11vb69wfjldb")
   (jax-bazel-distdir-source "https://storage.googleapis.com/grpc-bazel-mirror/github.com/bazelbuild/rules_proto/archive/refs/tags/7.0.2.tar.gz"
                             "1s11xwfif0j4rcw4qlqrw86wq7i35lj64q9xl332cvlsb6i68p0f")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/rules_go/releases/download/v0.34.0/rules_go-v0.34.0.zip"
                             "0rp34jl2mf6pdxyqg8l92vdqj6k5gfdwryknmps4zgfn7sjzrs8n")
   (jax-bazel-distdir-source "https://storage.googleapis.com/grpc-bazel-mirror/github.com/envoyproxy/data-plane-api/archive/4de3c74cf21a9958c1cf26d8993c55c6e0d28b49.tar.gz"
                             "0zrp3v1qp9mwp2zw6apl5xiylkp2d66ykqwhbpa3pd088ihlk2yd")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/google/googletest/archive/28e9d1f26771c6517c3b4be10254887673c940189.zip"
                             "0x19vv3i5xnms5q1y07wzkfl17lpd0n4p3ijx3yqwbr60wdcllzj")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/bazelbuild/rules_apple/releases/download/3.5.1/rules_apple.3.5.1.tar.gz"
                             "13bc4swy12f3bl6na05kr4q0ix6ivf8v2ahq4683cs28q6791pxl")
   (jax-bazel-distdir-source "https://storage.googleapis.com/grpc-bazel-mirror/github.com/googleapis/googleapis/archive/fe8ba054ad4f7eca946c2d14a63c3f07c0b586a0.tar.gz"
                             "1r33jj8yipxjgiarddcxr1yc5kmn98rwrjl9qxfx0fzn1bsg04q5")
   (jax-bazel-distdir-source "https://storage.googleapis.com/mirror.tensorflow.org/github.com/protocolbuffers/protobuf/archive/refs/tags/v6.31.1.zip"
                             "124d5vraywhw23nsdq6miryqvbw5s8623002nfkw6q5sa34vn2bf")
   (jax-bazel-distdir-source "https://storage.googleapis.com/grpc-bazel-mirror/github.com/googleapis/google-cloud-cpp/archive/refs/tags/v2.35.0.tar.gz"
                             "1akh01n8m314x9shclsvxbw3a40byc4p865hav9k5c2vkv7jisl1")
   (jax-bazel-distdir-source "https://mirror.bazel.build/github.com/bazelbuild/bazel-gazelle/releases/download/v0.37.0/bazel-gazelle-v0.37.0.tar.gz"
                             "1maqvz5sbv6w6pp1hmhnw4lribsfga1s5pwh81251c6q1ykgfsyp")))

(define jax-bazel-host-cpu-constraint
  (let ((system (or (%current-target-system) (%current-system))))
    (cond
     ((or (string=? system "x86_64-linux")
          (string=? system "i686-linux"))
      "@platforms//cpu:x86_64")
     ((string=? system "aarch64-linux")
      "@platforms//cpu:aarch64")
     ((string=? system "riscv64-linux")
      "@platforms//cpu:riscv64")
     (else
      "@platforms//cpu:x86_64"))))

(define jax-bazel-llvm-native-arch
  (let ((system (or (%current-target-system) (%current-system))))
    (cond
     ((or (string=? system "x86_64-linux")
          (string=? system "i686-linux"))
      "X86")
     ((string=? system "aarch64-linux")
      "AArch64")
     ((string=? system "riscv64-linux")
      "RISCV")
     (else
      "X86"))))

(define jax-bazel-llvm-native-triple
  (let ((system (or (%current-target-system) (%current-system))))
    (cond
     ((or (string=? system "x86_64-linux")
          (string=? system "i686-linux"))
      "x86_64-unknown-linux-gnu")
     ((string=? system "aarch64-linux")
      "aarch64-unknown-linux-gnu")
     ((string=? system "riscv64-linux")
      "riscv64-unknown-linux-gnu")
     (else
      "x86_64-unknown-linux-gnu"))))

(define python-jaxlib/wheel
  (package
    (name "python-jaxlib")
    (version "0.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jax-ml/jax")
             (commit (string-append "jax-v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "177il51783ja44gr1q7zp0lz8v39n20knlcq38jy5n3lblg67aj3"))
       (modules '((guix build utils)
                  (ice-9 textual-ports)
                  (srfi srfi-13)))
       (snippet
        '(begin
           (let* ((workspace (call-with-input-file "WORKSPACE" get-string-all))
                  (cc-toolchain-start
                   "load(\"@rules_ml_toolchain//cc/deps:cc_toolchain_deps.bzl\", \"cc_toolchain_deps\")")
                  (python-section-start "# Initialize hermetic Python")
                  (gpu-bootstrap-start
                   "load(\n    \"@rules_ml_toolchain//gpu/cuda:cuda_json_init_repository.bzl\",\n    \"cuda_json_init_repository\",\n)\n"))
             ;; Disable hermetic C/C++ toolchain bootstrap for CPU Guix builds.
             (let* ((start (string-contains workspace cc-toolchain-start))
                    (end (and start
                              (string-contains workspace
                                               python-section-start
                                               start))))
               (when (and start end)
                 (set! workspace
                       (string-append (substring workspace 0 start)
                                      (substring workspace end)))))
             ;; Drop CUDA/NCCL/NVSHMEM bootstrap block (tail section).
             (let ((start (string-contains workspace gpu-bootstrap-start)))
               (when start
                 (set! workspace
                       (string-append
                        (substring workspace 0 start)
                        "# GPU repository bootstrap disabled for Guix CPU build.\n"))))
             ;; Bazel 6 compatibility for this repository rule.
             (chmod "test_shard_count.bzl" #o644)
             (substitute* "test_shard_count.bzl"
               (("repository_ctx.getenv\\(")
                "repository_ctx.os.environ.get("))
             ;; CPU build: avoid unconditional CUDA redistributable version repo.
             (chmod "jaxlib/tools/BUILD.bazel" #o644)
             (substitute* "jaxlib/tools/BUILD.bazel"
               (("load\\(\"@cuda_cudart//:version\\.bzl\", cuda_major_version = \"VERSION\"\\)\n")
                "cuda_major_version = \"0\"\n"))
             ;; Resolve wheel builder binary in target configuration to avoid
             ;; missing exec-config py_binary wrapper at wheel-packaging time.
             (chmod "jaxlib/jax.bzl" #o644)
             (substitute* "jaxlib/jax.bzl"
               (("cfg = \"exec\",")
                "cfg = \"target\",")
               (("full_wheel_version = \\(WHEEL_VERSION \\+ WHEEL_VERSION_SUFFIX\\)")
                "full_wheel_version = WHEEL_VERSION")
               (("env\\[\"WHEEL_VERSION_SUFFIX\"\\] = WHEEL_VERSION_SUFFIX")
                "env[\"WHEEL_VERSION_SUFFIX\"] = \"\"")
               (("if not WHEEL_VERSION_SUFFIX:")
                "if True:"))
             ;; On riscv64 hosts, jaxlib/mosaic/gpu/custom_call.cc initializes
             ;; native LLVM targets but does not link the native target backend.
             ;; Ensure RISCV target symbols are available in libjax_common.so.
             (chmod "jaxlib/mosaic/gpu/BUILD" #o644)
             (substitute* "jaxlib/mosaic/gpu/BUILD"
               (("\"@llvm-project//llvm:OrcJIT\",")
                "\"@llvm-project//llvm:OrcJIT\",\n        \"@llvm-project//llvm:RISCVAsmParser\",\n        \"@llvm-project//llvm:RISCVCodeGen\","))
             (chmod "WORKSPACE" #o644)
             (call-with-output-file "WORKSPACE"
               (lambda (port)
                 (display workspace port))))))))
    (build-system bazel-build-system)
    (arguments
     (list
      #:tests? #f
      #:bazel bazel
      #:fetch-targets '(list "//jaxlib/tools:jaxlib_wheel")
      #:build-targets '(list "//jaxlib/tools:jaxlib_wheel")
      #:distdir-inputs jax-bazel-distdir-sources
      #:bazel-arguments
      #~(let* ((root (or (getenv "NIX_BUILD_TOP") (getcwd)))
               (python-version #$(version-major+minor
                                  (package-version
                                   (this-package-input "python"))))
               (python-repo-version
                (string-map (lambda (char)
                              (if (char=? char #\.) #\_ char))
                            python-version))
               (target-repo-name
                (string-append "python_" python-repo-version
                               "_x86_64-unknown-linux-gnu"))
               (host-repo-name
                (string-append "python_" python-repo-version "_host")))
          (list
           "--config=mkl_open_source_only"
           "--cxxopt=-Wno-dangling-reference"
           (string-append "--repo_env=HERMETIC_PYTHON_VERSION="
                          python-version)
           "--repo_env=ML_WHEEL_TYPE=release"
           (string-append "--override_repository=" target-repo-name "="
                          root "/" target-repo-name)
           (string-append "--override_repository=" host-repo-name "="
                          root "/" host-repo-name)
           (string-append "--override_repository=local_config_cuda="
                          root "/local_config_cuda")
           (string-append "--override_repository=local_config_rocm="
                          root "/local_config_rocm")
           (string-append "--override_repository=local_config_sycl="
                          root "/local_config_sycl")
           (string-append "--override_repository=rules_ml_toolchain="
                          #$(this-package-native-input "rules-ml-toolchain"))
           (string-append "--override_repository=host_platform="
                          root "/host_platform")
           (string-append "--override_repository=llvm-raw="
                          root "/llvm-raw")
           (string-append "--override_repository=pypi="
                          root "/pypi")
           (string-append "--override_repository=com_google_googleapis_imports="
                          root "/com_google_googleapis_imports")
           (string-append "--override_repository=xla="
                          root "/xla")))
      #:vendored-inputs-hash
      "1sdcy7ra3gqpl4ii65a7wvcyfg8i4rfxqbv3w37gzhfkpykdnc5s"
      #:bazel-configuration
      #~(let* ((root (or (getenv "NIX_BUILD_TOP") (getcwd)))
               (python-version #$(version-major+minor
                                  (package-version
                                   (this-package-input "python"))))
               (python-repo-version
                (string-map (lambda (char)
                              (if (char=? char #\.) #\_ char))
                            python-version))
               (target-repo-name
                (string-append "python_" python-repo-version
                               "_x86_64-unknown-linux-gnu"))
               (host-repo-name
                (string-append "python_" python-repo-version "_host"))
               (target-repo (string-append root "/" target-repo-name))
               (host-repo (string-append root "/" host-repo-name))
               (cuda-repo (string-append root "/local_config_cuda"))
               (rocm-repo (string-append root "/local_config_rocm"))
               (sycl-repo (string-append root "/local_config_sycl"))
               (python (string-append #$(this-package-input "python")
                                      "/bin/python3"))
               (prefix #$(this-package-input "python"))
               (numpy-site-packages
                (string-append #$(this-package-input "python-numpy")
                               "/lib/python" python-version
                               "/site-packages/numpy"))
               (pypi-repo (string-append root "/pypi"))
               (googleapis-imports-repo
                (string-append root "/com_google_googleapis_imports"))
               (host-platform-repo (string-append root "/host_platform"))
               (llvm-raw-repo (string-append root "/llvm-raw"))
               (llvm-raw-archive
                #$(this-package-native-input "llvm-project-source-archive"))
               (xla-repo (string-append root "/xla"))
               (xla-archive #$(this-package-native-input "xla-source-archive")))
          (let ((prepare-python-repo
                 (lambda (repo workspace-name)
                   (mkdir-p (string-append repo "/bin"))
                   (for-each (lambda (file)
                               (false-if-exception (delete-file file)))
                             (list (string-append repo "/python")
                                   (string-append repo "/bin/python3")
                                   (string-append repo "/STANDALONE_INTERPRETER")
                                   (string-append repo "/WORKSPACE")
                                   (string-append repo "/BUILD.bazel")))
                   (for-each (lambda (dir)
                               (let ((target (string-append repo "/" dir)))
                                 (false-if-exception (delete-file target))
                                 (symlink (string-append prefix "/" dir)
                                          target)))
                             '("lib" "include" "share"))
                   (copy-file python (string-append repo "/bin/python3"))
                   (chmod (string-append repo "/bin/python3") #o555)
                   (copy-file python (string-append repo "/python"))
                   (chmod (string-append repo "/python") #o555)
                   (call-with-output-file (string-append repo "/STANDALONE_INTERPRETER")
                     (lambda (port)
                       (format port "#!~a~%" (string-append repo "/bin/python3"))))
                   (chmod (string-append repo "/STANDALONE_INTERPRETER") #o555)
                   (call-with-output-file (string-append repo "/WORKSPACE")
                     (lambda (port)
                       (format port "workspace(name = \"~a\")~%" workspace-name)))
                   (call-with-output-file (string-append repo "/BUILD.bazel")
                     (lambda (port)
                       (display
                        (string-append
                         "load(\"@rules_cc//cc:cc_library.bzl\", \"cc_library\")\n"
                         "load(\"@rules_python//python:py_runtime.bzl\", \"py_runtime\")\n"
                         "load(\"@rules_python//python:py_runtime_pair.bzl\", \"py_runtime_pair\")\n"
                         "load(\"@rules_python//python/cc:py_cc_toolchain.bzl\", \"py_cc_toolchain\")\n"
                         "load(\"@rules_python//python/private:py_exec_tools_toolchain.bzl\", \"py_exec_tools_toolchain\")\n\n"
                         "package(default_visibility = [\"//visibility:public\"])\n\n"
                         "exports_files([\"python\", \"STANDALONE_INTERPRETER\"])\n\n"
                         "cc_library(\n"
                         "    name = \"_python_headers\",\n"
                         "    srcs = glob([\"include/**/*.h\"], allow_empty = True),\n"
                         "    includes = [\"include\", \"include/python" python-version "\"],\n"
                         ")\n\n"
                         "cc_library(\n"
                         "    name = \"_libpython\",\n"
                         "    hdrs = [\":_python_headers\"],\n"
                         "    srcs = glob([\"lib/libpython*.so*\", \"lib/libpython*.a\"], allow_empty = True),\n"
                         ")\n\n"
                         "py_runtime(\n"
                         "    name = \"_py3_runtime\",\n"
                         "    files = glob([\"bin/**\", \"lib/**\", \"include/**\", \"share/**\"], exclude = [\"lib/python*/site-packages/**\"], allow_empty = True),\n"
                         "    interpreter = \":python\",\n"
                         "    stub_shebang = \"#!" repo "/python\",\n"
                         "    python_version = \"PY3\",\n"
                         ")\n\n"
                         "py_runtime_pair(\n"
                         "    name = \"python_runtimes\",\n"
                         "    py2_runtime = None,\n"
                         "    py3_runtime = \":_py3_runtime\",\n"
                         ")\n\n"
                         "py_cc_toolchain(\n"
                         "    name = \"py_cc_toolchain\",\n"
                         "    headers = \":_python_headers\",\n"
                         "    libs = \":_libpython\",\n"
                         "    python_version = \"" python-version "\",\n"
                         ")\n\n"
                         "py_exec_tools_toolchain(\n"
                         "    name = \"py_exec_tools_toolchain\",\n"
                         "    precompiler = \"@rules_python//tools/precompiler:precompiler\",\n"
                         ")\n")
                        port))))))
            (prepare-python-repo target-repo target-repo-name)
            (prepare-python-repo host-repo host-repo-name))

          ;; Provide a stub SYCL configuration repository so XLA BUILD files
          ;; can load symbols without enabling SYCL.
          (mkdir-p (string-append sycl-repo "/sycl"))
          (call-with-output-file (string-append sycl-repo "/WORKSPACE")
            (lambda (port)
              (display "workspace(name = \"local_config_sycl\")\n" port)))
          (call-with-output-file (string-append sycl-repo "/BUILD.bazel")
            (lambda (port)
              (display "" port)))
          (call-with-output-file (string-append sycl-repo "/sycl/BUILD.bazel")
            (lambda (port)
              (display "" port)))
          (call-with-output-file (string-append sycl-repo "/sycl/build_defs.bzl")
            (lambda (port)
              (display "def if_sycl(if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def if_sycl_is_configured(if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def sycl_library(name, **_kwargs):\n    native.cc_library(name = name)\n" port)))

          ;; Provide stub CUDA/ROCm config repositories for CPU-only builds.
          (mkdir-p (string-append cuda-repo "/cuda"))
          (call-with-output-file (string-append cuda-repo "/WORKSPACE")
            (lambda (port)
              (display "workspace(name = \"local_config_cuda\")\n" port)))
          (call-with-output-file (string-append cuda-repo "/BUILD.bazel")
            (lambda (port)
              (display "load(\"@bazel_skylib//rules:common_settings.bzl\", \"bool_flag\", \"string_flag\")\n" port)
              (display "package(default_visibility = [\"//visibility:public\"])\n\n" port)
              (display "bool_flag(name = \"enable_cuda\", build_setting_default = False)\n" port)
              (display "config_setting(name = \"is_cuda_enabled\", flag_values = {\":enable_cuda\": \"True\"})\n" port)
              (display "string_flag(name = \"cuda_compiler\", build_setting_default = \"nvcc\", values = [\"clang\", \"nvcc\"])\n" port)
              (display "config_setting(name = \"is_cuda_compiler_clang\", flag_values = {\":cuda_compiler\": \"clang\"})\n" port)
              (display "config_setting(name = \"is_cuda_compiler_nvcc\", flag_values = {\":cuda_compiler\": \"nvcc\"})\n" port)))
          (call-with-output-file (string-append cuda-repo "/cuda/BUILD.bazel")
            (lambda (port)
              (display "load(\"@bazel_skylib//rules:common_settings.bzl\", \"bool_flag\")\n" port)
              (display "package(default_visibility = [\"//visibility:public\"])\n\n" port)
              (display "config_setting(name = \"using_config_cuda\", flag_values = {\"@local_config_cuda//:enable_cuda\": \"True\"})\n" port)
              (display "config_setting(name = \"using_clang\", flag_values = {\"@local_config_cuda//:cuda_compiler\": \"clang\"})\n" port)
              (display "config_setting(name = \"using_clang_opt\", flag_values = {\"compilation_mode\": \"opt\", \"@local_config_cuda//:cuda_compiler\": \"clang\"})\n" port)
              (display "config_setting(name = \"FALSE\", values = {\"define\": \"never_true=1\"})\n\n" port)
              (display "bool_flag(name = \"include_cuda_libs\", build_setting_default = False)\n" port)
              (display "bool_flag(name = \"override_include_cuda_libs\", build_setting_default = False)\n\n" port)
              (display "filegroup(name = \"build_defs_bzl\", srcs = [\"build_defs.bzl\"])\n" port)
              (display "cc_library(name = \"cuda\")\n" port)
              (display "cc_library(name = \"implicit_cuda_headers_dependency\")\n" port)
              (display "cc_library(name = \"cuda_headers\")\n" port)
              (display "cc_library(name = \"cudnn_header\")\n" port)
              (display "cc_library(name = \"cupti_headers\")\n" port)
              (display "cc_library(name = \"cupti_dsos\")\n" port)
              (display "cc_library(name = \"cuda_runtime\")\n" port)
              (display "cc_library(name = \"cuda-nvvm\")\n" port)
              (display "cc_library(name = \"nvptxcompiler\")\n" port)
              (display "cc_library(name = \"nvjitlink\")\n" port)
              (display "cc_library(name = \"cub_headers\")\n" port)
              (display "cc_library(name = \"runtime_fatbinary\")\n" port)
              (display "cc_library(name = \"runtime_nvlink\")\n" port)
              (display "cc_library(name = \"runtime_ptxas\")\n" port)
              (display "cc_library(name = \"runtime_nvdisasm\")\n" port)
              (display "cc_library(name = \"cuda_tools\")\n" port)
              (display "cc_library(name = \"cuda_tools_and_libs\")\n" port)))
          (call-with-output-file (string-append cuda-repo "/cuda/build_defs.bzl")
            (lambda (port)
              (display "load(\"@rules_cc//cc:cc_library.bzl\", \"cc_library\")\n\n" port)
              (display "def if_cuda(if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def if_cuda_is_configured(if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def is_cuda_configured():\n    return False\n\n" port)
              (display "def if_cuda_newer_than(wanted_ver, if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def cuda_default_copts():\n    return []\n\n" port)
              (display "def cuda_gpu_architectures():\n    return []\n\n" port)
              (display "def if_version_equal_or_greater_than(lib_version, dist_version, if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def cuda_library(copts = [], tags = [], deps = [], **kwargs):\n    cc_library(copts = copts, tags = tags + [\"cuda-only\"], deps = deps, **kwargs)\n\n" port)
              (display "def enable_cuda_flag(name, build_setting_default = False, enable_override = False):\n    native.bool_flag(name = name, build_setting_default = build_setting_default)\n\n" port)))

          (mkdir-p (string-append rocm-repo "/rocm"))
          (call-with-output-file (string-append rocm-repo "/WORKSPACE")
            (lambda (port)
              (display "workspace(name = \"local_config_rocm\")\n" port)))
          (call-with-output-file (string-append rocm-repo "/BUILD.bazel")
            (lambda (port)
              (display "package(default_visibility = [\"//visibility:public\"])\n" port)))
          (call-with-output-file (string-append rocm-repo "/rocm/BUILD.bazel")
            (lambda (port)
              (display "package(default_visibility = [\"//visibility:public\"])\n\n" port)
              (display "config_setting(name = \"using_hipcc\", values = {\"define\": \"using_rocm_hipcc=true\"})\n" port)
              (display "filegroup(name = \"build_defs_bzl\", srcs = [\"build_defs.bzl\"])\n" port)
              (display "cc_library(name = \"all_files\")\n" port)
              (display "cc_library(name = \"toolchain_data\")\n" port)
              (display "cc_library(name = \"rocm_headers\")\n" port)
              (display "cc_library(name = \"rocm_rpath\")\n" port)
              (display "cc_library(name = \"hip\")\n" port)
              (display "cc_library(name = \"hip_runtime\")\n" port)
              (display "cc_library(name = \"hipblas\")\n" port)
              (display "cc_library(name = \"hipblaslt\")\n" port)
              (display "cc_library(name = \"hipfft\")\n" port)
              (display "cc_library(name = \"hiprand\")\n" port)
              (display "cc_library(name = \"hipsolver\")\n" port)
              (display "cc_library(name = \"hipsparse\")\n" port)
              (display "cc_library(name = \"miopen\")\n" port)
              (display "cc_library(name = \"rccl\")\n" port)
              (display "cc_library(name = \"rocblas\")\n" port)
              (display "cc_library(name = \"rocsolver\")\n" port)
              (display "cc_library(name = \"rocprim\")\n" port)
              (display "cc_library(name = \"roctracer\")\n" port)
              (display "cc_library(name = \"rocprofiler-sdk\")\n" port)
              (display "cc_library(name = \"rocminfo\")\n" port)))
          (call-with-output-file (string-append rocm-repo "/rocm/build_defs.bzl")
            (lambda (port)
              (display "load(\"@rules_cc//cc:cc_library.bzl\", \"cc_library\")\n\n" port)
              (display "def if_rocm(if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def select_threshold(value, above_or_eq, threshold, below):\n    return below if value < threshold else above_or_eq\n\n" port)
              (display "def if_rocm_is_configured(if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def if_gpu_is_configured(if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def if_cuda_or_rocm(if_true, if_false = []):\n    return if_false\n\n" port)
              (display "def is_rocm_configured():\n    return False\n\n" port)
              (display "def rocm_library(copts = [], deps = [], **kwargs):\n    if \"@local_config_rocm//rocm:rocm_headers\" not in deps:\n        deps = deps + [\"@local_config_rocm//rocm:rocm_headers\"]\n    cc_library(copts = copts, deps = deps, **kwargs)\n\n" port)
              (display "def rocm_version_number():\n    return 0\n\n" port)
              (display "def get_rbe_amdgpu_pool(is_single_gpu = False):\n    return \"\"\n" port)))

          ;; Provide a local @pypi repository so wheel build-time deps come
          ;; from Guix inputs instead of network-fetched pip repositories.
          (mkdir-p pypi-repo)
          (call-with-output-file (string-append pypi-repo "/WORKSPACE")
            (lambda (port)
              (display "workspace(name = \"pypi\")\n" port)))
          (call-with-output-file (string-append pypi-repo "/requirements.bzl")
            (lambda (port)
              (display "def install_deps():\n    pass\n" port)))
          (call-with-output-file (string-append pypi-repo "/BUILD.bazel")
            (lambda (port)
              (display "package(default_visibility = [\"//visibility:public\"])\n"
                       port)))
          (for-each
           (lambda (package)
             (let ((dir (string-append pypi-repo "/" package)))
               (mkdir-p dir)
               (call-with-output-file (string-append dir "/BUILD.bazel")
                 (lambda (port)
                   (display
                    "package(default_visibility = [\"//visibility:public\"])\n"
                    port)
                   (format port "py_library(name = \"~a\")\n" package)))))
           '("absl_py"
             "build"
             "cloudpickle"
             "etils"
             "filelock"
             "flatbuffers"
             "hypothesis"
             "jaxlib"
             "libtpu"
             "matplotlib"
             "ml_dtypes"
             "opt_einsum"
             "pillow"
             "portpicker"
             "scipy"
             "setuptools"
             "tensorflow"
             "tensorstore"
             "wheel"
             "zstandard"))
          (let ((numpy-package-dir (string-append pypi-repo "/numpy")))
            (mkdir-p (string-append numpy-package-dir "/site-packages"))
            (false-if-exception
             (delete-file (string-append numpy-package-dir
                                         "/site-packages/numpy")))
            (symlink numpy-site-packages
                     (string-append numpy-package-dir "/site-packages/numpy"))
            (call-with-output-file (string-append numpy-package-dir "/BUILD.bazel")
              (lambda (port)
                (display
                 "package(default_visibility = [\"//visibility:public\"])\n\n"
                 port)
                (display "py_library(name = \"numpy\")\n\n" port)
                (display
                 "cc_library(\n    name = \"numpy_headers_2\",\n    hdrs = glob([\"site-packages/numpy/_core/include/**/*.h\"]),\n    strip_include_prefix = \"site-packages/numpy/_core/include\",\n)\n\n"
                 port)
                (display
                 "cc_library(\n    name = \"numpy_headers_1\",\n    hdrs = glob([\"site-packages/numpy/core/include/**/*.h\"]),\n    strip_include_prefix = \"site-packages/numpy/core/include\",\n)\n\n"
                 port)
                (display
                 "cc_library(\n    name = \"numpy_headers\",\n    deps = [\":numpy_headers_2\", \":numpy_headers_1\"],\n    hdrs = glob([\"site-packages/numpy/_core/include/**/*.h\"]) + glob([\"site-packages/numpy/core/include/**/*.h\"]),\n)\n"
                 port))))

          ;; Stub repository generated by googleapis WORKSPACE for optional
          ;; language-specific rules; all symbols are defined as no-op macros.
          (mkdir-p googleapis-imports-repo)
          (call-with-output-file (string-append googleapis-imports-repo "/WORKSPACE")
            (lambda (port)
              (display "workspace(name = \"com_google_googleapis_imports\")\n" port)))
          (call-with-output-file (string-append googleapis-imports-repo "/BUILD.bazel")
            (lambda (port)
              (display "exports_files([\"imports.bzl\"])\n" port)))
          (call-with-output-file (string-append googleapis-imports-repo "/imports.bzl")
            (lambda (port)
              (for-each
               (lambda (rule)
                 (format port "def ~a(**kwargs):~%    pass~%~%" rule))
               '("proto_library_with_info"
                 "moved_proto_library"
                 "java_proto_library"
                 "java_grpc_library"
                 "java_gapic_library"
                 "java_gapic_test"
                 "java_gapic_assembly_gradle_pkg"
                 "py_proto_library"
                 "py_grpc_library"
                 "py_gapic_library"
                 "py_test"
                 "py_gapic_assembly_pkg"
                 "py_import"
                 "go_proto_library"
                 "go_grpc_library"
                 "go_library"
                 "go_test"
                 "go_gapic_library"
                 "go_gapic_assembly_pkg"
                 "cc_proto_library"
                 "cc_grpc_library"
                 "cc_gapic_library"
                 "php_proto_library"
                 "php_grpc_library"
                 "php_gapic_library"
                 "php_gapic_assembly_pkg"
                 "nodejs_gapic_library"
                 "nodejs_gapic_assembly_pkg"
                 "ruby_proto_library"
                 "ruby_grpc_library"
                 "ruby_ads_gapic_library"
                 "ruby_cloud_gapic_library"
                 "ruby_gapic_assembly_pkg"
                 "csharp_proto_library"
                 "csharp_grpc_library"
                 "csharp_gapic_library"
                 "csharp_gapic_assembly_pkg"))))

          ;; Stub host platform repository for rules that expect @host_platform.
          (mkdir-p host-platform-repo)
          (call-with-output-file (string-append host-platform-repo "/WORKSPACE")
            (lambda (port)
              (display "workspace(name = \"host_platform\")\n" port)))
          (call-with-output-file (string-append host-platform-repo "/BUILD.bazel")
            (lambda (port)
              (display "exports_files([\"constraints.bzl\"])\n" port)))
          (call-with-output-file (string-append host-platform-repo "/constraints.bzl")
            (lambda (port)
              (display "HOST_CONSTRAINTS = [\n" port)
              (display (string-append "    \"" #$jax-bazel-host-cpu-constraint "\",\n") port)
              (display "    \"@platforms//os:linux\",\n" port)
              (display "]\n" port)))

          ;; Override LLVM with a locally patched repo for Bazel 6 compatibility.
          (unless (file-exists? llvm-raw-repo)
            (mkdir-p llvm-raw-repo)
            (invoke "tar" "xf" llvm-raw-archive "-C" llvm-raw-repo "--strip-components=1"))
          (call-with-output-file (string-append llvm-raw-repo "/WORKSPACE")
            (lambda (port)
              (display "workspace(name = \"llvm-raw\")\n" port)))
          (call-with-output-file (string-append llvm-raw-repo "/BUILD.bazel")
            (lambda (port)
              (display "exports_files([\"WORKSPACE\"])\n" port)))
          (substitute* (string-append llvm-raw-repo "/utils/bazel/configure.bzl")
            (("if entry\\.is_dir:")
             "if repository_ctx.execute([\"test\", \"-d\", str(entry)]).return_code == 0:"))
          ;; Bazel 6.5.0 defines linux_riscv64 with x86_64 constraints.
          ;; Keep LLVM native target defines aligned with the Guix host.
          (substitute* (string-append llvm-raw-repo
                                      "/utils/bazel/llvm-project-overlay/llvm/config.bzl")
            (("@bazel_tools//src/conditions:linux_riscv64\": native_arch_defines\\([^)]*\\),")
             (string-append "@bazel_tools//src/conditions:linux_riscv64\": native_arch_defines(\""
                            #$jax-bazel-llvm-native-arch "\", \""
                            #$jax-bazel-llvm-native-triple "\"),")))
          ;; LLVM's Bazel overlay still references the pre-0.1.0 rules_cc
          ;; compiler flag label.
          (substitute* (string-append llvm-raw-repo
                                      "/utils/bazel/llvm-project-overlay/llvm/BUILD.bazel")
            (("@rules_cc//cc/compiler:compiler")
             "@rules_cc//cc/private/toolchain:compiler"))
          (substitute* (string-append llvm-raw-repo
                                      "/utils/bazel/llvm-project-overlay/third-party/BUILD.bazel")
            ;; Avoid undeclared external LLVM compression repositories in our
            ;; offline build and keep optional compression support disabled.
            (("build_setting_default = True")
             "build_setting_default = False")
            (("^[[:space:]]*@llvm_zstd//:zstd,[[:space:]]*$")
             ""))

          ;; Provide a locally patched XLA repository to avoid optional GPU/SYCL
          ;; setup and Bazel 6-incompatible repository_ctx.getenv() calls.
          (unless (file-exists? xla-repo)
            (mkdir-p xla-repo)
            (invoke "tar" "xf" xla-archive "-C" xla-repo "--strip-components=1"))
          ;; XLA's tf_vendored() repository rule defaults _root to //:unused.
          ;; Ensure this label exists in our overridden checkout.
          (call-with-output-file (string-append xla-repo "/unused")
            (lambda (port)
              (display "" port)))
          (substitute* (string-append xla-repo "/third_party/remote_config/common.bzl")
            (("repository_ctx.getenv\\(")
             "repository_ctx.os.environ.get("))
          (substitute* (string-append xla-repo "/workspace2.bzl")
            (("load\\(\"@rules_ml_toolchain//gpu/sycl:sycl_configure\\.bzl\", \"sycl_configure\"\\)\n")
             "")
            (("load\\(\"@rules_ml_toolchain//gpu/sycl:sycl_init_repository\\.bzl\", \"sycl_init_repository\"\\)\n")
             "")
            (("^[[:space:]]*sycl_init_repository\\(\\)\n")
             "")
            (("^[[:space:]]*sycl_configure\\(name = \"local_config_sycl\"\\)\n")
             ""))
          ;; Avoid relying on /usr/bin/env in Bazel-generated py_binary wrappers.
          ;; Execute mpitrampoline generators with our explicitly overridden Python.
          (substitute* (string-append xla-repo "/third_party/mpitrampoline/mpitrampoline.BUILD")
            (("cmd = \"\\$\\(location :gen_decl\\)")
             (string-append "cmd = \"$(location @" host-repo-name
                            "//:python) $(location :gen_decl)"))
            (("cmd = \"\\$\\(location :gen_defn\\)")
             (string-append "cmd = \"$(location @" host-repo-name
                            "//:python) $(location :gen_defn)"))
            (("cmd = \"\\$\\(location :gen_init\\)")
             (string-append "cmd = \"$(location @" host-repo-name
                            "//:python) $(location :gen_init)"))
            (("tools = \\[\":gen_decl\"\\],")
             (string-append "tools = [\":gen_decl\", \"@" host-repo-name
                            "//:python\"],"))
            (("tools = \\[\":gen_defn\"\\],")
             (string-append "tools = [\":gen_defn\", \"@" host-repo-name
                            "//:python\"],"))
            (("tools = \\[\":gen_init\"\\],")
             (string-append "tools = [\":gen_init\", \"@" host-repo-name
                            "//:python\"],")))
          ;; GCC 14 rejects out-of-class member template definitions for this
          ;; enable_if non-type parameter pattern. Use return-type SFINAE.
          (substitute* (string-append xla-repo "/xla/tsl/concurrency/future.h")
            ;; Declarations.
            (("template <typename U = T, std::enable_if_t<internal::IsFuture<U>::value &&")
             "template <typename U = T>")
            (("^[[:space:]]*template <typename U = T,[[:space:]]*$")
             "template <typename U = T>\n")
            (("[[:space:]]*!is_move_only>\\* = nullptr>")
             "  std::enable_if_t<internal::IsFuture<U>::value && !is_move_only,")
            (("[[:space:]]*std::enable_if_t<internal::IsFuture<U>::value>\\* = nullptr>")
             "  std::enable_if_t<internal::IsFuture<U>::value,")
            (("Future<internal::future_type_t<typename U::value_type>> Flatten\\(\\) const&;")
             "                   Future<internal::future_type_t<typename U::value_type>>>\n  Flatten() const&;")
            (("Future<internal::future_type_t<typename U::value_type>> Flatten\\(\\) &&;")
             "                   Future<internal::future_type_t<typename U::value_type>>>\n  Flatten() &&;")
            ;; Definitions.
            (("template <typename U, std::enable_if_t<internal::IsFuture<U>::value &&")
             "template <typename U>")
            (("[[:space:]]*!Future<T>::is_move_only>\\*>")
             "[[nodiscard]] std::enable_if_t<internal::IsFuture<U>::value && !Future<T>::is_move_only,")
            (("template <typename U, std::enable_if_t<internal::IsFuture<U>::value>\\*>")
             "template <typename U>\n[[nodiscard]] std::enable_if_t<internal::IsFuture<U>::value,")
            (("\\[\\[nodiscard\\]\\] Future<internal::future_type_t<typename U::value_type>>")
             "                               Future<internal::future_type_t<typename U::value_type>>>"))
          ;; Clang-only flag not accepted by GCC.
          (substitute* (string-append xla-repo "/xla/codegen/intrinsic/cpp/cc_to_llvm_ir.bzl")
            (("\"-fno-experimental-sanitize-metadata=all\",")
             "")
            (("\" --fail_if_no_bitcode\"")
             "\"\"")
            (("\"//conditions:default\": \\[\":\" \\+ name \\+ \"_extract_bc\"\\],")
             "\"//conditions:default\": [\":\" + name + \"_empty_bc\"],")
            (("\"//conditions:default\": \\[\":\" \\+ out_o\\],")
             "\"//conditions:default\": [],")
            (("//xla/tsl:windows\",\\n            \\],")
             "//xla/tsl:windows\",\n                \"//xla/tsl:linux\",\n            ],"))
          ;; GCC 14: avoid ambiguous brace-init conversion to mhlo::PowOp::Adaptor.
          (substitute* (string-append xla-repo "/xla/codegen/emitters/transforms/expand_integer_power.cc")
            ((", \\{op->getOperands\\(\\)\\},")
             ", op->getOperands(),"))
          ;; XNNPACK code generators are py_binary wrappers with /usr/bin/env
          ;; shebangs. Force explicit Python in generated genrules.
          (let ((xnnpack-build-defs
                 (string-append root "/output/external/XNNPACK/ynnpack/build_defs.bzl")))
            (when (file-exists? xnnpack-build-defs)
              (substitute* xnnpack-build-defs
                (("cmd = \"\\$\\(location \" \\+ generator \\+ \"\\) \" \\+ \"\\$\\(location \" \\+ output_src \\+ \"\\) \" \\+ \"\\$\\(location \" \\+ output_hdr \\+ \"\\) \" \\+ \" \"\\.join\\(generator_args\\),")
                 (string-append
                  "cmd = \"" python " $(location \" + generator + \") \" + "
                  "\"$(location \" + output_src + \") \" + "
                  "\"$(location \" + output_hdr + \") \" + \" \".join(generator_args),")))))
          (substitute* (string-append xla-repo "/workspace0.bzl")
            (("load\\(\"@com_github_grpc_grpc//bazel:grpc_extra_deps\\.bzl\", \"grpc_extra_deps\"\\)\n")
             "load(\"@rules_java//java:rules_java_deps.bzl\", \"rules_java_dependencies\")\nload(\"@com_google_protobuf//:protobuf_deps.bzl\", \"protobuf_deps\")\n")
            (("^[[:space:]]*grpc_extra_deps\\(\\)\n")
             "    rules_java_dependencies()\n    protobuf_deps()\n")))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack-vendored-inputs 'prepare-python-repository-override
            (lambda _
              (let* ((root (or (getenv "NIX_BUILD_TOP") (getcwd)))
                     (python-version #$(version-major+minor
                                        (package-version
                                         (this-package-input "python"))))
                     (python-repo-version
                      (string-map (lambda (char)
                                    (if (char=? char #\.) #\_ char))
                                  python-version))
                     (target-repo-name
                      (string-append "python_" python-repo-version
                                     "_x86_64-unknown-linux-gnu"))
                     (host-repo-name
                      (string-append "python_" python-repo-version "_host"))
                     (target-repo (string-append root "/" target-repo-name))
                     (host-repo (string-append root "/" host-repo-name))
                     (cuda-repo (string-append root "/local_config_cuda"))
                     (rocm-repo (string-append root "/local_config_rocm"))
                     (sycl-repo (string-append root "/local_config_sycl"))
                     (python (string-append #$(this-package-input "python")
                                            "/bin/python3"))
                     (prefix #$(this-package-input "python"))
                     (numpy-site-packages
                      (string-append #$(this-package-input "python-numpy")
                                     "/lib/python" python-version
                                     "/site-packages/numpy"))
                     (pypi-repo (string-append root "/pypi"))
                     (googleapis-imports-repo
                      (string-append root "/com_google_googleapis_imports"))
                     (host-platform-repo (string-append root "/host_platform"))
                     (llvm-raw-repo (string-append root "/llvm-raw"))
                     (llvm-raw-archive
                      #$(this-package-native-input "llvm-project-source-archive"))
                     (xla-repo (string-append root "/xla"))
                     (xla-archive #$(this-package-native-input "xla-source-archive")))
                (let ((prepare-python-repo
                       (lambda (repo workspace-name)
                         (mkdir-p (string-append repo "/bin"))
                         (for-each (lambda (file)
                                     (false-if-exception (delete-file file)))
                                   (list (string-append repo "/python")
                                         (string-append repo "/bin/python3")
                                         (string-append repo "/STANDALONE_INTERPRETER")
                                         (string-append repo "/WORKSPACE")
                                         (string-append repo "/BUILD.bazel")))
                         (for-each (lambda (dir)
                                     (let ((target (string-append repo "/" dir)))
                                       (false-if-exception (delete-file target))
                                       (symlink (string-append prefix "/" dir)
                                                target)))
                                   '("lib" "include" "share"))
                         (copy-file python (string-append repo "/bin/python3"))
                         (chmod (string-append repo "/bin/python3") #o555)
                         (copy-file python (string-append repo "/python"))
                         (chmod (string-append repo "/python") #o555)
                         (call-with-output-file (string-append repo "/STANDALONE_INTERPRETER")
                           (lambda (port)
                             (format port "#!~a~%" (string-append repo "/bin/python3"))))
                         (chmod (string-append repo "/STANDALONE_INTERPRETER") #o555)
                         (call-with-output-file (string-append repo "/WORKSPACE")
                           (lambda (port)
                             (format port "workspace(name = \"~a\")~%" workspace-name)))
                         (call-with-output-file (string-append repo "/BUILD.bazel")
                           (lambda (port)
                             (display
                              (string-append
                               "load(\"@rules_cc//cc:cc_library.bzl\", \"cc_library\")\n"
                               "load(\"@rules_python//python:py_runtime.bzl\", \"py_runtime\")\n"
                               "load(\"@rules_python//python:py_runtime_pair.bzl\", \"py_runtime_pair\")\n"
                               "load(\"@rules_python//python/cc:py_cc_toolchain.bzl\", \"py_cc_toolchain\")\n"
                               "load(\"@rules_python//python/private:py_exec_tools_toolchain.bzl\", \"py_exec_tools_toolchain\")\n\n"
                               "package(default_visibility = [\"//visibility:public\"])\n\n"
                               "exports_files([\"python\", \"STANDALONE_INTERPRETER\"])\n\n"
                               "cc_library(\n"
                               "    name = \"_python_headers\",\n"
                               "    srcs = glob([\"include/**/*.h\"], allow_empty = True),\n"
                               "    includes = [\"include\", \"include/python" python-version "\"],\n"
                               ")\n\n"
                               "cc_library(\n"
                               "    name = \"_libpython\",\n"
                               "    hdrs = [\":_python_headers\"],\n"
                               "    srcs = glob([\"lib/libpython*.so*\", \"lib/libpython*.a\"], allow_empty = True),\n"
                               ")\n\n"
                               "py_runtime(\n"
                               "    name = \"_py3_runtime\",\n"
                               "    files = glob([\"bin/**\", \"lib/**\", \"include/**\", \"share/**\"], exclude = [\"lib/python*/site-packages/**\"], allow_empty = True),\n"
                               "    interpreter = \":python\",\n"
                               "    stub_shebang = \"#!" repo "/python\",\n"
                               "    python_version = \"PY3\",\n"
                               ")\n\n"
                               "py_runtime_pair(\n"
                               "    name = \"python_runtimes\",\n"
                               "    py2_runtime = None,\n"
                               "    py3_runtime = \":_py3_runtime\",\n"
                               ")\n\n"
                               "py_cc_toolchain(\n"
                               "    name = \"py_cc_toolchain\",\n"
                               "    headers = \":_python_headers\",\n"
                               "    libs = \":_libpython\",\n"
                               "    python_version = \"" python-version "\",\n"
                               ")\n\n"
                               "py_exec_tools_toolchain(\n"
                               "    name = \"py_exec_tools_toolchain\",\n"
                               "    precompiler = \"@rules_python//tools/precompiler:precompiler\",\n"
                               ")\n")
                              port))))))
                  (prepare-python-repo target-repo target-repo-name)
                  (prepare-python-repo host-repo host-repo-name))

                (mkdir-p (string-append sycl-repo "/sycl"))
                (call-with-output-file (string-append sycl-repo "/WORKSPACE")
                  (lambda (port)
                    (display "workspace(name = \"local_config_sycl\")\n" port)))
                (call-with-output-file (string-append sycl-repo "/BUILD.bazel")
                  (lambda (port)
                    (display "" port)))
                (call-with-output-file (string-append sycl-repo "/sycl/BUILD.bazel")
                  (lambda (port)
                    (display "" port)))
                (call-with-output-file (string-append sycl-repo "/sycl/build_defs.bzl")
                  (lambda (port)
                    (display "def if_sycl(if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def if_sycl_is_configured(if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def sycl_library(name, **_kwargs):\n    native.cc_library(name = name)\n" port)))

                (mkdir-p (string-append cuda-repo "/cuda"))
                (call-with-output-file (string-append cuda-repo "/WORKSPACE")
                  (lambda (port)
                    (display "workspace(name = \"local_config_cuda\")\n" port)))
                (call-with-output-file (string-append cuda-repo "/BUILD.bazel")
                  (lambda (port)
                    (display "load(\"@bazel_skylib//rules:common_settings.bzl\", \"bool_flag\", \"string_flag\")\n" port)
                    (display "package(default_visibility = [\"//visibility:public\"])\n\n" port)
                    (display "bool_flag(name = \"enable_cuda\", build_setting_default = False)\n" port)
                    (display "config_setting(name = \"is_cuda_enabled\", flag_values = {\":enable_cuda\": \"True\"})\n" port)
                    (display "string_flag(name = \"cuda_compiler\", build_setting_default = \"nvcc\", values = [\"clang\", \"nvcc\"])\n" port)
                    (display "config_setting(name = \"is_cuda_compiler_clang\", flag_values = {\":cuda_compiler\": \"clang\"})\n" port)
                    (display "config_setting(name = \"is_cuda_compiler_nvcc\", flag_values = {\":cuda_compiler\": \"nvcc\"})\n" port)))
                (call-with-output-file (string-append cuda-repo "/cuda/BUILD.bazel")
                  (lambda (port)
                    (display "load(\"@bazel_skylib//rules:common_settings.bzl\", \"bool_flag\")\n" port)
                    (display "package(default_visibility = [\"//visibility:public\"])\n\n" port)
                    (display "config_setting(name = \"using_config_cuda\", flag_values = {\"@local_config_cuda//:enable_cuda\": \"True\"})\n" port)
                    (display "config_setting(name = \"using_clang\", flag_values = {\"@local_config_cuda//:cuda_compiler\": \"clang\"})\n" port)
                    (display "config_setting(name = \"using_clang_opt\", flag_values = {\"compilation_mode\": \"opt\", \"@local_config_cuda//:cuda_compiler\": \"clang\"})\n" port)
                    (display "config_setting(name = \"FALSE\", values = {\"define\": \"never_true=1\"})\n\n" port)
                    (display "bool_flag(name = \"include_cuda_libs\", build_setting_default = False)\n" port)
                    (display "bool_flag(name = \"override_include_cuda_libs\", build_setting_default = False)\n\n" port)
                    (display "filegroup(name = \"build_defs_bzl\", srcs = [\"build_defs.bzl\"])\n" port)
                    (display "cc_library(name = \"cuda\")\n" port)
                    (display "cc_library(name = \"implicit_cuda_headers_dependency\")\n" port)
                    (display "cc_library(name = \"cuda_headers\")\n" port)
                    (display "cc_library(name = \"cudnn_header\")\n" port)
                    (display "cc_library(name = \"cupti_headers\")\n" port)
                    (display "cc_library(name = \"cupti_dsos\")\n" port)
                    (display "cc_library(name = \"cuda_runtime\")\n" port)
                    (display "cc_library(name = \"cuda-nvvm\")\n" port)
                    (display "cc_library(name = \"nvptxcompiler\")\n" port)
                    (display "cc_library(name = \"nvjitlink\")\n" port)
                    (display "cc_library(name = \"cub_headers\")\n" port)
                    (display "cc_library(name = \"runtime_fatbinary\")\n" port)
                    (display "cc_library(name = \"runtime_nvlink\")\n" port)
                    (display "cc_library(name = \"runtime_ptxas\")\n" port)
                    (display "cc_library(name = \"runtime_nvdisasm\")\n" port)
                    (display "cc_library(name = \"cuda_tools\")\n" port)
                    (display "cc_library(name = \"cuda_tools_and_libs\")\n" port)))
                (call-with-output-file (string-append cuda-repo "/cuda/build_defs.bzl")
                  (lambda (port)
                    (display "load(\"@rules_cc//cc:cc_library.bzl\", \"cc_library\")\n\n" port)
                    (display "def if_cuda(if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def if_cuda_is_configured(if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def is_cuda_configured():\n    return False\n\n" port)
                    (display "def if_cuda_newer_than(wanted_ver, if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def cuda_default_copts():\n    return []\n\n" port)
                    (display "def cuda_gpu_architectures():\n    return []\n\n" port)
                    (display "def if_version_equal_or_greater_than(lib_version, dist_version, if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def cuda_library(copts = [], tags = [], deps = [], **kwargs):\n    cc_library(copts = copts, tags = tags + [\"cuda-only\"], deps = deps, **kwargs)\n\n" port)
                    (display "def enable_cuda_flag(name, build_setting_default = False, enable_override = False):\n    native.bool_flag(name = name, build_setting_default = build_setting_default)\n\n" port)))

                (mkdir-p (string-append rocm-repo "/rocm"))
                (call-with-output-file (string-append rocm-repo "/WORKSPACE")
                  (lambda (port)
                    (display "workspace(name = \"local_config_rocm\")\n" port)))
                (call-with-output-file (string-append rocm-repo "/BUILD.bazel")
                  (lambda (port)
                    (display "package(default_visibility = [\"//visibility:public\"])\n" port)))
                (call-with-output-file (string-append rocm-repo "/rocm/BUILD.bazel")
                  (lambda (port)
                    (display "package(default_visibility = [\"//visibility:public\"])\n\n" port)
                    (display "config_setting(name = \"using_hipcc\", values = {\"define\": \"using_rocm_hipcc=true\"})\n" port)
                    (display "filegroup(name = \"build_defs_bzl\", srcs = [\"build_defs.bzl\"])\n" port)
                    (display "cc_library(name = \"all_files\")\n" port)
                    (display "cc_library(name = \"toolchain_data\")\n" port)
                    (display "cc_library(name = \"rocm_headers\")\n" port)
                    (display "cc_library(name = \"rocm_rpath\")\n" port)
                    (display "cc_library(name = \"hip\")\n" port)
                    (display "cc_library(name = \"hip_runtime\")\n" port)
                    (display "cc_library(name = \"hipblas\")\n" port)
                    (display "cc_library(name = \"hipblaslt\")\n" port)
                    (display "cc_library(name = \"hipfft\")\n" port)
                    (display "cc_library(name = \"hiprand\")\n" port)
                    (display "cc_library(name = \"hipsolver\")\n" port)
                    (display "cc_library(name = \"hipsparse\")\n" port)
                    (display "cc_library(name = \"miopen\")\n" port)
                    (display "cc_library(name = \"rccl\")\n" port)
                    (display "cc_library(name = \"rocblas\")\n" port)
                    (display "cc_library(name = \"rocsolver\")\n" port)
                    (display "cc_library(name = \"rocprim\")\n" port)
                    (display "cc_library(name = \"roctracer\")\n" port)
                    (display "cc_library(name = \"rocprofiler-sdk\")\n" port)
                    (display "cc_library(name = \"rocminfo\")\n" port)))
                (call-with-output-file (string-append rocm-repo "/rocm/build_defs.bzl")
                  (lambda (port)
                    (display "load(\"@rules_cc//cc:cc_library.bzl\", \"cc_library\")\n\n" port)
                    (display "def if_rocm(if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def select_threshold(value, above_or_eq, threshold, below):\n    return below if value < threshold else above_or_eq\n\n" port)
                    (display "def if_rocm_is_configured(if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def if_gpu_is_configured(if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def if_cuda_or_rocm(if_true, if_false = []):\n    return if_false\n\n" port)
                    (display "def is_rocm_configured():\n    return False\n\n" port)
                    (display "def rocm_library(copts = [], deps = [], **kwargs):\n    if \"@local_config_rocm//rocm:rocm_headers\" not in deps:\n        deps = deps + [\"@local_config_rocm//rocm:rocm_headers\"]\n    cc_library(copts = copts, deps = deps, **kwargs)\n\n" port)
                    (display "def rocm_version_number():\n    return 0\n\n" port)
                    (display "def get_rbe_amdgpu_pool(is_single_gpu = False):\n    return \"\"\n" port)))

                (mkdir-p pypi-repo)
                (call-with-output-file (string-append pypi-repo "/WORKSPACE")
                  (lambda (port)
                    (display "workspace(name = \"pypi\")\n" port)))
                (call-with-output-file (string-append pypi-repo "/requirements.bzl")
                  (lambda (port)
                    (display "def install_deps():\n    pass\n" port)))
                (call-with-output-file (string-append pypi-repo "/BUILD.bazel")
                  (lambda (port)
                    (display "package(default_visibility = [\"//visibility:public\"])\n"
                             port)))
                (for-each
                 (lambda (package)
                   (let ((dir (string-append pypi-repo "/" package)))
                     (mkdir-p dir)
                     (call-with-output-file (string-append dir "/BUILD.bazel")
                       (lambda (port)
                         (display
                          "package(default_visibility = [\"//visibility:public\"])\n"
                          port)
                         (format port "py_library(name = \"~a\")\n" package)))))
                 '("absl_py"
                   "build"
                   "cloudpickle"
                   "etils"
                   "filelock"
                   "flatbuffers"
                   "hypothesis"
                   "jaxlib"
                   "libtpu"
                   "matplotlib"
                   "ml_dtypes"
                   "opt_einsum"
                   "pillow"
                   "portpicker"
                   "scipy"
                   "setuptools"
                   "tensorflow"
                   "tensorstore"
                   "wheel"
                   "zstandard"))
                (let ((numpy-package-dir (string-append pypi-repo "/numpy")))
                  (mkdir-p (string-append numpy-package-dir "/site-packages"))
                  (false-if-exception
                   (delete-file (string-append numpy-package-dir
                                               "/site-packages/numpy")))
                  (symlink numpy-site-packages
                           (string-append numpy-package-dir "/site-packages/numpy"))
                  (call-with-output-file (string-append numpy-package-dir "/BUILD.bazel")
                    (lambda (port)
                      (display
                       "package(default_visibility = [\"//visibility:public\"])\n\n"
                       port)
                      (display "py_library(name = \"numpy\")\n\n" port)
                      (display
                       "cc_library(\n    name = \"numpy_headers_2\",\n    hdrs = glob([\"site-packages/numpy/_core/include/**/*.h\"]),\n    strip_include_prefix = \"site-packages/numpy/_core/include\",\n)\n\n"
                       port)
                      (display
                       "cc_library(\n    name = \"numpy_headers_1\",\n    hdrs = glob([\"site-packages/numpy/core/include/**/*.h\"]),\n    strip_include_prefix = \"site-packages/numpy/core/include\",\n)\n\n"
                       port)
                      (display
                       "cc_library(\n    name = \"numpy_headers\",\n    deps = [\":numpy_headers_2\", \":numpy_headers_1\"],\n    hdrs = glob([\"site-packages/numpy/_core/include/**/*.h\"]) + glob([\"site-packages/numpy/core/include/**/*.h\"]),\n)\n"
                       port))))

                (mkdir-p googleapis-imports-repo)
                (call-with-output-file (string-append googleapis-imports-repo "/WORKSPACE")
                  (lambda (port)
                    (display "workspace(name = \"com_google_googleapis_imports\")\n" port)))
                (call-with-output-file (string-append googleapis-imports-repo "/BUILD.bazel")
                  (lambda (port)
                    (display "exports_files([\"imports.bzl\"])\n" port)))
                (call-with-output-file (string-append googleapis-imports-repo "/imports.bzl")
                  (lambda (port)
                    (for-each
                     (lambda (rule)
                       (format port "def ~a(**kwargs):~%    pass~%~%" rule))
                     '("proto_library_with_info"
                       "moved_proto_library"
                       "java_proto_library"
                       "java_grpc_library"
                       "java_gapic_library"
                       "java_gapic_test"
                       "java_gapic_assembly_gradle_pkg"
                       "py_proto_library"
                       "py_grpc_library"
                       "py_gapic_library"
                       "py_test"
                       "py_gapic_assembly_pkg"
                       "py_import"
                       "go_proto_library"
                       "go_grpc_library"
                       "go_library"
                       "go_test"
                       "go_gapic_library"
                       "go_gapic_assembly_pkg"
                       "cc_proto_library"
                       "cc_grpc_library"
                       "cc_gapic_library"
                       "php_proto_library"
                       "php_grpc_library"
                       "php_gapic_library"
                       "php_gapic_assembly_pkg"
                       "nodejs_gapic_library"
                       "nodejs_gapic_assembly_pkg"
                       "ruby_proto_library"
                       "ruby_grpc_library"
                       "ruby_ads_gapic_library"
                       "ruby_cloud_gapic_library"
                       "ruby_gapic_assembly_pkg"
                       "csharp_proto_library"
                       "csharp_grpc_library"
                       "csharp_gapic_library"
                       "csharp_gapic_assembly_pkg"))))

                (mkdir-p host-platform-repo)
                (call-with-output-file (string-append host-platform-repo "/WORKSPACE")
                  (lambda (port)
                    (display "workspace(name = \"host_platform\")\n" port)))
                (call-with-output-file (string-append host-platform-repo "/BUILD.bazel")
                  (lambda (port)
                    (display "exports_files([\"constraints.bzl\"])\n" port)))
                (call-with-output-file (string-append host-platform-repo "/constraints.bzl")
                  (lambda (port)
                    (display "HOST_CONSTRAINTS = [\n" port)
                    (display (string-append "    \"" #$jax-bazel-host-cpu-constraint "\",\n") port)
                    (display "    \"@platforms//os:linux\",\n" port)
                    (display "]\n" port)))

                (unless (file-exists? llvm-raw-repo)
                  (mkdir-p llvm-raw-repo)
                  (invoke "tar" "xf" llvm-raw-archive "-C" llvm-raw-repo "--strip-components=1"))
                (call-with-output-file (string-append llvm-raw-repo "/WORKSPACE")
                  (lambda (port)
                    (display "workspace(name = \"llvm-raw\")\n" port)))
                (call-with-output-file (string-append llvm-raw-repo "/BUILD.bazel")
                  (lambda (port)
                    (display "exports_files([\"WORKSPACE\"])\n" port)))
                (substitute* (string-append llvm-raw-repo "/utils/bazel/configure.bzl")
                  (("if entry\\.is_dir:")
                   "if repository_ctx.execute([\"test\", \"-d\", str(entry)]).return_code == 0:"))
                (substitute* (string-append llvm-raw-repo
                                            "/utils/bazel/llvm-project-overlay/llvm/config.bzl")
                  (("@bazel_tools//src/conditions:linux_riscv64\": native_arch_defines\\([^)]*\\),")
                   (string-append "@bazel_tools//src/conditions:linux_riscv64\": native_arch_defines(\""
                                  #$jax-bazel-llvm-native-arch "\", \""
                                  #$jax-bazel-llvm-native-triple "\"),")))
                (substitute* (string-append llvm-raw-repo
                                            "/utils/bazel/llvm-project-overlay/llvm/BUILD.bazel")
                  (("@rules_cc//cc/compiler:compiler")
                   "@rules_cc//cc/private/toolchain:compiler"))
                (substitute* (string-append llvm-raw-repo
                                            "/utils/bazel/llvm-project-overlay/third-party/BUILD.bazel")
                  (("build_setting_default = True")
                   "build_setting_default = False")
                  (("^[[:space:]]*@llvm_zstd//:zstd,[[:space:]]*$")
                   ""))

                (unless (file-exists? xla-repo)
                  (mkdir-p xla-repo)
                  (invoke "tar" "xf" xla-archive "-C" xla-repo "--strip-components=1"))
                (call-with-output-file (string-append xla-repo "/unused")
                  (lambda (port)
                    (display "" port)))
                (substitute* (string-append xla-repo "/third_party/remote_config/common.bzl")
                  (("repository_ctx.getenv\\(")
                   "repository_ctx.os.environ.get("))
                (substitute* (string-append xla-repo "/workspace2.bzl")
                  (("load\\(\"@rules_ml_toolchain//gpu/sycl:sycl_configure\\.bzl\", \"sycl_configure\"\\)\n")
                   "")
                  (("load\\(\"@rules_ml_toolchain//gpu/sycl:sycl_init_repository\\.bzl\", \"sycl_init_repository\"\\)\n")
                   "")
                  (("^[[:space:]]*sycl_init_repository\\(\\)\n")
                   "")
                  (("^[[:space:]]*sycl_configure\\(name = \"local_config_sycl\"\\)\n")
                   ""))
                (substitute* (string-append xla-repo "/third_party/mpitrampoline/mpitrampoline.BUILD")
                  (("cmd = \"\\$\\(location :gen_decl\\)")
                   (string-append "cmd = \"$(location @" host-repo-name
                                  "//:python) $(location :gen_decl)"))
                  (("cmd = \"\\$\\(location :gen_defn\\)")
                   (string-append "cmd = \"$(location @" host-repo-name
                                  "//:python) $(location :gen_defn)"))
                  (("cmd = \"\\$\\(location :gen_init\\)")
                   (string-append "cmd = \"$(location @" host-repo-name
                                  "//:python) $(location :gen_init)"))
                  (("tools = \\[\":gen_decl\"\\],")
                   (string-append "tools = [\":gen_decl\", \"@" host-repo-name
                                  "//:python\"],"))
                  (("tools = \\[\":gen_defn\"\\],")
                   (string-append "tools = [\":gen_defn\", \"@" host-repo-name
                                  "//:python\"],"))
                  (("tools = \\[\":gen_init\"\\],")
                   (string-append "tools = [\":gen_init\", \"@" host-repo-name
                                  "//:python\"],")))
                (substitute* (string-append xla-repo "/xla/tsl/concurrency/future.h")
                  ;; Declarations.
                  (("template <typename U = T, std::enable_if_t<internal::IsFuture<U>::value &&")
                   "template <typename U = T>")
                  (("^[[:space:]]*template <typename U = T,[[:space:]]*$")
                   "template <typename U = T>\n")
                  (("[[:space:]]*!is_move_only>\\* = nullptr>")
                   "  std::enable_if_t<internal::IsFuture<U>::value && !is_move_only,")
                  (("[[:space:]]*std::enable_if_t<internal::IsFuture<U>::value>\\* = nullptr>")
                   "  std::enable_if_t<internal::IsFuture<U>::value,")
                  (("Future<internal::future_type_t<typename U::value_type>> Flatten\\(\\) const&;")
                   "                   Future<internal::future_type_t<typename U::value_type>>>\n  Flatten() const&;")
                  (("Future<internal::future_type_t<typename U::value_type>> Flatten\\(\\) &&;")
                   "                   Future<internal::future_type_t<typename U::value_type>>>\n  Flatten() &&;")
                  ;; Definitions.
                  (("template <typename U, std::enable_if_t<internal::IsFuture<U>::value &&")
                   "template <typename U>")
                  (("[[:space:]]*!Future<T>::is_move_only>\\*>")
                   "[[nodiscard]] std::enable_if_t<internal::IsFuture<U>::value && !Future<T>::is_move_only,")
                  (("template <typename U, std::enable_if_t<internal::IsFuture<U>::value>\\*>")
                   "template <typename U>\n[[nodiscard]] std::enable_if_t<internal::IsFuture<U>::value,")
                  (("\\[\\[nodiscard\\]\\] Future<internal::future_type_t<typename U::value_type>>")
                   "                               Future<internal::future_type_t<typename U::value_type>>>"))
                (substitute* (string-append xla-repo "/xla/codegen/intrinsic/cpp/cc_to_llvm_ir.bzl")
                  (("\"-fno-experimental-sanitize-metadata=all\",")
                   "")
                  (("\" --fail_if_no_bitcode\"")
                   "\"\"")
                  (("\"//conditions:default\": \\[\":\" \\+ name \\+ \"_extract_bc\"\\],")
                   "\"//conditions:default\": [\":\" + name + \"_empty_bc\"],")
                  (("\"//conditions:default\": \\[\":\" \\+ out_o\\],")
                   "\"//conditions:default\": [],")
                  (("//xla/tsl:windows\",\\n            \\],")
                   "//xla/tsl:windows\",\n                \"//xla/tsl:linux\",\n            ],"))
                (substitute* (string-append xla-repo "/xla/codegen/emitters/transforms/expand_integer_power.cc")
                  ((", \\{op->getOperands\\(\\)\\},")
                   ", op->getOperands(),"))
                (let ((xnnpack-build-defs
                       (string-append root "/output/external/XNNPACK/ynnpack/build_defs.bzl")))
                  (when (file-exists? xnnpack-build-defs)
                    (substitute* xnnpack-build-defs
                      (("cmd = \"\\$\\(location \" \\+ generator \\+ \"\\) \" \\+ \"\\$\\(location \" \\+ output_src \\+ \"\\) \" \\+ \"\\$\\(location \" \\+ output_hdr \\+ \"\\) \" \\+ \" \"\\.join\\(generator_args\\),")
                       (string-append
                        "cmd = \"" python " $(location \" + generator + \") \" + "
                        "\"$(location \" + output_src + \") \" + "
                        "\"$(location \" + output_hdr + \") \" + \" \".join(generator_args),")))))
                (substitute* "jaxlib/mlir/_mlir_libs/stubgen.bzl"
                  (("def py_stubgen\\(name, module, outs = None, stubgen = \"//jaxlib/mlir/_mlir_libs:stubgen\", normalize = \"//jaxlib/mlir/_mlir_libs:normalize_stubs\"\\):")
                   (string-append
                    "def py_stubgen(name, module, outs = None, "
                    "stubgen = \"//jaxlib/mlir/_mlir_libs:stubgen\", "
                    "normalize = \"//jaxlib/mlir/_mlir_libs:normalize_stubs\", "
                    "python = \"@" host-repo-name "//:python\"):"))
                  (("\\$\\(location \\{stubgen\\}\\) -m \\{module\\} -O \\$\\(RULEDIR\\)")
                   "$(location {python}) $(location {stubgen}) -m {module} -O $(RULEDIR)")
                  (("\\$\\(location \\{normalize\\}\\) --jaxlib-build \\$\\(OUTS\\)")
                   "$(location {python}) $(location {normalize}) --jaxlib-build $(OUTS)")
                  (("\"\"\"\\.format\\(module = module, stubgen = stubgen, normalize = normalize\\),")
                   "\"\"\".format(module = module, stubgen = stubgen, normalize = normalize, python = python),")
                  (("tools = \\[normalize, stubgen\\],")
                   "tools = [normalize, stubgen, python],"))
                ;; Resolve wheel builder binary in target configuration to avoid
                ;; missing exec-config py_binary wrapper at wheel-packaging time.
                (substitute* "jaxlib/jax.bzl"
                  (("cfg = \"exec\",")
                   "cfg = \"target\",")
                  (("full_wheel_version = \\(WHEEL_VERSION \\+ WHEEL_VERSION_SUFFIX\\)")
                   "full_wheel_version = WHEEL_VERSION")
                  (("env\\[\"WHEEL_VERSION_SUFFIX\"\\] = WHEEL_VERSION_SUFFIX")
                   "env[\"WHEEL_VERSION_SUFFIX\"] = \"\"")
                  (("if not WHEEL_VERSION_SUFFIX:")
                   "if True:"))
                (substitute* (string-append xla-repo "/workspace0.bzl")
                  (("load\\(\"@com_github_grpc_grpc//bazel:grpc_extra_deps\\.bzl\", \"grpc_extra_deps\"\\)\n")
                   "load(\"@rules_java//java:rules_java_deps.bzl\", \"rules_java_dependencies\")\nload(\"@com_google_protobuf//:protobuf_deps.bzl\", \"protobuf_deps\")\n")
                  (("^[[:space:]]*grpc_extra_deps\\(\\)\n")
                   "    rules_java_dependencies()\n    protobuf_deps()\n")))))
          (add-after 'build 'install-wheel
            (lambda _
              (let* ((root (or (getenv "NIX_BUILD_TOP") (getcwd)))
                     (search-dirs
                      (list "dist"
                            "bazel-bin"
                            "bazel-out"
                            (string-append root "/output/execroot/__main__/bazel-bin")
                            (string-append root "/output/execroot/__main__/bazel-out")
                            (string-append root "/output/bazel-bin")
                            (string-append root "/output/bazel-out")))
                     (wheels
                      (apply append
                             (map (lambda (dir)
                                    (if (file-exists? dir)
                                        (find-files dir "jaxlib-.*\\.whl$")
                                        '()))
                                  search-dirs)))
                     (wheel (and (pair? wheels) (car wheels))))
                (unless wheel
                  (error "jaxlib wheel not found"))
                (mkdir-p #$output)
                (install-file wheel #$output)))))))
    (inputs (list python))
    (propagated-inputs (list python-ml-dtypes-jax
                             python-numpy
                             python-scipy))
    (native-inputs
     `(("xla-source-archive"
        ,(origin
           (method url-fetch)
           (uri "https://storage.googleapis.com/mirror.tensorflow.org/github.com/openxla/xla/archive/3cc8846c10052cc1c32c4db87866eac4e4cdbccd.tar.gz")
           (file-name "xla-3cc8846c10052cc1c32c4db87866eac4e4cdbccd.tar.gz")
           (sha256
            (base32 "0hyi3xfm6dcc2zh6jzmz5ifchyv51ar7z4gcsbzksyghqc49lxb8"))))
       ("llvm-project-source-archive"
        ,(origin
           (method url-fetch)
           (uri "https://storage.googleapis.com/mirror.tensorflow.org/github.com/llvm/llvm-project/archive/d3081aafc47eccba242ffc3cc43ecfcb545a51bb.tar.gz")
           (file-name "llvm-project-d3081aafc47eccba242ffc3cc43ecfcb545a51bb.tar.gz")
           (sha256
            (base32 "07n7w52idf9377787hlc34f17bgrgcwckcjbm4j0fz864sb3yngk"))))
       ("rules-ml-toolchain"
        ,(origin
           (method git-fetch)
           (uri (git-reference
                 (url "https://github.com/google-ml-infra/rules_ml_toolchain")
                 (commit "de6fc6c38ea0368a198daa3f8c7cb829cc8db185")))
           (file-name (git-file-name "rules-ml-toolchain"
                                     "de6fc6c38ea0368a198daa3f8c7cb829cc8db185"))
           (sha256
            (base32 "0vd4zf9nx0n91zb0dwqv8frwb1lq7c5gf6q2cw9rn0sqrnbapiv4"))
           (modules '((guix build utils)))
           (snippet
            '(begin
               ;; Bazel 6 compatibility.
               (substitute* "cc/deps/cc_toolchain_deps.bzl"
                 (("load\\(\"@bazel_tools//tools/build_defs/repo:local.bzl\", \"new_local_repository\"\\)\n")
                  "")
                 (("(^[[:space:]]*)new_local_repository\\(" all indent)
                  (string-append indent "native.new_local_repository(")))
               (for-each
                (lambda (file)
                  (substitute* file
                    (("repository_ctx.getenv\\(")
                     "repository_ctx.os.environ.get(")))
                '("common/common.bzl"
                  "common/mirrored_http_archive.bzl"
                  "gpu/nvidia_common_rules.bzl"))))))
       ("python-pypa-build" ,python-pypa-build)
       ("python-setuptools" ,python-setuptools)
       ("python-wheel" ,python-wheel)))
    (home-page "https://github.com/jax-ml/jax")
    (synopsis "Differentiate, compile, and transform Numpy code")
    (description
     "JAX is Autograd and XLA, brought together for high-performance
numerical computing.  With its updated version of Autograd, JAX can
automatically differentiate native Python and NumPy functions.")
    (license license:asl2.0)))

(define python-jax-cuda13/wheels
  (package
    (inherit python-jaxlib/wheel)
    (name "python-jax-cuda13-wheels")
    (arguments
     (substitute-keyword-arguments (package-arguments python-jaxlib/wheel)
       ((#:fetch-targets fetch-targets #f)
        #~(list "//jaxlib/tools:jax_cuda13_pjrt_wheel"
                "//jaxlib/tools:jax_cuda13_plugin_wheel"))
       ((#:build-targets build-targets #f)
        #~(list "//jaxlib/tools:jax_cuda13_pjrt_wheel"
                "//jaxlib/tools:jax_cuda13_plugin_wheel"))
       ((#:vendored-inputs-hash hash)
        "0vravm3ndfglbq7l8z2pvwd9gdch1i18d36grmhhzipkchw791np")
       ((#:bazel-arguments bazel-arguments #f)
        #~(let* ((root (or (getenv "NIX_BUILD_TOP") (getcwd)))
                 (python-version #$(version-major+minor
                                    (package-version
                                     (this-package-input "python"))))
                 (python-repo-version
                  (string-map (lambda (char)
                                (if (char=? char #\.) #\_ char))
                              python-version))
                 (target-repo-name
                  (string-append "python_" python-repo-version
                                 "_x86_64-unknown-linux-gnu"))
                 (host-repo-name
                  (string-append "python_" python-repo-version "_host"))
                 (override
                  (lambda (name)
                    (string-append "--override_repository=" name "="
                                   root "/" name))))
            (list
             "--config=mkl_open_source_only"
             "--config=cuda13"
             "--config=cuda_clang_local"
             "--config=build_cuda_with_clang"
             "--@local_config_cuda//cuda:override_include_cuda_libs=true"
             "--//jaxlib/tools:add_pypi_cuda_wheel_deps=false"
             "--cxxopt=-Wno-dangling-reference"
             (string-append "--repo_env=HERMETIC_PYTHON_VERSION="
                            python-version)
             "--repo_env=ML_WHEEL_TYPE=release"
             "--repo_env=TF_NEED_CUDA=1"
             "--repo_env=TF_NCCL_USE_STUB=0"
             "--repo_env=HERMETIC_CUDA_VERSION=13.0.0"
             "--repo_env=HERMETIC_CUDA_COMPUTE_CAPABILITIES=sm_75,sm_80,sm_86,sm_89,sm_90,sm_100,compute_120"
             (string-append "--repo_env=CC="
                            #$(this-package-native-input "clang")
                            "/bin/clang")
             (string-append "--repo_env=CLANG_CUDA_COMPILER_PATH="
                            #$(this-package-native-input "clang")
                            "/bin/clang")
             (string-append "--override_repository=" target-repo-name "="
                            root "/" target-repo-name)
             (string-append "--override_repository=" host-repo-name "="
                            root "/" host-repo-name)
             (string-append "--override_repository=local_config_rocm="
                            root "/local_config_rocm")
             (string-append "--override_repository=local_config_sycl="
                            root "/local_config_sycl")
             (string-append "--override_repository=rules_ml_toolchain="
                            root "/rules_ml_toolchain")
             (string-append "--override_repository=host_platform="
                            root "/host_platform")
             (string-append "--override_repository=llvm-raw="
                            root "/llvm-raw")
             (string-append "--override_repository=pypi="
                            root "/pypi")
             (string-append
              "--override_repository=com_google_googleapis_imports="
              root "/com_google_googleapis_imports")
             (string-append "--override_repository=xla="
                            root "/xla")
             (override "cuda_cccl")
             (override "cuda_crt")
             (override "cuda_cublas")
             (override "cuda_cudart")
             (override "cuda_cudnn")
             (override "cuda_cufft")
             (override "cuda_cupti")
             (override "cuda_curand")
             (override "cuda_cusolver")
             (override "cuda_cusparse")
             (override "cuda_driver")
             (override "cuda_nccl")
             (override "cuda_nvcc")
             (override "cuda_nvdisasm")
             (override "cuda_nvjitlink")
             (override "cuda_nvml")
             (override "cuda_nvprune")
             (override "cuda_nvrtc")
             (override "cuda_nvtx")
             (override "cuda_nvvm")
             (override "cuda_profiler_api")
             (override "nvidia_nvshmem")
             (override "llvm_linux_aarch64")
             (override "llvm_linux_x86_64")
             (override "nccl_archive"))))
       ((#:bazel-configuration conf)
        #~(begin
            #$conf
            (use-modules (myguix build jax-cuda))
            (prepare-jax-cuda13-repositories
             #:root (or (getenv "NIX_BUILD_TOP") (getcwd))
             #:cuda #$(this-package-native-input "cuda-toolkit")
             #:cuda-nvvm #$(this-package-native-input "cuda-nvvm")
             #:cccl #$(this-package-native-input "cccl-source-archive")
             #:cudnn #$(this-package-native-input "cudnn")
             #:nccl #$(this-package-native-input "nccl")
             #:nvshmem #$(this-package-native-input "nvshmem")
             #:clang #$(this-package-native-input "clang")
             #:rules-ml-toolchain #$(this-package-native-input
                                      "rules-ml-toolchain")
             #:binutils #$(this-package-native-input "binutils"))))
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-after 'prepare-python-repository-override
                'configure-cuda-repositories
              (lambda _
                (use-modules (myguix build jax-cuda))
                (prepare-jax-cuda13-repositories
                 #:root (or (getenv "NIX_BUILD_TOP") (getcwd))
                 #:cuda #$(this-package-native-input "cuda-toolkit")
                 #:cuda-nvvm #$(this-package-native-input "cuda-nvvm")
                 #:cccl #$(this-package-native-input "cccl-source-archive")
                 #:cudnn #$(this-package-native-input "cudnn")
                 #:nccl #$(this-package-native-input "nccl")
                 #:nvshmem #$(this-package-native-input "nvshmem")
                 #:clang #$(this-package-native-input "clang")
                 #:rules-ml-toolchain #$(this-package-native-input
                                          "rules-ml-toolchain")
                 #:binutils #$(this-package-native-input "binutils"))))
            (replace 'install-wheel
              (lambda _
                (let* ((root (or (getenv "NIX_BUILD_TOP") (getcwd)))
                       (search-dirs
                        (list "dist"
                              "bazel-bin"
                              "bazel-out"
                              (string-append
                               root "/output/execroot/__main__/bazel-bin")
                              (string-append
                               root "/output/execroot/__main__/bazel-out")
                              (string-append root "/output/bazel-bin")
                              (string-append root "/output/bazel-out")))
                       (wheels
                        (apply append
                               (map (lambda (dir)
                                      (if (file-exists? dir)
                                          (find-files
                                           dir
                                           "jax_cuda13_(pjrt|plugin)-.*\\.whl$")
                                          '()))
                                    search-dirs))))
                  (unless wheels
                    (error "JAX CUDA wheels not found"))
                  (mkdir-p #$output)
                  (for-each (lambda (wheel)
                              (install-file wheel #$output))
                            wheels))))))))
    (native-inputs
     (modify-inputs (package-native-inputs python-jaxlib/wheel)
       (append
        (origin
          (method url-fetch)
          (uri "https://github.com/NVIDIA/cccl/releases/download/v3.2.0/cccl-src-v3.2.0.tar.gz")
          (file-name "cccl-source-archive")
          (sha256
           (base32 "11l0gw1s1bb9ylzs7bgd54wcd9h5vzzylx9amw35l7r083i6dkdm")))
        clang-21-cuda
        binutils
        cuda-toolkit
        cuda-nvvm
        cudnn
        nccl
        nvshmem)))))

(define-public python-jaxlib
  (package
    (inherit python-jaxlib/wheel)
    (source #f)
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'unpack)
          (replace 'build
            (lambda* (#:key inputs #:allow-other-keys)
              (mkdir-p "dist")
              (install-file
               (car (find-files (assoc-ref inputs "python-jaxlib")
                                "jaxlib-.*\\.whl$"))
                "dist"))))))
    (native-inputs (list python-jaxlib/wheel))))

(define (python-jax-cuda13-wheel-installer name wheel-pattern)
  (package
    (name name)
    (version (package-version python-jaxlib/wheel))
    (source #f)
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'unpack)
          (replace 'build
            (lambda* (#:key inputs #:allow-other-keys)
              (mkdir-p "dist")
              (install-file
               (car (find-files (assoc-ref inputs
                                           "python-jax-cuda13-wheels")
                                #$wheel-pattern))
               "dist")))
          (add-after 'install 'patch-rpaths
            (lambda* (#:key outputs inputs #:allow-other-keys)
              (define (lookup-input name)
                (or (assoc-ref inputs name)
                    (error "missing input" name (map car inputs))))
              (let* ((cuda (lookup-input "cuda-toolkit"))
                     (nvvm (lookup-input "cuda-nvvm"))
                     (cudnn (lookup-input "cudnn"))
                     (nccl (lookup-input "nccl"))
                     (nvshmem (lookup-input "nvshmem"))
                     (nvidia-driver (lookup-input "nvidia-driver"))
                     (gcc-lib (dirname (search-input-file
                                        inputs "lib/libstdc++.so.6")))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (rpath (string-append
                             "$ORIGIN:"
                             cuda "/lib:"
                             cuda "/lib64:"
                             nvvm "/nvvm/lib64:"
                             cudnn "/lib:"
                             nccl "/lib:"
                             nvshmem "/lib:"
                             nvidia-driver "/lib:"
                             gcc-lib ":"
                             (dirname ld.so))))
                (for-each
                 (lambda (file)
                   (invoke "patchelf" "--set-rpath" rpath file))
                 (find-files (assoc-ref outputs "out") "\\.so$"))
                (let* ((site-packages
                        (car (find-files (string-append
                                          (assoc-ref outputs "out") "/lib")
                                         "^site-packages$"
                                         #:directories? #t)))
                       (nvidia-cu13 (string-append site-packages
                                                   "/nvidia/cu13"))
                       (nvvm-link (string-append nvidia-cu13 "/nvvm")))
                  (mkdir-p nvidia-cu13)
                  (unless (file-exists? nvvm-link)
                    (symlink (string-append nvvm "/nvvm") nvvm-link)))))))))
    (native-inputs (list patchelf
                         python-jax-cuda13/wheels
                         cuda-toolkit
                         cuda-nvvm
                         cudnn
                         nccl
                         nvshmem
                         nvidia-driver
                         `(,gcc "lib")))
    (propagated-inputs
     (list cuda-toolkit
           cuda-nvvm
           cudnn
           nccl
           nvshmem
           nvidia-driver))
    (home-page "https://github.com/jax-ml/jax")
    (synopsis "JAX CUDA 13 wheel component")
    (description "This package installs a CUDA 13 component wheel built from
the JAX source tree.")
    (license license:asl2.0)))

(define-public python-jax-cuda13-pjrt
  (python-jax-cuda13-wheel-installer
   "python-jax-cuda13-pjrt"
   "jax_cuda13_pjrt-.*\\.whl$"))

(define-public python-jax-cuda13-plugin
  (package
    (inherit
     (python-jax-cuda13-wheel-installer
      "python-jax-cuda13-plugin"
      "jax_cuda13_plugin-.*\\.whl$"))
    (propagated-inputs
     (list python-jax-cuda13-pjrt
           cuda-toolkit
           cuda-nvvm
           cudnn
           nccl
           nvshmem
           nvidia-driver))))

(define-public python-jaxlib-cuda
  (package
    (inherit python-jaxlib)
    (name "python-jaxlib-cuda")
    (propagated-inputs
     (append (package-propagated-inputs python-jaxlib)
             `(("python-jax-cuda13-plugin" ,python-jax-cuda13-plugin))))))

;; Keep in sync with jaxlib above.
(define-public python-jax
  (package
    (name "python-jax")
    (version "0.9.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "jax" version))
       (sha256
        (base32 "0q83yczlp8k1r5qw1jz03yy3jf6gl1d0j6w0v6qz14p1gr3q46yf"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-jaxlib
                             python-ml-dtypes-jax
                             python-numpy
                             python-opt-einsum
                             python-scipy))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/jax-ml/jax")
    (synopsis "Differentiate, compile, and transform Numpy code")
    (description
     "JAX is Autograd and XLA, brought together for high-performance
numerical computing.  With its updated version of Autograd, JAX can
automatically differentiate native Python and NumPy functions.")
    (license license:asl2.0)))

(define-public python-jax-cuda
  (package
    (inherit python-jax)
    (name "python-jax-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs python-jax)
                         (replace "python-jaxlib" python-jaxlib-cuda)))))

(define-public python-chex
  (package
    (name "python-chex")
    (version "0.1.91")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "chex" version))
       (sha256
        (base32 "0xlzvnavsbcrzjv1z6ppmpy3g0x68452n8n0p02skb8m2i97ldk5"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-k"
              (string-append
               "not test_assert_tree_is_on_device"
               " and not test_assert_tree_is_on_host"
               " and not test_assert_tree_is_sharded"))))
    (propagated-inputs (list python-absl-py
                             python-jax
                             python-jaxlib
                             python-numpy
                             python-toolz
                             python-typing-extensions))
    (native-inputs (list python-cloudpickle
                         python-dm-tree
                         python-flit-core
                         python-pytest))
    (home-page "https://github.com/deepmind/chex")
    (synopsis "Chex: Testing made fun, in JAX!")
    (description
     "Chex is a library of utilities for helping to write
reliable JAX code.  This includes utils to help:

@itemize
@item Instrument your code (e.g. assertions)
@item Debug (e.g. transforming @code{pmaps} in @code{vmaps} within a
  context manager).
@item Test JAX code across many @code{variants} (e.g. jitted vs
  non-jitted).
@end itemize
")
    (license license:asl2.0)))

(define-public python-chex-cuda
  (package
    (inherit python-chex)
    (name "python-chex-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs python-chex)
                         (replace "python-jax" python-jax-cuda)
                         (replace "python-jaxlib" python-jaxlib-cuda)))))

(define-public python-optax
  (package
    (name "python-optax")
    (version "0.2.8")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "optax" version))
       (sha256
        (base32 "1c7h1asl70qzk040jqc0lk8mfk9v2ysg366pljxfxhvg0qsmn8jv"))))
    (build-system pyproject-build-system)
    ;; Tests require haiku, tensorflow, and flax, but flax needs
    ;; optax.
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-absl-py python-chex python-jax
                             python-jaxlib python-numpy))
    (native-inputs (list python-dm-tree python-flit-core python-pytest))
    (home-page "https://github.com/google-deepmind/optax/")
    (synopsis "Gradient processing and optimization library for JAX")
    (description "Optax is a gradient processing and optimization
library for JAX.")
    (license license:asl2.0)))

(define-public python-optax-cuda
  (package
    (inherit python-optax)
    (name "python-optax-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs python-optax)
                         (replace "python-chex" python-chex-cuda)
                         (replace "python-jax" python-jax-cuda)
                         (replace "python-jaxlib" python-jaxlib-cuda)))))

(define-public python-orbax-checkpoint
  (package
    (name "python-orbax-checkpoint")
    (version "0.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "orbax_checkpoint" version))
       (sha256
        (base32 "0sd7aidnbxsr6wm6hm7yxf55gmjxy22ds4x8n3wxwjsi307p6cvj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Tests require flax, but flax needs orbax.
      #:tests? #f))
    (propagated-inputs (list python-absl-py
                             python-aiofiles
                             python-etils
                             python-humanize
                             python-jax
                             python-msgpack
                             python-nest-asyncio
                             python-numpy
                             python-prometheus-client
                             python-protobuf
                             python-psutil
                             python-pyyaml
                             python-simplejson
                             python-tensorstore
                             python-typing-extensions
                             python-uvloop))
    (native-inputs (list python-flit-core))
    (home-page "https://github.com/google/orbax")
    (synopsis "Utility libraries for JAX users")
    (description
     "Orbax is a namespace providing common utility
libraries for JAX users.  Orbax also includes a serialization library
for JAX users, enabling the exporting of JAX models to the TensorFlow
SavedModel format.")
    (license license:asl2.0)))

(define-public python-orbax-checkpoint-cuda
  (package
    (inherit python-orbax-checkpoint)
    (name "python-orbax-checkpoint-cuda")
    (propagated-inputs
     (modify-inputs (package-propagated-inputs python-orbax-checkpoint)
       (replace "python-jax" python-jax-cuda)))))

(define-public python-treescope
  (package
    (name "python-treescope")
    (version "0.1.10")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "treescope" version))
       (sha256
        (base32 "15ga4w6wawii0baick2mqaypknm0cf0kw08mcxqxicjaydb4dxr0"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; The sdist does not include tests.
      #:tests? #f))
    (propagated-inputs (list python-numpy))
    (native-inputs (list python-flit-core))
    (home-page "https://github.com/google-deepmind/treescope")
    (synopsis "Interactive HTML pretty-printer for ML research")
    (description
     "Treescope is an interactive HTML pretty-printer for machine
learning research in IPython notebooks.")
    (license license:asl2.0)))

(define-public python-flax
  (package
    (name "python-flax")
    (version "0.12.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/flax")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rfw0gkac2qiyg4n5j3588jqbp81laan33cm1dy1ysp2kzgxrmsr"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags '(list "tests"
                          ;; We don't have tensorboard
                          "--ignore=tests/tensorboard_test.py"
                          ;; This imports tensorflow at collection time.
                          "--ignore=tests/io_test.py"
                          ;; These tests are failing bacause flax might only work
                          ;; on CPUs that have AVX support.
                          "--ignore=tests/serialization_test.py"
                          "--ignore=tests/linen/linen_test.py"
                          "--ignore=tests/linen/linen_recurrent_test.py"
                          "--ignore=tests/linen/linen_dtypes_test.py"
                          ;; These tests try to use a fixed number of CPUs that may
                          ;; exceed the number of CPUs available at build time.
                          "--ignore=tests/jax_utils_test.py"
                          ;; This test assumes a 2x2 local-device mesh.
                          "--deselect=tests/nnx/bridge/module_test.py::TestBridgeModule::test_metadata")
      #:phases '(modify-phases %standard-phases
                  (add-after 'unpack 'ignore-deprecations
                    (lambda _
                      (substitute* "pyproject.toml"
                        (("\"error\",")
                         "")))))))
    (propagated-inputs (list python-einops
                             python-jax
                             python-optax
                             python-orbax-checkpoint
                             python-msgpack
                             python-numpy
                             python-pyyaml
                             python-rich
                             python-tensorstore
                             python-treescope
                             python-typing-extensions))
    (native-inputs (list opencv
                         python-cloudpickle
                         python-nbstripout
                         python-ml-collections
                         python-mypy
                         python-pytorch
                         python-pytest
                         python-pytest-cov
                         python-pytest-xdist
                         python-setuptools-scm
                         python-tensorflow))
    (home-page "https://github.com/google/flax")
    (synopsis "Neural network library for JAX designed for flexibility")
    (description "Flax is a neural network library for JAX that is
designed for flexibility.")
    (license license:asl2.0)))

(define-public python-flax-cuda
  (package
    (inherit python-flax)
    (name "python-flax-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs python-flax)
                         (replace "python-jax" python-jax-cuda)
                         (replace "python-optax" python-optax-cuda)
                         (replace "python-orbax-checkpoint"
                                  python-orbax-checkpoint-cuda)))
    (native-inputs (modify-inputs (package-native-inputs python-flax)
                     (delete "python-tensorflow")
                     (replace "python-pytorch" python-pytorch-cuda)))))

(define-public gloo-cuda
  (let ((version "0.0.0")
        (commit "c7b7b022c124d9643957d9bd55f57ac59fce8fa2")
        (revision "20250117"))
    (package
      (name "gloo-cuda")
      (version (git-version version revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/facebookincubator/gloo")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0xsp2m2if3g85l0c3cx9l0j3kz36j3kbmz9mai6kchdhrs13r7d5"))
         (patches (myguix-patches
                   "gloo-cuda-cpp-standard.patch"))))
      (build-system cmake-build-system)
      (native-inputs (list googletest))
      (inputs (modify-inputs (package-inputs gloo)
                (replace "openssl" openssl-1.1)
                (append cuda-toolkit nccl)))
      (arguments
       (substitute-keyword-arguments (package-arguments gloo)
         ((#:configure-flags flags
           ''())
          #~(append (list "-DUSE_CUDA=ON" "-DCUDA_ARCH_NAME=All")
                    #$flags))))
      (synopsis "Collective communications library")
      (description
       "Gloo is a collective communications library.  It comes with a
number of collective algorithms useful for machine learning applications.
These include a barrier, broadcast, and allreduce.

Note: This package provides NVIDIA GPU support.")
      (home-page "https://github.com/facebookincubator/gloo")
      (license license:bsd-3))))

(define-public tensorpipe-cuda
  (let ((commit "af0118d13e52f5a08841464a768e01a0bf3e3075")
        (revision "20250815"))
    (package
      (name "tensorpipe-cuda")
      (version (git-version "0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/pytorch/tensorpipe")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0p3zvyplvrfdci0qaxxldi9qpgs956w7y55gv0i6vi6ay1hiyrjz"))
         (modules '((guix build utils)))
         (snippet '(delete-file-recursively "third_party"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:configure-flags ''("-DBUILD_SHARED_LIBS=ON" "-DTP_USE_CUDA=ON")
        ;; There are no tests
        #:tests? #f))
      (inputs (list cuda-toolkit libuv))
      (native-inputs (list googletest pkg-config pybind11 libnop))
      (home-page "https://github.com/pytorch/tensorpipe")
      (synopsis "Tensor-aware point-to-point communication primitive for
machine learning")
      (description
       "TensorPipe provides a tensor-aware channel to transfer
rich objects from one process to another while using the fastest transport for
the tensors contained therein.")
      (license license:bsd-3))))

(define-public dlpack
  (@ (myguix packages nvidia) dlpack))

(define %python-pytorch-version
  "2.10.0")

(define %python-pytorch-cuda-src
  (origin
    (method git-fetch)
    (uri (git-reference (url "https://github.com/pytorch/pytorch")
                        (commit (string-append "v" %python-pytorch-version))
                        (recursive? #t)))
    (file-name (git-file-name "python-pytorch" %python-pytorch-version))
    (sha256 (base32 "056pq9c4pvn50isivdxyk0kgxbnljr5lqq54chny77a2f0n9ka24"))
    (patches (myguix-patches
              "python-pytorch-system-libraries.patch"
              "python-pytorch-runpath.patch"
              "python-pytorch-without-kineto.patch"
              "python-pytorch-fix-codegen.patch"))
    (modules '((guix build utils)))
    (snippet '(begin
                ;; Bundled or unused code
                (for-each (lambda (dir)
                            (when (file-exists? dir)
                              (delete-file-recursively dir)))
                          '("android"
                            "aten/src/ATen/native/quantized/cpu/qnnpack"
                            "caffe2/mobile/contrib/libopencl-stub"
                            "caffe2/mobile/contrib/libvulkan-stub"))

                ;; Autogenerated files
                (for-each delete-file
                          '("aten/src/ATen/nnapi/nnapi_wrapper.cpp"
                            "aten/src/ATen/nnapi/nnapi_wrapper.h"
                            ;; These files contain just lists of floating point values and
                            ;; might be as well hand-written.
                            ;; "test/cpp/api/init_baseline.h"
                            ;; "test/cpp/api/optim_baseline.h"
                            "test/mobile/test_upgrader_bytecode_table_example.cpp"
                            "torch/csrc/jit/mobile/upgrader_mobile.cpp"
                            "torch/csrc/jit/runtime/decomposition_registry_util.cpp"
                            "torch/csrc/jit/runtime/serialized_shape_function_registry.cpp"
                            "torch/csrc/jit/tensorexpr/external_functions_codegen.cpp"
                            "torch/csrc/jit/serialization/mobile_bytecode_generated.h"))
                (delete-file-recursively ".github")))))

;; Just re-export $LIBRARY_PATH as $LD_LIBRARY_PATH and torch.cuda.is_available() will return True.
(define-public python-pytorch-cuda
  (package
    (inherit python-pytorch)
    (source
     %python-pytorch-cuda-src)
    (name "python-pytorch-cuda")
    (arguments
     (substitute-keyword-arguments (package-arguments python-pytorch)
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-after 'cmake-patches 'cuda-cmake-patches
              (lambda* (#:key inputs #:allow-other-keys)
                ;; Keep the flatc used for regenerated sources aligned with
                ;; the headers used while compiling them.
                (substitute* "cmake/FlatBuffers.cmake"
                  (("set\\(FlatBuffers_Include \\$\\{PROJECT_SOURCE_DIR\\}/third_party/flatbuffers/include\\)")
                   (string-append
                    "set(FlatBuffers_Include "
                    (dirname
                     (search-input-directory inputs
                                             "include/flatbuffers"))
                    ")")))
                ;; XXX: Currently nvidia-cudnn-frontend doesn't install CMake
                ;; configuration files, we must add unbundled nlohmann-json.
                ;; Additionally, it won't work without CUDNN_INCLUDE_DIR.
                (substitute* "cmake/Dependencies.cmake"
                  (("set\\(CUDNN_FRONTEND_INCLUDE_DIR.*$")
                   (format #f
                    "set(CUDNN_FRONTEND_INCLUDE_DIR ~a/include)
  target_include_directories(torch::cudnn INTERFACE
      ${CUDNN_INCLUDE_DIR} ${~a/include}
  )~%"
                    #$(this-package-input "cudnn-frontend")
                    #$(this-package-input "nlohmann-json"))))
                (substitute* "aten/src/ATen/CMakeLists.txt"
                  ;; XXX: Link the right include dir for cutlass-headers.
                  (("\\$\\{CMAKE_CURRENT_SOURCE_DIR\\}/\\.\\./\\.\\./\\.\\./third_party/cutlass/include")
                   (string-append #$(this-package-input "cutlass-headers")
                                  "/include"))
                  ;; XXX: Link the right include dir for cutlass-tools.
                  (("\\$\\{CMAKE_CURRENT_SOURCE_DIR\\}/\\.\\./\\.\\./\\.\\./third_party/cutlass/tools/util/include")
                   (string-append #$(this-package-input "cutlass-tools")
                                  "/tools/util/include")))
                ;; Make _get_ld_library_path look for LIBRARY_PATH, which is the
                ;; environment variable used by Guix to manage library paths.
                (substitute* "torch/_inductor/compile_worker/subproc_pool.py"
                  (("os\\.environ\\.get\\(\"LD_LIBRARY_PATH\"")
                   "os.environ.get(\"LIBRARY_PATH\""))
                (substitute* "torch/utils/cpp_extension.py"
                  (("LD_LIBRARY_PATH")
                   "LIBRARY_PATH"))
                ;; XXX: Not linking gtest+gtest_main breaks compilation
                (substitute* '("c10/cuda/test/CMakeLists.txt"
                               "caffe2/CMakeLists.txt")
                  (("target_link_libraries\\((.* gtest_main)\\)" all content)
                   (format #f "target_link_libraries(~a gtest)" content)))))
            (add-after 'cuda-cmake-patches 'fix-fmt-compatibility
              (lambda _
                ;; XXX: PyTorch 2.8.0 is incompatible with fmt 9.1.0 due to
                ;; stricter constexpr requirements in FMT_COMPILE macro.
                ;; Remove FMT_COMPILE usage where it causes issues.
                (substitute* "torch/csrc/distributed/c10d/TraceUtils.h"
                  (("fmt::format\\(FMT_COMPILE\\(\"([^\"]+)\"\\)" _ fmt-string)
                   (string-append "fmt::format(\"" fmt-string "\""))
                  (("constexpr auto TB_FMT_CSTR = FMT_COMPILE\\(\"([^\"]+)\"\\)"
                    _ fmt-string)
                   (string-append "const char* TB_FMT_CSTR = \"" fmt-string
                                  "\"")))))
            (replace 'set-max-jobs
              (lambda _
                ;; PyTorch C++ compilation is memory-hungry; cap jobs to avoid
                ;; cc1plus being killed under memory pressure.
                (let ((jobs (number->string (min 4 (parallel-job-count)))))
                  (setenv "MAX_JOBS" jobs)
                  (setenv "CMAKE_BUILD_PARALLEL_LEVEL" jobs))))
            (add-after 'use-system-libraries 'use-cuda-libraries
              (lambda _
                (setenv "BUILD_TEST" "0")
                (setenv "PYTORCH_BUILD_VERSION" #$%python-pytorch-version)
                (setenv "PYTORCH_BUILD_NUMBER" "1")
                (setenv "TORCH_NVCC_FLAGS" "-Xfatbin -compress-all")
                (setenv "USE_CUDA" "1")
                (setenv "USE_NCCL" "1")
                (setenv "USE_CUDNN" "1")
                (setenv "USE_CUFILE" "1")
                (setenv "USE_XPU" "0")
                (setenv "USE_CUSPARSELT" "1")
                (setenv "USE_CUPTI_SO" "1")
                (setenv "USE_TENSORPIPE" "1")
                (setenv "USE_GLOO" "0")
                (setenv "USE_SYSTEM_NCCL" "1")
                (setenv "USE_OPENMP" "1")
                ;; FlashAttention currently fails to compile with CUDA 13, so
                ;; keep it disabled until upstream gains support.
                (setenv "USE_FLASH_ATTENTION" "0")
                (setenv "USE_MEM_EFF_ATTENTION" "1")
                (setenv "TORCH_CUDA_ARCH_LIST" "8.6")
                (setenv "USE_ROCM" "0")
                (setenv "USE_NUMA" "0")
                (setenv "CUDA_HOME"
                        #$(this-package-input "cuda-toolkit"))
                (setenv "CUDA_NVCC_EXECUTABLE"
                        #$(file-append (this-package-input "cuda-toolkit")
                                       "/bin/nvcc"))
                (setenv "CUDNN_LIB_DIR"
                        #$(file-append (this-package-input "cudnn") "/lib"))
                (setenv "CUDNN_INCLUDE_DIR"
                        #$(file-append (this-package-input "cudnn") "/include"))
                (setenv "CUDSS_LIB_DIR"
                        #$(file-append (this-package-input "cudss") "/lib"))
                (setenv "CUDSS_INCLUDE_DIR"
                        #$(file-append (this-package-input "cudss") "/include"))
                (setenv "CUSPARSELT_LIBRARY_PATH"
                        #$(file-append (this-package-input "cusparselt")
                                       "/lib"))
                (setenv "CUSPARSELT_INCLUDE_PATH"
                        #$(file-append (this-package-input "cusparselt")
                                       "/include"))
                (setenv "NCCL_ROOT"
                        #$(file-append (this-package-input "nccl")))
                (setenv "NCCL_LIB_DIR"
                        #$(file-append (this-package-input "nccl") "/lib"))
                (setenv "NCCL_INCLUDE_DIR"
                        #$(file-append (this-package-input "nccl") "/include"))))
            (add-after 'install 'add-rpath
              (lambda* (#:key outputs inputs #:allow-other-keys)
                (let* ((out (assoc-ref outputs "out"))
                       (cuda (assoc-ref inputs "cuda-toolkit"))
                       (cudnn (assoc-ref inputs "cudnn"))
                       (nccl (assoc-ref inputs "nccl"))
                       (rpath (string-append "$ORIGIN:$ORIGIN/..:"
                                             cuda
                                             "/lib64:"
                                             cudnn
                                             "/lib:"
                                             nccl
                                             "/lib")))
                  (format #t "Embedding RPATH ~a into Torch shared objects~%"
                          rpath)
                  (for-each (lambda (file)
                              (invoke "patchelf" "--set-rpath" rpath file))
                            (find-files (string-append out "/lib/python")
                                        "\\.so$")))))))))

    (inputs (modify-inputs (package-inputs python-pytorch)
              (replace "tensorpipe" tensorpipe-cuda)
              (replace "gloo" gloo-cuda)
              (append cuda-toolkit
                      cudnn
                      cudss
                      cusparselt
                      cutlass-headers
                      cutlass-tools
                      cudnn-frontend
                      nlohmann-json
                      nccl
                      nvtx)))
    (native-inputs (package-native-inputs python-pytorch))
    (propagated-inputs (package-propagated-inputs python-pytorch))
    (home-page "https://pytorch.org/")
    (synopsis "Python library for tensor computation and deep neural networks")
    (description
     "PyTorch is a Python package that provides two high-level features:

@itemize
@item tensor computation (like NumPy) with strong GPU acceleration;
@item deep neural networks (DNNs) built on a tape-based autograd system.
@end itemize

You can reuse Python packages such as NumPy, SciPy, and Cython to extend
PyTorch when needed.

Note: This package provides NVIDIA GPU support.")
    (license license:bsd-3)))

(define-public python-av-cuda
  (package
    (inherit python-av)
    (name "python-av-cuda")
    (inputs (modify-inputs (package-inputs python-av)
              (replace "ffmpeg" ffmpeg-nvidia)))))

(define-public python-torchvision-cuda
  (package
    (name "python-torchvision-cuda")
    (version "0.25.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pytorch/vision")
             (commit (string-append "v" version))
             (recursive? #t)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bikvjiqgl659vjk1pw7hka95g55h5sgh3lmybwqfkzsqhfljjx2"))
       (modules '((guix build utils)))
       (snippet '(begin
                   (delete-file-recursively "android")
                   (delete-file-recursively "ios")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; The test suite is expensive and there is no easy way to subset it.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'setenv
            (lambda _
              (let ((cuda #$(this-package-input "cuda-toolkit"))
                    (jpegdir #$(this-package-input "libjpeg-turbo")))
                (setenv "CUDA_HOME" cuda)
                (setenv "FORCE_CUDA" "1")
                (setenv "TORCH_CUDA_ARCH_LIST" "8.6")
                (setenv "TORCHVISION_INCLUDE"
                        (string-append jpegdir "/include/"))
                (setenv "TORCHVISION_LIBRARY"
                        (string-append jpegdir "/lib/"))))))))
    (inputs (list cuda-toolkit ffmpeg-nvidia libpng libjpeg-turbo))
    (propagated-inputs (list python-numpy
                             python-typing-extensions
                             python-requests
                             python-pillow
                             python-pillow-simd
                             python-pytorch-cuda))
    (native-inputs (list pybind11 which python-pytest python-setuptools
                         python-wheel))
    (home-page "https://pytorch.org/vision/stable/index.html")
    (synopsis "Datasets, transforms and models specific to computer vision")
    (description
     "The torchvision package consists of popular datasets, model architectures,
and common image transformations for computer vision.")
    (license license:bsd-3)))

(define-public python-torchdata-cuda
  (package
    (name "python-torchdata-cuda")
    (version "0.11.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pytorch/data")
             (commit (string-append "v" version))
             (recursive? #t)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02dyakcvbwsdr504hb1p284qk93cnm7rfbbyp6f2c38npqn1jaad"))
       (modules '((guix build utils)))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-requests python-urllib3
                             python-pytorch-cuda))
    (native-inputs (list pybind11 which python-pytest python-setuptools
                         python-wheel))
    (home-page "https://pytorch.org/vision/stable/index.html")
    (synopsis "Datasets, transforms and models specific to computer vision")
    (description
     "The torchvision package consists of popular datasets, model architectures,
and common image transformations for computer vision.")
    (license license:bsd-3)))

(define-public python-lion-pytorch
  (package
    (name "python-lion-pytorch")
    (version "0.2.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "lion_pytorch" version))
       (sha256
        (base32 "127xr3jpwpmh6zqhm421wirgswanawpf49y7cxndvsapx1y13fj2"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ;Disable tests
    (propagated-inputs (list python-pytorch))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/lucidrains/lion-pytorch")
    (synopsis "Lion Optimizer - Pytorch")
    (description "Lion Optimizer - Pytorch.")
    (license license:expat)))

(define-public python-lion-pytorch-cuda
  (package
    (inherit python-lion-pytorch)
    (name "python-lion-pytorch-cuda")
    (propagated-inputs (list python-pytorch-cuda cuda-toolkit))))

(define-public python-torch-diffeq
  (package
    (name "python-torch-diffeq")
    (version "0.2.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rtqichen/torchdiffeq")
             (commit "a88aac53cae738addee44251288ce5be9a018af3")))
       (sha256
        (base32 "0c2zqbdxqvd5abfpk0im6rcy1ij39xvrmixc6l9znb6bhcxk2jra"))))
    (build-system python-build-system)
    (arguments
     ;; Looks like the tests require network connection.
     '(#:tests? #f))
    (inputs (list python-pytorch python-pillow python-scipy))
    (home-page "https://github.com/rtqichen/torchdiffeq")
    (synopsis
     "Differentiable ODE solvers with full GPU support and O(1)-memory
backpropagation.")
    (description
     "This library provides ordinary differential equation (ODE) solvers
implemented in PyTorch. Backpropagation through ODE solutions is supported using
the adjoint method for constant memory cost. For usage of ODE solvers in deep
learning applications.

As the solvers are implemented in PyTorch, algorithms in this repository are
fully supported to run on the GPU.")
    (license license:expat)))

(define-public python-torch-diffeq-cuda
  (package
    (inherit python-torch-diffeq)
    (name "python-torch-diffeq-cuda")
    (propagated-inputs (list python-pytorch-cuda cuda-toolkit))))

(define-public python-torch-fidelity
  (package
    (name "python-torch-fidelity")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/toshas/torch-fidelity")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0cw126rlc4samgg5d1f13znklaykkv5x83xlys6cz3cdlfn0g44v"))))
    (build-system python-build-system)
    (arguments
     '(#:tests? #f)) ;No test command in setup.py
    (propagated-inputs (list python-numpy
                             python-pillow
                             python-scipy
                             python-pytorch
                             python-torchvision
                             python-tqdm))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://www.github.com/toshas/torch-fidelity")
    (synopsis
     "High-fidelity performance metrics for generative models in PyTorch")
    (description
     "High-fidelity performance metrics for generative models in @code{PyTorch}.")
    (license license:asl2.0)))

(define-public python-torch-fidelity-cuda
  (package
    (inherit python-torch-fidelity)
    (name "python-torch-fidelity-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torch-fidelity)
                         (replace "python-pytorch" python-pytorch-cuda)
                         (replace "python-torchvision" python-torchvision-cuda)))))

(define-public python-entmax
  (package
    (name "python-entmax")
    (version "1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/deep-spin/entmax")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10dijylrpkfl66dkihqlhwgw9x05qrz3di7ybzdf1a4xqly875v8"))))
    (build-system python-build-system)
    (propagated-inputs (list python-pytorch))
    (arguments
     `(#:tests? #f))
    (home-page "https://github.com/deep-spin/entmax")
    (synopsis "Sparse probability mappings and losses (α-entmax) for PyTorch")
    (description
     "Entmax generalises @code{softmax} by producing sparse probability
distributions, which can make attention weights easier to interpret and
sometimes improve performance.  This library provides differentiable entmax
and sparsemax activations together with the corresponding loss functions,
implemented for PyTorch.")
    (license license:expat)))

(define-public python-entmax-cuda
  (package
    (inherit python-entmax)
    (name "python-entmax-cuda")
    (propagated-inputs (list python-pytorch-cuda cuda-toolkit))))

(define-public python-storchastic
  (package
    (name "python-storchastic")
    (version "0.3.7")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "storchastic" version))
       (sha256
        (base32 "1c0hv37frpc7gh9f05c0fjgzsf83bxzs2d4nzbhgzlrj27dv8vi3"))))
    (build-system pyproject-build-system)
    (arguments
     `(#:tests? #f))
    (propagated-inputs (list python-entmax python-packaging python-pyro-ppl
                             python-pytorch))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/HEmile/storchastic")
    (synopsis "Stochastic Deep Learning for PyTorch")
    (description "Stochastic Deep Learning for @code{PyTorch}.")
    (license license:gpl3+)))

(define-public python-storchastic-cuda
  (package
    (inherit python-storchastic)
    (name "python-storchastic-cuda")
    (propagated-inputs (list python-pytorch-cuda cuda-toolkit))))

(define-public python-triton
  (package
    (name "python-triton")
    (version "3.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/triton-lang/triton")
             ;; v3.4.0 release tag
             (commit "c817b9b63d40ead1ed023b7663f5ea14f676f4bc")
             (recursive? #t)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fcs959s4fwnh037mqfi890fll3i352az0kwqzkv8mwlxs8kvjzg"))
       (patches (myguix-patches
                 "triton-link-llvm-dynamically.patch"
                 "triton-fix-ldconfig-path.patch"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list (string-append "-DLLVM_DIR="
                             (assoc-ref %build-inputs "llvm-for-triton")
                             "/lib/cmake/llvm") "-DBUILD_TESTING=OFF"
              (string-append "-DCMAKE_INSTALL_RPATH="
                             (assoc-ref %build-inputs "llvm-for-triton")
                             "/lib")
              "-DCMAKE_SHARED_LINKER_FLAGS=-Wl,--exclude-libs,ALL"
              "-DLLVM_LINK_LLVM_DYLIB=ON")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'configure 'patch-source
            (lambda* (#:key inputs #:allow-other-keys)
              ;; 1. stub out googletest + drop test/ unittest/ bin/
              (with-output-to-file "unittest/googletest.cmake"
                (lambda ()
                  (display "return()  # stubbed for Guix\n")))
              (substitute* "CMakeLists.txt"
                (("include\\(unittest/googletest\\.cmake\\)")
                 "#")
                (("add_subdirectory\\((test|unittest|bin)\\)")
                 "#"))
              ;; 3. tiny shim for MLIRGPUOps
              (with-output-to-file "cmake/MLIRGPUCompat.cmake"
                (lambda ()
                  (display
                   "if(NOT TARGET MLIRGPUOps AND TARGET MLIRGPUDialect)
  add_library(MLIRGPUOps INTERFACE IMPORTED)
  set_target_properties(MLIRGPUOps PROPERTIES
                        INTERFACE_LINK_LIBRARIES MLIRGPUDialect)
endif()
")))
              (substitute* "CMakeLists.txt"
                (("(find_package\\(MLIR[^\n]*\\)\n)" all)
                 (string-append all
                  "include(${CMAKE_CURRENT_SOURCE_DIR}/cmake/MLIRGPUCompat.cmake)
")))
              ;; 4. block pre-built LLVM download
              (for-each (lambda (file)
                          (substitute* file
                            (("download_prebuilt\\(")
                             "raise RuntimeError(\"offline\")  # ")))
                        (find-files "python" "check\\.py$"))
              (setenv "TRITON_DISABLE_LLVM_DOWNLOAD" "1")
              ;; 5. drop cmake / ninja wheels from pyproject
              (substitute* "pyproject.toml"
                ((" *\"cmake[^\"]+\",?")
                 "")
                ((" *\"ninja[^\"]+\",?")
                 ""))
              ;; 6. Remove AMD from CMakeLists to avoid building it
              (substitute* "CMakeLists.txt"
                (("add_subdirectory\\(third_party/amd\\)")
                 "# add_subdirectory(third_party/amd)  # Disabled"))
              ;; 7. Disable Proton since it requires AMD roctracer
              (substitute* "CMakeLists.txt"
                (("add_subdirectory\\(third_party/proton\\)")
                 "# add_subdirectory(third_party/proton)  # Disabled - requires AMD roctracer"))
              ;; 9. make setup.py entirely offline-safe
              (setenv "TRITON_OFFLINE_BUILD" "1")
              ;; 10. Disable Proton build
              (setenv "TRITON_BUILD_PROTON" "OFF")
              ;; 11. Limit parallel build jobs
              (setenv "MAX_JOBS" "4")
              ;; 12. use local CUDA / tool-chain
              (let* ((llvm (assoc-ref inputs "llvm-for-triton"))
                     (cuda (assoc-ref inputs "cuda-toolkit")))
                (setenv "TRITON_OFFLINE_BUILD" "1")
                (setenv "TRITON_LLVM_INSTALL_DIR" llvm)
                (setenv "LLVM_SYSPATH" llvm)
                (setenv "CUDAToolkit_ROOT" cuda)
                (setenv "CUDA_HOME" cuda)
                (setenv "CUDA_TOOLKIT_ROOT_DIR" cuda)
                (setenv "PATH"
                        (string-append cuda "/bin:"
                                       (getenv "PATH"))))
              ;; Add this new part to set LDFLAGS for proper RPATH
              (let* ((llvm (assoc-ref inputs "llvm-for-triton")))
                (setenv "LDFLAGS"
                        (string-append "-Wl,-rpath=" llvm "/lib "
                                       (or (getenv "LDFLAGS") ""))))))
          ;; ─────────────────────────────────────────────────────────
          ;; build & install the wheel after the C++ libs
          (replace 'install
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (with-directory-excursion "../source"
                (let* ((out (assoc-ref outputs "out"))
                       (llvm (assoc-ref inputs "llvm-for-triton"))
                       (rapidjson (assoc-ref inputs "rapidjson"))
                       (tmp-home (string-append (getenv "TMPDIR")
                                                "/triton-home")))
                  ;; Create a writable HOME directory for the build
                  (mkdir-p tmp-home)
                  (setenv "HOME" tmp-home)
                  (setenv "LLVM_SYSPATH" llvm)
                  ;; For offline builds, setup.py needs JSON_SYSPATH
                  (setenv "JSON_SYSPATH" rapidjson)
                  ;; Disable Proton
                  (setenv "TRITON_BUILD_PROTON" "OFF")
                  ;; Limit parallel jobs to prevent memory exhaustion
                  (setenv "MAX_JOBS" "4")
                  (let ((common-env (list (string-append "LLVM_SYSPATH=" llvm)
                                          (string-append "JSON_SYSPATH="
                                                         rapidjson)
                                          (string-append "HOME=" tmp-home)
                                          "TRITON_BUILD_PROTON=OFF"
                                          "MAX_JOBS=4"
                                          ;; Add LDFLAGS to the environment
                                          (string-append "LDFLAGS="
                                                         (getenv "LDFLAGS")))))
                    (apply invoke "env"
                           (append common-env
                                   (list "python"
                                         "-m"
                                         "build"
                                         "--wheel"
                                         "--no-isolation"
                                         ".")))
                    (apply invoke "env"
                           (append common-env
                                   (list "python" "-m" "installer"
                                         (string-append "--prefix=" out)
                                         (car (find-files "dist" "\\.whl$"))))))))))
          (delete 'check))))
    (inputs (list llvm-for-triton
                  libffi
                  rapidjson
                  python
                  python-numpy
                  python-packaging
                  python-filelock
                  python-psutil
                  python-sympy
                  linux-libre-headers))
    (native-inputs (list cmake
                         ninja
                         pkg-config
                         python-pypa-build
                         python-installer
                         python-wrapper
                         pybind11))
    (propagated-inputs (list cuda-toolkit))
    (native-search-paths
     (list (search-path-specification
            (variable "CUDA_HOME")
            (files '(".")))
           (search-path-specification
            (variable "C_INCLUDE_PATH")
            (files '("include")))
           (search-path-specification
            (variable "CPLUS_INCLUDE_PATH")
            (files '("include")))))
    (home-page "https://github.com/triton-lang/triton")
    (synopsis "JIT-compile high-performance custom GPU kernels from Python")
    (description
     "Triton is an open-source language and compiler that lets you write
high-performance GPU code directly in Python.  This Guix package ships version
3.4.0, built against LLVM 20 and the NVIDIA CUDA toolkit, with all online
downloads disabled for reproducible, network-free builds.")
    (license license:asl2.0)
    (supported-systems (list "x86_64-linux"))))

(define-public python-eval-type-backport
  (package
    (name "python-eval-type-backport")
    (version "0.2.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "eval_type_backport" version))
       (sha256
        (base32 "1ha9v3kz12kr5ip4i1w3cw3mxbs6339i88yhb39mpfqyy166nmzh"))))
    (build-system pyproject-build-system)
    (native-inputs (list go
                         rust
                         python-pytest
                         python-setuptools
                         python-setuptools-scm
                         python-wheel))
    (home-page "https://github.com/alexmojaki/eval_type_backport")
    (synopsis
     "Like `typing._eval_type`, but lets older Python versions use newer typing features.")
    (description
     "Like `typing._eval_type`, but lets older Python versions use newer typing
features.")
    (license license:expat)))

(define-public python-wandb
  (package
    (name "python-wandb")
    (version "0.18.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "wandb" version))
       (sha256
        (base32 "1a9alrlcflbvy6gm9m63q0886whxl7pi78kb69hz16hy6575f7qz"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;upstream tests hit the network
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'skip-gpu-stats
            (lambda _
              ;; For 0.18.x the flag is WANDB_BUILD_SKIP_NVIDIA
              (setenv "WANDB_BUILD_SKIP_NVIDIA" "true")))
          (add-before 'build 'prepare-go
            (lambda _
              (setenv "HOME"
                      (getcwd))
              (setenv "GOTOOLCHAIN" "local")
              (setenv "GOFLAGS" "-buildvcs=false"))))))
    ;; build-time tools only
    (native-inputs (list go python-hatchling python-typing-extensions))
    ;; runtime Python deps
    (propagated-inputs (list python-click
                             python-docker-pycreds
                             python-eval-type-backport
                             python-gitpython
                             python-platformdirs
                             python-protobuf
                             python-psutil
                             python-pydantic
                             python-pyyaml
                             python-requests
                             python-sentry-sdk
                             python-setproctitle
                             python-setuptools
                             python-typing-extensions))
    (home-page "https://github.com/wandb/wandb")
    (synopsis
     "CLI and Python library for interacting with the Weights & Biases API")
    (description
     "Weights & Biases lets you track machine-learning experiments, version
datasets and models, and collaborate with your team.")
    (license license:expat)))

(define-public python-torchmetrics-cuda
  (package
    (inherit python-torchmetrics)
    (name "python-torchmetrics-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torchmetrics)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-pytorch-lightning-cuda
  (package
    (inherit python-pytorch-lightning)
    (name "python-pytorch-lightning-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-pytorch-lightning)
                         (replace "python-pytorch" python-pytorch-cuda)
                         (replace "python-torchvision"
                                  python-torchvision-cuda)
                         (replace "python-torchmetrics"
                                  python-torchmetrics-cuda)))))

(define-public python-xformers
  (package
    (name "python-xformers")
    (version "0.0.31.post1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "xformers" version))
       (sha256
        (base32 "018m62gccrry9kggbyw5vz64n1hqicjp6fjlprpxbb8al0qj1886"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ;Tests require CUDA device
    (propagated-inputs (list python-numpy python-pytorch))
    (native-inputs (list python-setuptools python-pytorch python-wheel))
    (home-page "https://facebookresearch.github.io/xformers/")
    (synopsis
     "XFormers: A collection of composable Transformer building blocks.")
    (description
     "XFormers: A collection of composable Transformer building blocks.")
    (license license:bsd-3)))

(define-public python-xformers-cuda
  (package
    (inherit python-xformers)
    (name "python-xformers-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-xformers)
                         (replace "python-pytorch" python-pytorch-cuda)))
    (native-inputs (modify-inputs (package-native-inputs python-xformers)
                     (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-kaldi-io
  (package
    (name "python-kaldi-io")
    (version "0.9.5")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "kaldi_io" version))
       (sha256
        (base32 "1kanbffd6clxf6dwx04lv8gkppps9sdssg9f8csvj8zxlwpjq0q5"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ;No tests included
    (propagated-inputs (list python-numpy))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/vesis84/kaldi-io-for-python")
    (synopsis "Glue code connecting Kaldi data and Python")
    (description
     "This package provides I/O functions for reading and writing Kaldi ark/scp
files for use in Python.  It supports reading and writing various Kaldi data
types including matrices, vectors, and posterior probabilities.")
    (license license:asl2.0)))

(define-public python-torchaudio-cuda
  (package
    (inherit python-torchaudio)
    (name "python-torchaudio-cuda")
    (arguments
     (substitute-keyword-arguments (package-arguments python-torchaudio)
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-before 'configure 'configure-cuda
              (lambda _
                ;; Enable CUDA-specific features
                (setenv "USE_CUDA" "1")
                (setenv "USE_CUDNN" "1")
                (setenv "USE_CUSPARSELT" "1")
                (setenv "USE_CUDSS" "1")
                (setenv "USE_CUFILE" "1")
                ;; Set CUDA paths
                (setenv "CUDA_HOME"
                        #$(this-package-input "cuda-toolkit"))
                (setenv "CUDNN_LIB_DIR"
                        #$(file-append (this-package-input "cudnn") "/lib"))
                (setenv "CUDNN_INCLUDE_DIR"
                        #$(file-append (this-package-input "cudnn") "/include"))
                (setenv "CUDSS_LIB_DIR"
                        #$(file-append (this-package-input "cudss") "/lib"))
                (setenv "CUDSS_INCLUDE_DIR"
                        #$(file-append (this-package-input "cudss") "/include"))
                (setenv "CUSPARSELT_LIBRARY_PATH"
                        #$(file-append (this-package-input "cusparselt")
                                       "/lib"))
                (setenv "CUSPARSELT_INCLUDE_PATH"
                        #$(file-append (this-package-input "cusparselt")
                                       "/include"))
                ;; nvcc rejects TORCH_BOX(&compute) when this function has a
                ;; default argument in rnnt CUDA registration.
                (substitute* "src/libtorchaudio/rnnt/gpu/compute.cu"
                  (("bool fused_log_softmax = true")
                   "bool fused_log_softmax"))
                ;; Set architecture list for RTX 3060
                (setenv "TORCH_CUDA_ARCH_LIST" "8.6")))))))
    (inputs (modify-inputs (package-inputs python-torchaudio)
              (append cuda-toolkit cudnn cudss cusparselt nccl)))
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torchaudio)
                         (replace "python-pytorch" python-pytorch-cuda)))
    (synopsis "Audio library for PyTorch with CUDA support")
    (description
     "TorchAudio is a library for audio and signal processing with PyTorch.
This variant is built with CUDA support for GPU acceleration, including
CUDNN, cuSPARSELt, cuDSS, and cuFile support.")))

(define-public python-ema-pytorch
  (package
    (name "python-ema-pytorch")
    (version "0.7.7")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ema_pytorch" version))
       (sha256
        (base32 "1mwsqrsx6j83ycavvh6216mzq5d4mlanyg95bbwh0g7074s0xkpc"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ;No tests included
    (propagated-inputs (list python-pytorch))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/lucidrains/ema-pytorch")
    (synopsis
     "Easy way to keep track of exponential moving average version of your pytorch module")
    (description
     "Easy way to keep track of exponential moving average version of your pytorch
module.")
    (license license:expat)))

(define-public python-ema-pytorch-cuda
  (package
    (inherit python-ema-pytorch)
    (name "python-ema-pytorch-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-ema-pytorch)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-torchcodec
  (package
    (name "python-torchcodec")
    (version "0.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/meta-pytorch/torchcodec")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "191pn3ajbkkwvd6pzyykhbpyw5ngz1g4nnbn5j8djj2gqki15dmn"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:modules '((guix build pyproject-build-system)
                  (guix build utils)
                  (ice-9 popen)
                  (ice-9 rdelim)
                  (ice-9 regex))
      #:imported-modules %pyproject-build-system-modules
      #:phases
      #~(modify-phases %standard-phases
          ;; Ensure setup.py allows wheel builds without fetching FFmpeg
          ;; binaries and avoid treating warnings as errors.
          (add-before 'build 'configure-environment
            (lambda _
              (setenv "I_CONFIRM_THIS_IS_NOT_A_LICENSE_VIOLATION" "1")
              (setenv "TORCHCODEC_DISABLE_COMPILE_WARNING_AS_ERROR" "ON")
              (setenv "CMAKE_BUILD_TYPE" "Release")
              ;; Help Torch's CMake find oneDNN (DNNL) provided by Guix.
              (let* ((prefix (getenv "CMAKE_PREFIX_PATH"))
                     (dnnl (string-append #$(this-package-input "onednn")))
                     (httplib (string-append #$(this-package-input
                                                "cpp-httplib")))
                     (openssl (string-append #$(this-package-input "openssl")))
                     (brotli (string-append #$(this-package-input "brotli")))
                     (numactl (string-append #$(this-package-input "numactl")))
                     (zlib (string-append #$(this-package-input "zlib")))
                     (merged (string-join (filter (lambda (s)
                                                    (and s
                                                         (not (string-null? s))))
                                                  (list dnnl
                                                        httplib
                                                        openssl
                                                        brotli
                                                        numactl
                                                        zlib
                                                        prefix)) ":")))
                (setenv "CMAKE_PREFIX_PATH" merged)
                (setenv "DNNL_DIR"
                        (string-append dnnl "/lib/cmake/dnnl"))
                ;; Some packages also honor *_ROOT
                (setenv "HTTPLIB_ROOT" httplib)
                (setenv "OPENSSL_ROOT_DIR" openssl)
                (setenv "BROTLI_ROOT" brotli)
                (setenv "NUMACTL_ROOT" numactl)
                (setenv "ZLIB_ROOT" zlib))))
          ;; Patch RPATH of built shared objects to include $ORIGIN and torch lib dir,
          ;; so the loader finds libtorchcodec_coreN.so and libtorch at runtime.
          (add-before 'validate-runpath 'fix-rpath
            (lambda* (#:key outputs inputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (so-files (find-files out
                                           (lambda (file stat)
                                             (and (eq? 'regular
                                                       (stat:type stat))
                                                  (string-match
                                                   ".*/site-packages/torchcodec/libtorchcodec.*\\.so$"
                                                   file)))))
                     (py (open-pipe* OPEN_READ "python3" "-c"
                          "import os, torch; print(os.path.join(os.path.dirname(torch.__file__), 'lib'))"))
                     (py-out (read-line py))
                     (py-status (close-pipe py))
                     (torch-lib (let ((cand (and (zero? py-status) py-out)))
                                  (if (and cand
                                           (file-exists? cand)) cand
                                      (let* ((tor (assoc-ref inputs
                                                             "python-pytorch")))
                                        (and tor
                                             (let ((c (find-files (string-append
                                                                   tor "/lib")
                                                       ".*/site-packages/torch/lib$"
                                                       #:directories? #t)))
                                               (and (pair? c)
                                                    (car c)))))))))
                (unless (pair? so-files)
                  (error
                   "torchcodec shared objects not found for RPATH patching"
                   out))
                (unless torch-lib
                  (error "PyTorch lib directory not found under input"
                         (assoc-ref inputs "python-pytorch")))
                (for-each (lambda (file)
                            (let* ((p (open-pipe* OPEN_READ "patchelf"
                                                  "--print-rpath" file))
                                   (line (read-line p))
                                   (status (close-pipe p))
                                   (existing (if (and (zero? status) line)
                                                 line ""))
                                   (base-rpath (string-append "$ORIGIN:"
                                                              torch-lib))
                                   (new-rpath (if (string=? existing "")
                                                  base-rpath
                                                  (string-append base-rpath
                                                                 ":" existing))))
                              (invoke "patchelf" "--set-rpath" new-rpath file)))
                          so-files)))))))
    (inputs (list ffmpeg
                  onednn
                  cpp-httplib
                  openssl
                  brotli
                  numactl
                  zlib
                  python-pytorch))
    (propagated-inputs (list python-pytorch))
    (native-inputs (list cmake
                         pkg-config
                         pybind11
                         python-setuptools
                         python-wheel
                         patchelf))
    (home-page "https://github.com/meta-pytorch/torchcodec")
    (synopsis "A video decoder for PyTorch")
    (description
     "TorchCodec provides high-performance video and audio decoding and encoding
primitives for PyTorch. It builds C++ extensions that link against FFmpeg and
optionally CUDA, and exposes Python APIs for efficient media processing.")
    (license license:bsd-3)))

(define-public python-pesq
  (package
    (name "python-pesq")
    (version "0.0.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pesq" version))
       (sha256
        (base32 "02w9zjkpmc9k0939lqqhabsf4mq97j68xmibk0i8aqzvff7v495p"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ;Tests require audio files
    (propagated-inputs (list python-numpy))
    (native-inputs (list python-cython python-setuptools python-wheel))
    (home-page "https://github.com/ludlows/python-pesq")
    (synopsis "Python wrapper for PESQ Score (narrow band and wide band)")
    (description
     "This package provides a Python wrapper for the Perceptual Evaluation of
Speech Quality (PESQ) score calculation.  It supports both narrow band and
wide band modes for speech quality assessment according to ITU-T P.862
recommendations.")
    (license license:expat)))

(define-public python-torchcodec-cuda
  (package
    (inherit python-torchcodec)
    (name "python-torchcodec-cuda")
    (arguments
     (substitute-keyword-arguments (package-arguments python-torchcodec)
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-before 'configure-environment 'configure-cuda
              (lambda _
                (setenv "ENABLE_CUDA" "1")
                ;; Set minimal arch list; adjust as needed for target GPU(s).
                (setenv "TORCH_CUDA_ARCH_LIST" "8.6")
                (let* ((cuda #$(this-package-input "cuda-toolkit"))
                       (lib64 (string-append cuda "/lib64"))
                       (prefix (or (getenv "CMAKE_PREFIX_PATH") ""))
                       (merged (if (string-null? prefix) cuda
                                   (string-append cuda ":" prefix))))
                  ;; Help CMake discovery for CUDA/NPP
                  (setenv "CMAKE_PREFIX_PATH" merged)
                  (setenv "CMAKE_LIBRARY_PATH"
                          (let ((prev (or (getenv "CMAKE_LIBRARY_PATH") "")))
                            (if (string-null? prev) lib64
                                (string-append lib64 ":" prev))))
                  (setenv "CUDA_HOME" cuda)
                  (setenv "CUDA_TOOLKIT_ROOT_DIR" cuda)
                  (setenv "CUDA_PATH" cuda))))
            (add-after 'fix-rpath 'add-cuda-rpath
              (lambda* (#:key outputs inputs #:allow-other-keys)
                (let* ((out (assoc-ref outputs "out"))
                       (cuda (assoc-ref inputs "cuda-toolkit"))
                       (cuda-lib (string-append cuda "/lib64"))
                       (so-files (find-files out
                                             (lambda (file stat)
                                               (and (eq? 'regular
                                                         (stat:type stat))
                                                    (string-match
                                                     ".*/site-packages/torchcodec/libtorchcodec.*\\.so$"
                                                     file))))))
                  (for-each (lambda (file)
                              (let* ((p (open-pipe* OPEN_READ "patchelf"
                                                    "--print-rpath" file))
                                     (line (read-line p))
                                     (status (close-pipe p))
                                     (existing (if (and (zero? status) line)
                                                   line ""))
                                     (extra cuda-lib)
                                     (new-rpath (if (string=? existing "")
                                                    extra
                                                    (string-append existing
                                                                   ":" extra))))
                                (invoke "patchelf" "--set-rpath" new-rpath
                                        file))) so-files))))))))
    (inputs (modify-inputs (package-inputs python-torchcodec)
              (append cuda-toolkit)
              (replace "ffmpeg" ffmpeg-nvidia)
              (replace "python-pytorch" python-pytorch-cuda)))
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torchcodec)
                         (replace "python-pytorch" python-pytorch-cuda)))
    (synopsis "A video decoder for PyTorch (CUDA-enabled)")
    (description
     "CUDA-enabled build of TorchCodec that links against NVIDIA's NPP libraries
from the CUDA toolkit and enables GPU acceleration for decoding/processing.")))

(define-public python-pycocotools
  (package
    (name "python-pycocotools")
    (version "2.0.10")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pycocotools" version))
       (sha256
        (base32 "1qg2xkww0fqyc2dsjyrcshanxw0wls9psg1ia7hyb5gwvsf60ivs"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ;Tests require COCO dataset
    (propagated-inputs (list python-numpy))
    (native-inputs (list python-cython python-numpy python-setuptools
                         python-wheel))
    (home-page "https://github.com/ppwwyyxx/cocoapi")
    (synopsis "Official APIs for the MS-COCO dataset")
    (description "Official APIs for the MS-COCO dataset.")
    (license license:bsd-2)))

(define-public python-pystoi
  (package
    (name "python-pystoi")
    (version "0.4.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pystoi" version))
       (sha256
        (base32 "1r76glpzq06nixwfl7581j1xja3jsbdqqi92r406pr7yzgb50vqw"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ;Tests not included in PyPI release
    (propagated-inputs (list python-numpy python-scipy))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/mpariente/pystoi")
    (synopsis "Computes Short Term Objective Intelligibility measure")
    (description
     "PySTOI provides a Python implementation of the Short Term Objective
Intelligibility (STOI) measure, which is used to predict the intelligibility
of speech signals.  STOI is commonly used in speech enhancement and audio
processing research to evaluate the quality of processed speech.")
    (license license:expat)))

(define-public libjpeg-turbo-3
  (package
    (inherit libjpeg-turbo)
    (name "libjpeg-turbo")
    (version "3.0.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://github.com/libjpeg-turbo/libjpeg-turbo"
                           "/releases/download/"
                           version
                           "/libjpeg-turbo-"
                           version
                           ".tar.gz"))
       (sha256
        (base32 "0sxpsp4pi5jcnbf3f1aap3ajhn1cj7psw3icbxlqsbnnwxcha4wr"))))))

(define-public python-hydra-core
  (package
    (name "python-hydra-core")
    (version "1.3.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hydra-core" version))
       (sha256
        (base32 "0958j11rl9jb6filxyvsycdfhrs7gcpfga48klz7r68nfbb8x1wa"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f ;Tests require pytest and other test dependencies
       #:phases (modify-phases %standard-phases
                  (delete 'sanity-check)))) ;Skip due to omegaconf also using different antlr
    (native-inputs (list python-setuptools python-wheel icedtea antlr4))
    (propagated-inputs (list python-antlr4-python3-runtime-4.9
                             python-omegaconf-2.2 python-packaging))
    (home-page "https://github.com/facebookresearch/hydra")
    (synopsis "Framework for elegantly configuring complex applications")
    (description
     "Hydra is a framework for elegantly configuring complex applications.
It enables you to compose your configuration dynamically, enabling you to
easily get the perfect configuration for each run.")
    (license license:expat)))

(define-public python-torchvggish
  (package
    (name "python-torchvggish")
    (version "0.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "torchvggish" version))
       (sha256
        (base32 "0pz39ipdzng7dvr7swxyfxl0rz7hjy45yqlkyxxqcmxmgp0pqkgw"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-numpy python-resampy python-pytorch
                             python-soundfile))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/harritaylor/torchvggish")
    (synopsis "Pytorch port of Tensorflow's VGGish embedding model")
    (description
     "This package provides a Pytorch port of Tensorflow's VGGish embedding model.")
    (license license:asl2.0)))

(define-public python-torchvggish-cuda
  (package
    (inherit python-torchvggish)
    (name "python-torchvggish-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torchvggish)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-scikit-base
  (package
    (name "python-scikit-base")
    (version "0.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "scikit_base" version))
       (sha256
        (base32 "1zm76iq11fpvdh47n2adjz33v9bs2g3b7x97yf0l956skla1m01g"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-coverage
                         python-numpy
                         python-pandas
                         pre-commit
                         python-pytest
                         python-pytest-cov
                         python-safety
                         python-scikit-learn
                         python-scipy
                         python-setuptools
                         python-toml
                         python-wheel))
    (home-page "https://github.com/sktime/base")
    (synopsis "Base classes for sklearn-like parametric objects")
    (description "Base classes for sklearn-like parametric objects.")
    (license license:bsd-3)))

(define-public python-signatory
  (package
    (name "python-signatory")
    (version "1.2.6.1.9.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "signatory" version))
       (sha256
        (base32 "1n0753hidxhzdj3m39gw3mlff7qs0c3fkh0jgcf8qs46cbgigay9"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-pytorch))
    (native-inputs (list pybind11 python-setuptools python-wheel))
    (home-page "https://github.com/patrick-kidger/signatory")
    (synopsis
     "Differentiable computations of the signature and logsignature transforms, on both CPU and GPU.")
    (description
     "Differentiable computations of the signature and logsignature transforms, on
both CPU and GPU.")
    (license license:asl2.0)))

(define-public python-signatory-cuda
  (package
    (inherit python-signatory)
    (name "python-signatory-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-signatory)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-sktime
  (package
    (name "python-sktime")
    (version "0.39.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "sktime" version))
       (sha256
        (base32 "04wxbd085y42vxgx1zckyrixkqrvl78jhn6ijf7i2ajvlpx7df8s"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-joblib
                             python-numpy
                             python-packaging
                             python-pandas
                             python-scikit-base
                             python-scikit-learn
                             python-scipy))
    (native-inputs (list python-backoff
                         python-boto3
                         python-botocore
                         python-httpx
                         python-moto
                         pre-commit
                         python-pytest
                         python-pytest-randomly
                         python-pytest-timeout
                         python-pytest-xdist
                         python-setuptools
                         python-wheel))
    (home-page "https://github.com/sktime/sktime")
    (synopsis "A unified framework for machine learning with time series")
    (description
     "This package provides a unified framework for machine learning with time series.")
    (license license:bsd-3)))

(define-public python-torchsde
  (package
    (name "python-torchsde")
    (version "0.2.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "torchsde" version))
       (sha256
        (base32 "12vpnkjkk9k22bdqma23xq44dgmgjmim5ywl2q7ik7aga39p9l41"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-numpy python-scipy python-pytorch
                             python-trampoline))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/google-research/torchsde")
    (synopsis
     "SDE solvers and stochastic adjoint sensitivity analysis in PyTorch.")
    (description
     "SDE solvers and stochastic adjoint sensitivity analysis in @code{PyTorch}.")
    (license license:asl2.0)))

(define-public python-torchsde-cuda
  (package
    (inherit python-torchsde)
    (name "python-torchsde-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torchsde)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-torchcde
  (package
    (name "python-torchcde")
    (version "0.2.5")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "torchcde" version))
       (sha256
        (base32 "1rhd1zk1g03vvc37pfb8v0s739n6wracx5qdxca66iq05qcq2q3f"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-pytorch python-torchdiffeq python-torchsde))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/patrick-kidger/torchcde")
    (synopsis
     "Differentiable controlled differential equation solvers for PyTorch with GPU support and memory-efficient adjoint backpropagation.")
    (description
     "Differentiable controlled differential equation solvers for @code{PyTorch} with
GPU support and memory-efficient adjoint backpropagation.")
    (license license:asl2.0)))

(define-public python-torchcde-cuda
  (package
    (inherit python-torchcde)
    (name "python-torchcde-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torchcde)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-iisignature
  (package
    (name "python-iisignature")
    (version "0.24")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "iisignature" version))
       (sha256
        (base32 "1imrjnv3ja9v1b7nf33bx0k45bc6b6riy693ygx8f15qx33194qb"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-numpy))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/bottler/iisignature")
    (synopsis "Iterated integral signature calculations")
    (description "Iterated integral signature calculations.")
    (license license:expat)))

(define-public python-torchsignature
  (package
    (name "python-torchsignature")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/b-vitamins/torchsignature")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18hdii0g39jiwc9fga7sfzrckf2d361c67hhv7hlmg97fmfnd4yd"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-numpy python-pytorch
                             python-typing-extensions))
    (native-inputs (list python-poetry-core))
    (home-page "https://github.com/b-vitamins/torchsignature")
    (synopsis "PyTorch signatures and logsignatures.")
    (description "PyTorch signatures and logsignatures.")
    (license license:expat)))

(define-public python-torchsignature-cuda
  (package
    (inherit python-torchsignature)
    (name "python-torchsignature-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torchsignature)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public mujoco
  (package
    (name "mujoco")
    (version "3.3.7")
    (home-page "https://mujoco.org")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/deepmind/mujoco.git")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ahjk9kk3kw525wr056rgfz1wjr436lksgqap30a1d8p71061sx9"))
       (patches (myguix-patches
                 "mujoco-skip-tmd-header-rewrite.patch"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f
      #:configure-flags
      #~(list "-DCMAKE_BUILD_TYPE=Release"
              ;; Avoid network and preseed third-party sources.
              "-DFETCHCONTENT_FULLY_DISCONNECTED=ON"
              ;; Build GUI examples and simulate using system GLFW.
              "-DMUJOCO_BUILD_EXAMPLES=ON"
              "-DMUJOCO_BUILD_SIMULATE=ON"
              "-DMUJOCO_SAMPLES_USE_SYSTEM_GLFW=ON"
              "-DMUJOCO_SIMULATE_USE_SYSTEM_GLFW=ON"
              (string-append "-Dglfw3_DIR="
                             #$(this-package-input "glfw") "/lib/cmake/glfw3")
              "-DMUJOCO_BUILD_TESTS=OFF"
              "-DMUJOCO_TEST_PYTHON_UTIL=OFF"
              ;; No USD by default.
              "-DMUJOCO_WITH_USD=OFF"
              (string-append "-DFETCHCONTENT_SOURCE_DIR_LODEPNG="
                             #$(this-package-native-input "lodepng-src"))
              (string-append "-DFETCHCONTENT_SOURCE_DIR_TINYXML2="
                             #$(this-package-native-input "tinyxml2-src"))
              (string-append "-DFETCHCONTENT_SOURCE_DIR_TINYOBJLOADER="
                             #$(this-package-native-input "tinyobjloader-src"))
              (string-append "-DFETCHCONTENT_SOURCE_DIR_CCD="
                             #$(this-package-native-input "libccd-src"))
              (string-append "-DFETCHCONTENT_SOURCE_DIR_QHULL="
                             #$(this-package-native-input "qhull-src"))
              (string-append "-DFETCHCONTENT_SOURCE_DIR_TRIANGLEMESHDISTANCE="
               #$(this-package-native-input "trianglemeshdistance-src"))
              (string-append "-DFETCHCONTENT_SOURCE_DIR_MARCHINGCUBECPP="
                             #$(this-package-native-input
                                "marchingcubecpp-src")))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'alias-system-glfw-target
            (lambda _
              (define (inject-glfw-alias file)
                (substitute* file
                  (("EXCLUDE_FROM_ALL[[:space:]]*\\)" all)
                   (string-append "EXCLUDE_FROM_ALL)\n\n"
                    "# Guix: System GLFW may not export a `glfw` CMake target. Create a
"
                    "# compatible alias if alternative targets or variables are available.
"
                    "if(NOT TARGET glfw)\n"
                    "  if(TARGET glfw3::glfw)\n"
                    "    add_library(glfw INTERFACE IMPORTED)
"
                    "    set_target_properties(glfw PROPERTIES INTERFACE_LINK_LIBRARIES glfw3::glfw)
"
                    "  elseif(TARGET glfw3)\n"
                    "    add_library(glfw INTERFACE IMPORTED)
"
                    "    set_target_properties(glfw PROPERTIES INTERFACE_LINK_LIBRARIES glfw3)
"
                    "  else()\n"
                    "    # Try legacy FindGLFW3 variables.\n"
                    "    if(NOT DEFINED GLFW3_LIBRARY)\n"
                    "      find_package(glfw3 REQUIRED)\n"
                    "    endif()\n"
                    "    if(TARGET glfw)\n"
                    "      # nothing to do\n"
                    "    elseif(DEFINED GLFW3_LIBRARY OR DEFINED GLFW3_LIBRARIES)
"
                    "      add_library(glfw INTERFACE IMPORTED)
"
                    "      set(_GLFW_LINK_LIBS \"${GLFW3_LIBRARY}\")
"
                    "      if(DEFINED GLFW3_LIBRARIES)\n"
                    "        list(APPEND _GLFW_LINK_LIBS ${GLFW3_LIBRARIES})
"
                    "      endif()\n"
                    "      set_target_properties(glfw PROPERTIES INTERFACE_LINK_LIBRARIES \"${_GLFW_LINK_LIBS}\")
"
                    "      if(DEFINED GLFW3_INCLUDE_DIR)\n"
                    "        target_include_directories(glfw INTERFACE \"${GLFW3_INCLUDE_DIR}\")
"
                    "      endif()\n"
                    "    else()\n"
                    "      message(FATAL_ERROR \"GLFW found but no CMake target or GLFW3_LIBRARY provided.\")
"
                    "    endif()\n"
                    "  endif()\n"
                    "endif()\n"))))
              (inject-glfw-alias "sample/cmake/SampleDependencies.cmake")
              (inject-glfw-alias "simulate/cmake/SimulateDependencies.cmake")
              #t))
          (add-after 'install 'install-plugins
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (libdir (string-append out "/lib"))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     (libc (assoc-ref inputs "libc"))
                     (rpaths (cons libdir
                                   (append (if libc
                                               (list (string-append libc
                                                                    "/lib"))
                                               '())
                                           (if gcc-lib
                                               (list (string-append gcc-lib
                                                                    "/lib"))
                                               '()))))
                     (rpath (string-join rpaths ":"))
                     (names '("elasticity" "sensor" "sdf_plugin" "actuator"))
                     (patterns (map (lambda (n)
                                      (string-append "lib" n "\\.so$")) names))
                     (copied '()))
                (for-each (lambda (rx)
                            (let ((matches (find-files "." rx)))
                              (when (pair? matches)
                                (let* ((src (car matches))
                                       (dst libdir)
                                       (out-so (string-append dst "/"
                                                              (basename src))))
                                  (install-file src dst)
                                  ;; Set RPATH so plugins find libmujoco and toolchains.
                                  (make-file-writable out-so)
                                  (invoke "patchelf" "--set-rpath" rpath
                                          out-so)
                                  (set! copied
                                        (cons out-so copied)))))) patterns)
                (format #t "Installed ~a MuJoCo plugin libraries into ~a~%"
                        (length copied) libdir) #t)))
          (add-after 'install-plugins 'wrap-binaries
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (bin (string-append out "/bin"))
                     (lib (string-append out "/lib"))
                     (plugin-files (filter file-exists?
                                           (map (lambda (n)
                                                  (string-append lib "/" n))
                                                '("libactuator.so"
                                                  "libelasticity.so"
                                                  "libsdf_plugin.so"
                                                  "libsensor.so")))))
                (define (wrap-one name)
                  (let ((p (string-append bin "/" name)))
                    (when (file-exists? p)
                      (let ((envs (append `(("MUJOCO_PLUGIN_PATH" ":" prefix
                                             (,lib)))
                                          (if (null? plugin-files)
                                              '()
                                              `(("LD_PRELOAD" " " prefix
                                                 (,@plugin-files)))))))
                        (apply wrap-program p envs)))))
                (for-each wrap-one
                          '("simulate" "basic" "record" "compile"
                            "dependencies" "testspeed")) #t)))
          (add-after 'wrap-binaries 'install-desktop-files
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (apps (string-append out "/share/applications"))
                     (bin (string-append out "/bin")))
                (mkdir-p apps)
                (define (write-desktop name exec comment)
                  (with-output-to-file (string-append apps "/" name ".desktop")
                    (lambda ()
                      (display (string-append "[Desktop Entry]\n"
                                "Type=Application\n"
                                "Name="
                                comment
                                "\n"
                                "Exec="
                                exec
                                " %f\n"
                                "Icon="
                                name
                                "\n"
                                "Terminal=false\n"
                                "Categories=Science;Education;Graphics;Utility;
"
                                "Keywords=physics;simulator;MuJoCo;\n")))))
                (write-desktop "org.mujoco.Simulate"
                               (string-append bin "/simulate")
                               "MuJoCo Simulate")
                (write-desktop "org.mujoco.Basic"
                               (string-append bin "/basic")
                               "MuJoCo Basic Sample")
                (write-desktop "org.mujoco.Record"
                               (string-append bin "/record")
                               "MuJoCo Record Sample")
                #t)))
          (add-after 'install-desktop-files 'install-icons
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (icons (string-append out "/share/icons/hicolor"))
                     (apps (string-append icons "/256x256/apps"))
                     (ico #$(file-append (package-source mujoco)
                                         "/dist/mujoco.ico"))
                     (dest (string-append apps "/org.mujoco.Simulate.png")))
                (mkdir-p apps)
                ;; Try first frame of ICO explicitly, resize to 256x256.
                (invoke "convert"
                        (string-append ico "[0]") "-resize" "256x256" dest)
                (unless (file-exists? dest)
                  (invoke "convert" ico "-resize" "256x256" dest))
                (when (file-exists? dest)
                  (let ((basic (string-append apps "/org.mujoco.Basic.png"))
                        (record (string-append apps "/org.mujoco.Record.png")))
                    (false-if-exception (delete-file basic))
                    (false-if-exception (delete-file record))
                    (symlink dest basic)
                    (symlink dest record)))
                #t))))))
    (inputs (list (list "glfw" glfw)
                  (list "gcc:lib" gcc "lib")))
    (native-inputs (append (list (list "cmake" cmake-minimal)
                                 (list "pkg-config" pkg-config)
                                 (list "ninja" ninja)
                                 (list "patchelf" patchelf)
                                 (list "imagemagick" imagemagick))
                           ;; Vendored third-party sources for FetchContent.
                           (list (list "lodepng-src"
                                       (origin
                                         (method git-fetch)
                                         (uri (git-reference (url
                                                              "https://github.com/lvandeve/lodepng.git")
                                                             (commit
                                                              "17d08dd26cac4d63f43af217ebd70318bfb8189c")))
                                         (file-name (git-file-name "lodepng"
                                                                   "git"))
                                         (sha256 (base32
                                                  "1703khw3j5v6qk989c6in96rpvvkayriywspxwwayqr5dpc3jz5y"))))
                                 (list "tinyxml2-src"
                                       (origin
                                         (method git-fetch)
                                         (uri (git-reference (url
                                                              "https://github.com/leethomason/tinyxml2.git")
                                                             (commit
                                                              "e6caeae85799003f4ca74ff26ee16a789bc2af48")))
                                         (file-name (git-file-name "tinyxml2"
                                                                   "git"))
                                         (sha256 (base32
                                                  "0s4r3ysc8zbahhpl6sd8rqlzid6v52qm5c9kpmsp3mgzbrd4b48s"))))
                                 (list "tinyobjloader-src"
                                       (origin
                                         (method git-fetch)
                                         (uri (git-reference (url
                                                              "https://github.com/tinyobjloader/tinyobjloader.git")
                                                             (commit
                                                              "1421a10d6ed9742f5b2c1766d22faa6cfbc56248")))
                                         (file-name (git-file-name
                                                     "tinyobjloader" "git"))
                                         (sha256 (base32
                                                  "03gbssdx9wd08fj7yq55031988d5zzlhmz4l8bj2a2lgymxqsggp"))))
                                 (list "libccd-src"
                                       (origin
                                         (method git-fetch)
                                         (uri (git-reference (url
                                                              "https://github.com/danfis/libccd.git")
                                                             (commit
                                                              "7931e764a19ef6b21b443376c699bbc9c6d4fba8")))
                                         (file-name (git-file-name "libccd"
                                                                   "git"))
                                         (sha256 (base32
                                                  "0sfmn5pd7k5kyhbxnd689xmsa5v843r7sska96dlysqpljd691jc"))))
                                 (list "qhull-src"
                                       (origin
                                         (method git-fetch)
                                         (uri (git-reference (url
                                                              "https://github.com/qhull/qhull.git")
                                                             (commit
                                                              "62ccc56af071eaa478bef6ed41fd7a55d3bb2d80")))
                                         (file-name (git-file-name "qhull"
                                                                   "git"))
                                         (sha256 (base32
                                                  "1z205prkzx63z3cps8s0h6hb2j9phly479v2ymasrz8b9ns4g34h"))))
                                 (list "trianglemeshdistance-src"
                                       (origin
                                         (method git-fetch)
                                         (uri (git-reference (url
                                                              "https://github.com/InteractiveComputerGraphics/TriangleMeshDistance.git")
                                                             (commit
                                                              "2cb643de1436e1ba8e2be49b07ec5491ac604457")))
                                         (file-name (git-file-name
                                                     "TriangleMeshDistance"
                                                     "git"))
                                         (sha256 (base32
                                                  "15ys0d2c08d57q4qk8dxpx9fg0hnhczjwrwx81a4m7afm90gqvx8"))))
                                 (list "marchingcubecpp-src"
                                       (origin
                                         (method git-fetch)
                                         (uri (git-reference (url
                                                              "https://github.com/aparis69/MarchingCubeCpp.git")
                                                             (commit
                                                              "f03a1b3ec29b1d7d865691ca8aea4f1eb2c2873d")))
                                         (file-name (git-file-name
                                                     "MarchingCubeCpp" "git"))
                                         (sha256 (base32
                                                  "077hgjd1w0nmxladjv9zmyv11pcryxkaqd32akpca0s9bb9a4izp")))))))
    (synopsis "MuJoCo physics simulator (C/C++ library)")
    (description
     "MuJoCo (Multi-Joint dynamics with Contact) is a physics engine for
research and development in robotics, biomechanics, graphics and animation.
This package builds the core C/C++ shared library and installs headers and
models; examples and Python bindings are not built.")
    (license license:asl2.0)))

(define-public python-gymnasium
  (package
    (name "python-gymnasium")
    (version "1.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "gymnasium" version))
       (sha256
        (base32 "0v5njl27fxdnqj4dwrh8z8akzc8ic7xvx6fvnf83lli86lkq0r2f"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-cloudpickle python-farama-notifications
                             python-numpy python-typing-extensions))
    (native-inputs (list python-array-api-extra
                         python-dill
                         python-pytest
                         python-scipy
                         python-setuptools
                         python-wheel))
    (home-page "https://github.com/Farama-Foundation/Gymnasium")
    (synopsis
     "A standard API for reinforcement learning and a diverse set of reference environments (formerly Gym).")
    (description
     "This package provides a standard API for reinforcement learning and a diverse
set of reference environments (formerly Gym).")
    (license license:expat)))

(define-public python-submitit
  (package
    (name "python-submitit")
    (version "1.5.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/facebookincubator/submitit")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0p2kpws925nxgi7ic48va7vzb936kq5vbp8ygxy8jbg2pc5sdza3"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-cloudpickle
                             python-typing-extensions))
    (native-inputs (list python-flit-core))
    (home-page "https://github.com/facebookincubator/submitit")
    (synopsis "Python toolbox for submitting jobs to Slurm")
    (description
     "Submitit provides a Python interface for submitting and managing jobs on
Slurm clusters, with local execution support for development.")
    (license license:expat)))

(define-public python-read-version
  (package
    (name "python-read-version")
    (version "0.3.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jwodder/read_version")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1klbdfyhxc3yz0dhmabag6dism7k5qc83b92a64d3y6n75bxlzcd"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/jwodder/read_version")
    (synopsis "Extract a project's __version__ variable")
    (description
     "Read-version extracts a Python project's @code{__version__} variable for
build tooling.")
    (license license:expat)))

(define-public python-hydra-submitit-launcher
  (package
    (name "python-hydra-submitit-launcher")
    (version "1.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hydra-submitit-launcher" version))
       (sha256
        (base32 "0d2abvqzq7v3i1fcjgb8s98miicd6v62py15p9haq3q2dns8wk71"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-hydra-core
                             python-submitit))
    (native-inputs (list python-read-version
                         python-setuptools))
    (home-page "https://github.com/facebookincubator/submitit")
    (synopsis "Submitit launcher plugin for Hydra applications")
    (description
     "Hydra-submitit-launcher adds Submitit-backed local and Slurm launchers to
Hydra applications.")
    (license license:expat)))

(define-public python-lightning
  (package
    (name "python-lightning")
    (version "2.6.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Lightning-AI/lightning")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09j373vm049za6crb50gnm4mh3jzdd3dw8xc1vp1zyg60sym8vwg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-fsspec
                             python-lightning-utilities
                             python-packaging
                             python-pytorch
                             python-pytorch-lightning
                             python-pyyaml
                             python-torchmetrics
                             python-tqdm
                             python-typing-extensions))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/Lightning-AI/lightning")
    (synopsis "Deep learning framework for PyTorch workflows")
    (description
     "Lightning provides the top-level Python package for the Lightning
ecosystem, including PyTorch Lightning integration.")
    (license license:asl2.0)))

(define-public python-lightning-cuda
  (package
    (inherit python-lightning)
    (name "python-lightning-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-lightning)
                         (replace "python-pytorch" python-pytorch-cuda)
                         (replace "python-pytorch-lightning"
                                  python-pytorch-lightning-cuda)
                         (replace "python-torchmetrics"
                                  python-torchmetrics-cuda)))))

(define-public python-richuru
  (package
    (name "python-richuru")
    (version "0.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "richuru" version))
       (sha256
        (base32 "1slhdnxppz27zwf311jk9c8a26l2s37gq96l7g2nfaqll3ricn41"))
       (modules '((guix build utils)))
       (snippet
        '(substitute* "pyproject.toml"
           (("pdm-pep517>=0.12.0")
            "pdm-backend")
           (("pdm\\.pep517\\.api")
            "pdm.backend")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-loguru
                             python-rich))
    (native-inputs (list python-pdm-backend))
    (home-page "https://pypi.org/project/richuru/")
    (synopsis "Bridge Loguru logging with Rich rendering")
    (description
     "Richuru integrates Loguru logging with Rich console rendering.")
    (license license:expat)))

(define-public python-minari
  (package
    (name "python-minari")
    (version "0.5.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "minari" version))
       (sha256
        (base32 "0jych19jsms9lbv7p02zyr1a2kx4lljds8vd9f0xbrhc7439nx4b"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-typer-extra
            (lambda _
              (for-each
               (lambda (file)
                 (when (file-exists? file)
                   (substitute* file
                     (("typer\\[all\\]")
                      "typer"))))
               '("pyproject.toml"
                 "setup.cfg"
                 "PKG-INFO"
                 "minari.egg-info/PKG-INFO"
                 "minari.egg-info/requires.txt")))))))
    (propagated-inputs (list python-gymnasium
                             python-h5py
                             python-numpy
                             python-packaging
                             python-typer
                             python-typing-extensions))
    (native-inputs (list python-setuptools))
    (home-page "https://farama.org")
    (synopsis "Format for offline reinforcement learning datasets")
    (description
     "Minari provides a standard format for offline reinforcement learning
datasets and related utilities.")
    (license license:expat)))

(define-public python-stable-pretraining
  (package
    (name "python-stable-pretraining")
    (version "0.1.7")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "stable_pretraining" version))
       (sha256
        (base32 "1hfknkd1dyar3scip67ridsp12aw6zag4s4j7ckf75yxcdci97j3"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-version-pins
            (lambda _
              ;; Guix carries Pillow 11.1 and Transformers 4.50.3, both
              ;; adequate for the APIs Stable Pretraining uses here.
              (substitute* "pyproject.toml"
                (("pillow>=11\\.3\\.0")
                 "pillow>=11.1.0")))))))
    (propagated-inputs (list python-datasets
                             python-hydra-core
                             python-hydra-submitit-launcher
                             python-lightning-cuda
                             python-loguru
                             python-matplotlib
                             python-minari
                             python-omegaconf-2.2
                             python-opencv-python-headless
                             python-opt-einsum
                             python-pandas
                             python-pillow
                             python-prettytable
                             python-pyarrow
                             python-pylance
                             python-pytorch-cuda
                             python-requests-cache
                             python-rich
                             python-richuru
                             python-scikit-learn
                             python-submitit
                             python-tabulate
                             python-timm
                             python-torchmetrics-cuda
                             python-torchvision-cuda
                             python-transformers
                             python-typer
                             python-wandb
                             python-zstandard))
    (native-inputs (list python-setuptools
                         python-setuptools-scm))
    (home-page "https://github.com/facebookresearch/stable-pretraining")
    (synopsis "Library for stable self-supervised pretraining")
    (description
     "Stable Pretraining provides training utilities and dataset transforms for
self-supervised learning workflows.")
    (license license:expat)))

(define-public python-proglog
  (package
    (name "python-proglog")
    (version "0.1.12")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Edinburgh-Genome-Foundry/proglog")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1wpnay6x01417wdi2m7mkvgwflgh1bmhn15anqq8nwiqclrx5l24"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-tqdm))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/Edinburgh-Genome-Foundry/proglog")
    (synopsis "Progress bar and logging manager")
    (description
     "Proglog provides progress bar and logging helpers for console, notebook,
and web applications.")
    (license license:expat)))

(define-public python-moviepy
  (package
    (name "python-moviepy")
    (version "2.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "moviepy" version))
       (sha256
        (base32 "1cdcvqb3xl44wv228fnj145b7vkh02j1ldid7rg4xsgc2mlba368"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-pillow-requirement
            (lambda _
              (substitute* '("pyproject.toml"
                             "PKG-INFO"
                             "moviepy.egg-info/PKG-INFO"
                             "moviepy.egg-info/requires.txt")
                (("pillow>=9\\.2\\.0,<12\\.0")
                 "pillow>=9.2.0,<13.0")
                (("pillow<12\\.0,>=9\\.2\\.0")
                 "pillow<13.0,>=9.2.0")))))))
    (propagated-inputs (list python-decorator
                             python-dotenv
                             python-imageio
                             python-imageio-ffmpeg
                             python-numpy
                             python-pillow
                             python-proglog))
    (native-inputs (list python-setuptools))
    (home-page "https://zulko.github.io/moviepy/")
    (synopsis "Video editing with Python")
    (description
     "MoviePy is a Python library for scripted video editing, compositing, and
format conversion.")
    (license license:expat)))

(define-public python-dm-env
  (package
    (name "python-dm-env")
    (version "1.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "dm-env" version))
       (sha256
        (base32 "1plk7pzzrd3yz5izzkhga45i99xy33icw5m5hv4y0facclffndm4"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-absl-py
                             python-dm-tree
                             python-numpy))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/google-deepmind/dm_env")
    (synopsis "Python interface for reinforcement learning environments")
    (description
     "Dm-env defines a common Python API for reinforcement learning
environments.")
    (license license:asl2.0)))

(define-public python-labmaze
  (package
    (name "python-labmaze")
    (version "1.0.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "labmaze" version))
       (sha256
        (base32 "0wxybs10l6a3yd95f8jdngqp3yg8r7smr5pif9lpv9s2804yg39f"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-bazel-output-root
            (lambda _
              (setenv "HOME" (getcwd))
              (setenv "JAVA_HOME" (dirname (dirname (which "javac"))))
              (substitute* "bazel/BUILD"
                (("@bazel_tools//platforms:linux")
                 "@platforms//os:linux")
                (("@bazel_tools//platforms:osx")
                 "@platforms//os:osx")
                (("@bazel_tools//platforms:windows")
                 "@platforms//os:windows"))
              (let ((distdir (string-append (getcwd) "/bazel-distdir")))
                (mkdir-p distdir)
                (for-each
                 (lambda (entry)
                   (copy-file (car entry)
                              (string-append distdir "/" (cadr entry))))
                 (list
                  (list #$(this-package-native-input "bazel-skylib")
                        "1.3.0.zip")
                  (list #$(this-package-native-input "abseil-cpp")
                        "20220623.1.zip")
                  (list #$(this-package-native-input "googletest")
                        "release-1.12.1.zip")
                  (list #$(this-package-native-input "pybind11")
                        "v2.10.1.zip")
                  (list #$(this-package-native-input "rules-cc")
                        "rules_cc-0.0.2.tar.gz")
                  (list #$(this-package-native-input "rules-java")
                        "rules_java-5.5.1.tar.gz"))))
              (substitute* "setup.py"
                (("        'build',")
                 (string-append
                  "        '--output_user_root=' + os.path.abspath(\n"
                  "            os.path.join(self.build_temp, 'bazel-root')),\n"
                  "        'build',\n"
                  "        '--distdir=' + os.path.abspath('bazel-distdir'),\n"
                  "        '--override_repository=platforms="
                   #$(this-package-native-input "bazel-platforms") "',"))))))))
    (propagated-inputs (list python-absl-py
                             python-numpy))
    (native-inputs
     `(("abseil-cpp"
        ,(origin
           (method url-fetch)
           (uri "https://github.com/abseil/abseil-cpp/archive/20220623.1.zip")
           (sha256
            (base32 "1wbykfga8b2wx8id1p0ff20w364hh9hgvmfsfskjcamn3i0pyw2l"))))
       ("bazel" ,bazel)
       ("bazel-platforms"
        ,(origin
           (method git-fetch)
           (uri (git-reference
                 (url "https://github.com/bazelbuild/platforms")
                 (commit "0.0.8")))
           (file-name (git-file-name "bazel-platforms" "0.0.8"))
           (sha256
            (base32 "1wx2348w49vxr3z9kjfls5zsrwr0div6r3irbvdlawan87sx5yfs"))))
       ("bazel-skylib"
        ,(origin
           (method url-fetch)
           (uri "https://github.com/bazelbuild/bazel-skylib/archive/1.3.0.zip")
           (sha256
            (base32 "0w9fvhyan751ncz31bs5bq0q9r7c9b9d51fnbsgdk53dqhzanmj7"))))
       ("googletest"
        ,(origin
           (method url-fetch)
           (uri "https://github.com/google/googletest/archive/release-1.12.1.zip")
           (sha256
            (base32 "1ckcszzagp97dwbaqc1p2z00rxi0szvr4pd8r45b6gidf4xlwmi4"))))
       ("openjdk" ,openjdk11 "jdk")
       ("pybind11"
        ,(origin
           (method url-fetch)
           (uri "https://github.com/pybind/pybind11/archive/v2.10.1.zip")
           (sha256
            (base32 "0xlr5sgi3b22ccz5x00c1lwzchqwl67i3kxs52lagl6gxxjl1ygw"))))
       ("rules-cc"
        ,(origin
           (method url-fetch)
           (uri "https://github.com/bazelbuild/rules_cc/releases/download/0.0.2/rules_cc-0.0.2.tar.gz")
           (sha256
            (base32 "1qkxprimrigf1jyhmhlcmwrhsfpdacpcggqyw8nmrs5caw4z9gsq"))))
       ("rules-java"
        ,(origin
           (method url-fetch)
           (uri "https://github.com/bazelbuild/rules_java/releases/download/5.5.1/rules_java-5.5.1.tar.gz")
           (sha256
            (base32 "1q4jyx4c4mb8whgwhwxlslp32avcd8wfnwn4qrxww6r5vhs8zf3k"))))
       ("python-setuptools" ,python-setuptools)))
    (home-page "https://github.com/google-deepmind/labmaze")
    (synopsis "Text maze generator from DeepMind Lab")
    (description
     "Labmaze provides maze generation utilities used by DeepMind control
environments.")
    (license license:asl2.0)))

(define-public python-mujoco
  (package
    (name "python-mujoco")
    (version (package-version mujoco))
    (source (package-source mujoco))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir
            (lambda _
              (setenv "MUJOCO_PATH" #$(this-package-input "mujoco"))
              (setenv "MUJOCO_PLUGIN_PATH"
                      (string-append #$(this-package-input "mujoco") "/lib"))
              (setenv "MUJOCO_CMAKE_ARGS"
                      (string-append
                       "-DMUJOCO_PYTHON_USE_SYSTEM_PYBIND11=OFF "
                       "-DCMAKE_INTERPROCEDURAL_OPTIMIZATION=OFF "
                       "-DCMAKE_BUILD_WITH_INSTALL_RPATH=ON "
                       "-DCMAKE_INSTALL_RPATH="
                       #$(this-package-input "mujoco") "/lib "
                       "-DFETCHCONTENT_FULLY_DISCONNECTED=ON "
                       "-DFETCHCONTENT_SOURCE_DIR_ABSEIL-CPP="
                       #$(this-package-native-input "abseil-cpp-src") " "
                       "-DFETCHCONTENT_SOURCE_DIR_EIGEN="
                       #$(this-package-native-input "eigen-src") " "
                       "-DFETCHCONTENT_SOURCE_DIR_LODEPNG="
                       #$(this-package-native-input "lodepng-src") " "
                       "-DFETCHCONTENT_SOURCE_DIR_PYBIND11="
                       #$(this-package-native-input "pybind11-src") " "
                       "-DMUJOCO_SIMULATE_USE_SYSTEM_GLFW=ON "
                       "-Dglfw3_DIR="
                       #$(this-package-input "glfw") "/lib/cmake/glfw3"))
              (chdir "python")))
          (add-after 'chdir 'copy-cmake-modules
            (lambda _
              ;; The PyPI sdist runs python/make_sdist.sh, which copies the
              ;; top-level MuJoCo CMake helper modules into mujoco/cmake.  We
              ;; build from the git checkout, so reproduce that source
              ;; preparation step here.
              (mkdir-p "mujoco/cmake")
              (for-each (lambda (file)
                          (install-file file "mujoco/cmake"))
                        (find-files "../cmake" "\\.cmake$"))
              (copy-recursively "../simulate" "mujoco/simulate")
              (substitute* "mujoco/simulate/cmake/SimulateDependencies.cmake"
                (("  TARGETS\n  glfw\n  EXCLUDE_FROM_ALL\n\\)")
                 (string-append
                  "  TARGETS\n  glfw\n  EXCLUDE_FROM_ALL\n)\n\n"
                  "if(MUJOCO_SIMULATE_USE_SYSTEM_GLFW AND NOT TARGET glfw)\n"
                  "  if(TARGET glfw3::glfw)\n"
                  "    add_library(glfw INTERFACE IMPORTED)\n"
                  "    set_target_properties(glfw PROPERTIES INTERFACE_LINK_LIBRARIES glfw3::glfw)\n"
                  "  elseif(TARGET glfw3)\n"
                  "    add_library(glfw INTERFACE IMPORTED)\n"
                  "    set_target_properties(glfw PROPERTIES INTERFACE_LINK_LIBRARIES glfw3)\n"
                  "  endif()\n"
                  "endif()")))))
          (add-after 'copy-cmake-modules 'generate-binding-sources
            (lambda _
              (setenv "PYTHONPATH" (string-append (getcwd) "/mujoco"))
              (with-output-to-file "mujoco/enum_traits.h"
                (lambda _
                  (invoke "python" "mujoco/codegen/generate_enum_traits.py")))
              (with-output-to-file "mujoco/function_traits.h"
                (lambda _
                  (invoke "python" "mujoco/codegen/generate_function_traits.py")))
              (with-output-to-file "mujoco/specs.cc.inc"
                (lambda _
                  (invoke "python" "mujoco/codegen/generate_spec_bindings.py")))))
          (add-after 'install 'set-extension-rpath
            (lambda* (#:key outputs inputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (string-append out "/lib/python"
                                          #$(version-major+minor
                                             (package-version python))
                                          "/site-packages/mujoco"))
                     (gcc-lib (dirname (search-input-file
                                        inputs "lib/libstdc++.so.6")))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (rpath (string-append site ":"
                                           "$ORIGIN:$ORIGIN/..:"
                                           #$(this-package-input "mujoco")
                                           "/lib:"
                                           #$(this-package-input "glfw")
                                           "/lib:"
                                           gcc-lib ":"
                                           (dirname ld.so))))
                (for-each (lambda (file)
                            (make-file-writable file)
                            (invoke "patchelf" "--set-rpath" rpath file))
                          (find-files site "\\.so$"))))))))
    (inputs (list `(,gcc "lib")
                  glibc
                  glfw
                  mujoco
                  patchelf))
    (propagated-inputs (list python-absl-py
                             python-etils
                             python-glfw
                             python-numpy
                             python-pyopengl))
    (native-inputs
     `(("abseil-cpp-src"
        ,(origin
           (method git-fetch)
           (uri (git-reference
                 (url "https://github.com/abseil/abseil-cpp.git")
                 (commit "d38452e1ee03523a208362186fd42248ff2609f6")))
           (file-name (git-file-name "abseil-cpp" "20250814.1"))
           (sha256
            (base32 "1wm2271hwy2pnfv9b5iy0y9xvbhiwffdf9i6s3dn89k630wh6928"))))
       ("cmake" ,cmake-minimal)
       ("eigen-src"
        ,(origin
           (method git-fetch)
           (uri (git-reference
                 (url "https://gitlab.com/libeigen/eigen.git")
                 (commit "4033cfcc1dd45b3cdf7285afd93556f2cfbe9425")))
           (file-name (git-file-name "eigen" "3.4.90"))
           (sha256
            (base32 "1rhy6pybkd6n8dy31pzavhiqn23r3xyk5vvilaq068axg5ndyn0k"))))
       ("lodepng-src"
        ,(origin
           (method git-fetch)
           (uri (git-reference
                 (url "https://github.com/lvandeve/lodepng.git")
                 (commit "17d08dd26cac4d63f43af217ebd70318bfb8189c")))
           (file-name (git-file-name "lodepng" "git"))
           (sha256
            (base32 "1703khw3j5v6qk989c6in96rpvvkayriywspxwwayqr5dpc3jz5y"))))
       ("pybind11-src"
        ,(origin
           (method git-fetch)
           (uri (git-reference
                 (url "https://github.com/pybind/pybind11")
                 (commit "e86205cb2ba070755d582856430c0f83c0af6694")))
           (file-name (git-file-name "pybind11" "3.0.1"))
           (sha256
            (base32 "1gpax61ndhbr1r179bbgavh50j3aylkddzvbklhyj51mq4d0sb36"))))
       ("python-setuptools" ,python-setuptools)))
    (home-page "https://github.com/google-deepmind/mujoco")
    (synopsis "Python bindings for the MuJoCo physics simulator")
    (description
     "This package provides Python bindings for the MuJoCo physics simulator,
built from source against the Guix MuJoCo C/C++ library.")
    (license license:asl2.0)))

(define-public python-dm-control
  (package
    (name "python-dm-control")
    (version "1.0.34")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "dm_control" version))
       (sha256
        (base32 "178462wfix82nsnx49wafj3cilyv2nzl2whq1s3vmizd4994yq0l"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-absl-py
                             python-dm-env
                             python-dm-tree
                             python-glfw
                             python-labmaze
                             python-lxml
                             python-mujoco
                             python-numpy
                             python-protobuf
                             python-pyopengl
                             python-pyparsing
                             python-requests
                             python-scipy
                             python-setuptools
                             python-tqdm))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/google-deepmind/dm_control")
    (synopsis "Continuous control environments")
    (description
     "Dm-control provides continuous control tasks and reinforcement learning
environments built on MuJoCo.")
    (license license:asl2.0)))

(define-public python-ogbench
  (package
    (name "python-ogbench")
    (version "1.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ogbench" version))
       (sha256
        (base32 "0pqwm2fb43zw70k8nddaag7lwsvwvkrvm0bvzf37fwf94mcrls6i"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-dm-control
                             python-gymnasium
                             python-imageio
                             python-mujoco))
    (native-inputs (list python-flit-core))
    (home-page "https://github.com/seohongpark/ogbench")
    (synopsis "Benchmark for offline goal-conditioned reinforcement learning")
    (description
     "OGBench provides environments and datasets for benchmarking offline
goal-conditioned reinforcement learning.")
    (license license:expat)))

(define-public python-pettingzoo
  (package
    (name "python-pettingzoo")
    (version "1.26.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pettingzoo" version))
       (sha256
        (base32 "084qci8sv2c1gzwbzjvnvs3cgvhz46dmifra5qph7gsi7iyhrbhv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-gymnasium
                             python-numpy))
    (native-inputs (list python-setuptools))
    (home-page "https://farama.org")
    (synopsis "Gymnasium API for multi-agent reinforcement learning")
    (description
     "PettingZoo provides multi-agent reinforcement learning environments with
a Gymnasium-style API.")
    (license license:expat)))

(define-public python-gymnasium-robotics
  (package
    (name "python-gymnasium-robotics")
    (version "1.4.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "gymnasium_robotics" version))
       (sha256
        (base32 "043049m76n423gdfkzns3djqxa325r7gfdkmx54r07j87nzlj7ni"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-gymnasium
                             python-imageio
                             python-jinja2
                             python-mujoco
                             python-numpy
                             python-packaging
                             python-pettingzoo
                             python-setuptools))
    (native-inputs (list python-setuptools))
    (home-page "https://farama.org")
    (synopsis "Robotics environments with the Gymnasium API")
    (description
     "Gymnasium Robotics provides MuJoCo robotics environments with the
Gymnasium API.")
    (license license:expat)))

(define-public python-minigrid
  (package
    (name "python-minigrid")
    (version "3.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "minigrid" version))
       (sha256
        (base32 "1bjnqcxsz04ysxb51dxz161zfhyr317xb5s5gmm9vabzb80q0fbb"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-gymnasium
                             python-numpy
                             python-pygame-ce))
    (native-inputs (list python-setuptools))
    (home-page "https://farama.org")
    (synopsis "Minimalistic gridworld reinforcement learning environments")
    (description
     "Minigrid provides small gridworld environments for reinforcement learning
experiments.")
    (license license:expat)))

(define-public python-gymnax
  (package
    (name "python-gymnax")
    (version "0.0.9")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/RobertTLange/gymnax")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ryfjb04lgq74qng4c1a3mwjnlh8gx5fhvkmnlh2bzd503sg6y59"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-flax
                             python-gymnasium
                             python-jax
                             python-matplotlib
                             python-seaborn))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/RobertTLange/gymnax")
    (synopsis "JAX implementations of Gym environments")
    (description
     "Gymnax provides JAX implementations of common Gym reinforcement learning
environments.")
    (license license:asl2.0)))

(define-public python-gymnax-cuda
  (package
    (inherit python-gymnax)
    (name "python-gymnax-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs python-gymnax)
                         (replace "python-flax" python-flax-cuda)
                         (replace "python-jax" python-jax-cuda)))))

(define-public python-craftax
  (package
    (name "python-craftax")
    (version "1.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/MichaelTMatthews/Craftax")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1i0bp8m1y5sxxmljnxafyl0gjw72d79l4phgfdkf5jmig7fjjyq1"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-chex
                             python-flax
                             python-gymnax
                             python-imageio
                             python-jax
                             python-matplotlib
                             python-numpy
                             python-pygame))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/MichaelTMatthews/Craftax")
    (synopsis "Open-world reinforcement learning environment")
    (description
     "Craftax provides an open-world environment for training reinforcement
learning agents.")
    (license license:expat)))

(define-public python-craftax-cuda
  (package
    (inherit python-craftax)
    (name "python-craftax-cuda")
    (arguments
     (substitute-keyword-arguments (package-arguments python-craftax)
       ((#:phases phases #~%standard-phases)
        #~(modify-phases #$phases
            ;; Importing Craftax imports JAX, which initializes the CUDA
            ;; plugin and probes for a device.  Build sandboxes need not have
            ;; a CUDA device visible, so validate this variant with runtime
            ;; smoke tests instead of the generic build-time import.
            (delete 'sanity-check)))))
    (propagated-inputs (modify-inputs (package-propagated-inputs python-craftax)
                         (replace "python-chex" python-chex-cuda)
                         (replace "python-flax" python-flax-cuda)
                         (replace "python-gymnax" python-gymnax-cuda)
                         (replace "python-jax" python-jax-cuda)))))

(define-public python-stable-baselines3
  (package
    (name "python-stable-baselines3")
    (version "2.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/DLR-RM/stable-baselines3")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "17jsqkl2mj4pkgdd01y4n3kbql661lzhi7d7hasdrdfkzdq69jvq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-cloudpickle
                             python-gymnasium
                             python-matplotlib
                             python-numpy
                             python-pandas
                             python-pytorch))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/DLR-RM/stable-baselines3")
    (synopsis "PyTorch reinforcement learning algorithms")
    (description
     "Stable-Baselines3 provides reliable PyTorch implementations of
reinforcement learning algorithms.")
    (license license:expat)))

(define-public python-stable-baselines3-cuda
  (package
    (inherit python-stable-baselines3)
    (name "python-stable-baselines3-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-stable-baselines3)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-ale-py
  (package
    (name "python-ale-py")
    (version "0.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ale_py" version))
       (sha256
        (base32 "1g0d0037livvs9s2fl0v0n1qzsphvcpss82lz6dkk784d9ml2c30"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (inputs (list opencv
                  sdl2
                  zlib))
    (propagated-inputs (list python-numpy))
    (native-inputs (list cmake
                         python-nanobind
                         python-scikit-build-core))
    (home-page "https://ale.farama.org/")
    (synopsis "Arcade Learning Environment Python interface")
    (description
     "ALE-Py provides Python bindings for the Arcade Learning Environment used
in Atari reinforcement learning benchmarks.")
    (license license:gpl2+)))

(define-public python-hdf5plugin
  (package
    (name "python-hdf5plugin")
    (version "6.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/silx-kit/hdf5plugin")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "08njd3nn1f41q4fxzzns8ik51md0hm475lal4j4qir6hpdmkfyvn"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'disable-host-cpu-tuning
            (lambda _
              (substitute* "setup.py"
                (("self\\.native_compile_args = \\(\"-march=native\",\\)")
                 "self.native_compile_args = ()")
                (("self\\.native_compile_args = \\(\"-mcpu=native\",\\)")
                 "self.native_compile_args = ()"))
              (setenv "HDF5PLUGIN_NATIVE" "False")
              (setenv "HDF5PLUGIN_SSSE3" "False")
              (setenv "HDF5PLUGIN_AVX2" "False")
              (setenv "HDF5PLUGIN_AVX512" "False"))))))
    (propagated-inputs (list python-h5py))
    (native-inputs (list python-numpy
                         python-py-cpuinfo
                         python-setuptools))
    (home-page "https://github.com/silx-kit/hdf5plugin")
    (synopsis "HDF5 compression filters for h5py")
    (description
     "Hdf5plugin provides dynamically loaded HDF5 compression filters for h5py.")
    (license license:expat)))

(define-public python-pymunk
  (package
    (name "python-pymunk")
    (version "7.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/viblo/pymunk")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0d0fk4y2xvbz51qdd6vrw7dg04ans5phk4papz4qnj9yg8995qjq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'unpack-munk2d
            (lambda _
              (when (file-exists? "Munk2D")
                (delete-file-recursively "Munk2D"))
              (copy-recursively #$(this-package-native-input "munk2d-source")
                                "Munk2D"))))))
    (propagated-inputs (list python-cffi))
    (native-inputs
     `(("python-cffi" ,python-cffi)
       ("python-setuptools" ,python-setuptools)
       ("munk2d-source" ,(origin
                           (method git-fetch)
                           (uri (git-reference
                                 (url "https://github.com/viblo/Munk2D")
                                 (commit "ade7ed72849e60289eefb7a41e79ae6322fefaf3")))
                           (file-name (git-file-name "munk2d" version))
                           (sha256
                            (base32
                             "09wh8yg2mp5y9cinv6a92i4lxy3rj4yylz85b58pcbacaqcih764"))))))
    (home-page "https://www.pymunk.org")
    (synopsis "Pythonic 2D physics library")
    (description
     "Pymunk is a Pythonic 2D rigid-body physics library based on Chipmunk.")
    (license license:expat)))

(define-public python-box2d-py
  (package
    (name "python-box2d-py")
    (version "2.3.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/openai/box2d-py")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0cmh10kd5vbcwfx7gd2zsrmx1kvdjhwrgvcrx2qdlr0z33wgxz7d"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (native-inputs (list python-setuptools
                         swig))
    (home-page "https://github.com/openai/box2d-py")
    (synopsis "Python bindings for Box2D")
    (description
     "Box2D-py provides Python bindings for the Box2D 2D physics engine.")
    (license license:zlib)))

(define-public python-lance-namespace-urllib3-client
  (package
    (name "python-lance-namespace-urllib3-client")
    (version "0.7.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "lance_namespace_urllib3_client" version))
       (sha256
        (base32 "1xhqkqrnzrbyg0zy89hhqhgda1j9zwgqsx1r62pdckxizxxcsgc5"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-dateutil
                             python-pydantic
                             python-typing-extensions
                             python-urllib3))
    (native-inputs (list python-hatchling))
    (home-page "https://github.com/lance-format/lance-namespace")
    (synopsis "Generated urllib3 client for Lance Namespace")
    (description
     "This package provides the generated urllib3 client for the Lance Namespace
OpenAPI specification.")
    (license license:asl2.0)))

(define-public python-lance-namespace
  (package
    (name "python-lance-namespace")
    (version "0.7.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "lance_namespace" version))
       (sha256
        (base32 "12knj82g0lh4k8illczs0q6gqrjh4kkh4rnkr2sg1i3kcyzfgmj3"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-lance-namespace-urllib3-client))
    (native-inputs (list python-hatchling))
    (home-page "https://github.com/lance-format/lance-namespace")
    (synopsis "Lance Namespace interface and plugin registry")
    (description
     "This package provides the Python interface and plugin registry for Lance
Namespace.")
    (license license:asl2.0)))

(define-public python-pylance
  (package
    (name "python-pylance")
    (version "6.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lancedb/lance")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0s9whcd4ngjp11hz3bix473xwwzha020yfxij133vs8n5wyfjnvj"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:tests? #f
      #:install-source? #f
      #:imported-modules `(,@%cargo-build-system-modules
                           ,@%pyproject-build-system-modules)
      #:modules '((guix build cargo-build-system)
                  ((guix build pyproject-build-system)
                   #:prefix py:)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir
            (lambda _
              ;; Upstream's Python build forces Haswell/AVX2 code generation
              ;; and LTO on x86_64.  Guix packages must remain
              ;; baseline-portable and reasonably buildable.
              (delete-file "python/.cargo/config.toml")
              (setenv "CARGO_PROFILE_RELEASE_LTO" "false")
              (setenv "CARGO_PROFILE_RELEASE_CODEGEN_UNITS" "16")
              (chdir "python")))
          (replace 'build
            (assoc-ref py:%standard-phases 'build))
          (replace 'install
            (assoc-ref py:%standard-phases 'install)))))
    (inputs (cons* maturin
                   (myguix-cargo-inputs 'pylance)))
    (propagated-inputs (list python-lance-namespace
                             python-numpy
                             python-pyarrow))
    (native-inputs (list cmake
                         pkg-config
                         protobuf
                         python-wrapper))
    (home-page "https://github.com/lancedb/lance")
    (synopsis "Python bindings for the Lance columnar data format")
    (description
     "This package provides Python bindings for Lance, a columnar data format
designed for machine learning and random-access analytics workloads.")
    (license license:asl2.0)))

(define-public python-lancedb
  (package
    (name "python-lancedb")
    (version "0.30.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lancedb/lancedb")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1c3mvzpabcg2c61r8zgc2yj00xhkpcm1mc8l0sflv8cnsyxdmnhh"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:tests? #f
      #:install-source? #f
      #:imported-modules `(,@%cargo-build-system-modules
                           ,@%pyproject-build-system-modules)
      #:modules '((guix build cargo-build-system)
                  ((guix build pyproject-build-system)
                   #:prefix py:)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-release-version
            (lambda _
              ;; The v0.30.0 tag has stale local package versions in
              ;; python/Cargo.toml and Cargo.lock; keep the Python wheel
              ;; metadata aligned with the release tag.
              (substitute* "python/Cargo.toml"
                (("version = \"0\\.33\\.0\"")
                 "version = \"0.30.0\"")
                (("default = \\[\"remote\",  \"lancedb/aws\", \"lancedb/gcs\", \"lancedb/azure\", \"lancedb/dynamodb\", \"lancedb/oss\", \"lancedb/huggingface\"\\]")
                 "default = [\"remote\"]"))
              (substitute* "Cargo.lock"
                (("version = \"0\\.30\\.0-beta\\.1\"")
                 "version = \"0.30.0\"")
                (("version = \"0\\.33\\.0-beta\\.1\"")
                 "version = \"0.30.0\""))))
          (add-after 'patch-release-version 'chdir
            (lambda _
              (setenv "CARGO_PROFILE_RELEASE_LTO" "false")
              (setenv "CARGO_PROFILE_RELEASE_CODEGEN_UNITS" "16")
              (chdir "python")))
          (add-after 'patch-cargo-checksums 'drop-lockfile-checksums
            (lambda _
              ;; Cargo rejects registry checksums in Cargo.lock after Guix
              ;; replaces those sources with local directories.
              (substitute* "../Cargo.lock"
                (("checksum = \"[^\"]*\"\n")
                 ""))))
          (replace 'build
            (assoc-ref py:%standard-phases 'build))
          (replace 'install
            (assoc-ref py:%standard-phases 'install)))))
    (inputs (cons* maturin
                   (myguix-cargo-inputs 'lancedb-python)))
    (propagated-inputs (list python-deprecation
                             python-lance-namespace
                             python-numpy
                             python-overrides
                             python-packaging
                             python-pyarrow
                             python-pydantic
                             python-tqdm))
    (native-inputs (list cmake
                         pkg-config
                         protobuf
                         python-wrapper))
    (home-page "https://github.com/lancedb/lancedb")
    (synopsis "Serverless vector database for AI applications")
    (description
     "LanceDB is a serverless vector database for AI applications.  This package
provides the Python bindings built from source.")
    (license license:asl2.0)))

(define-public python-stable-worldmodel
  (package
    (name "python-stable-worldmodel")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/galilai-group/stable-worldmodel")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1z8snvn3ywpw0wia1h4kcyyz192msb0w665hadw3j60fl8ypnqyp"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'use-setuptools
            (lambda _
              (substitute* "pyproject.toml"
                (("version = \"0\\.0\\.6\"")
                 (string-append "version = \"" #$version "\""))
                (("  \"License :: OSI Approved :: MIT License\",\n")
                 "")
                (("requires = \\[\"uv_build>=0\\.9\\.21,<0\\.10\\.0\"\\]")
                 "requires = [\"setuptools\"]")
                (("build-backend = \"uv_build\"")
                 "build-backend = \"setuptools.build_meta\""))
              (call-with-output-file "setup.cfg"
                (lambda (port)
                  (display
                   (string-append
                    "[options]\n"
                    "packages = find:\n\n"
                    "[options.packages.find]\n"
                    "include = stable_worldmodel*\n")
                   port))))))))
    (propagated-inputs (list python-ale-py
                             python-array-api-compat
                             python-box2d-py
                             python-craftax-cuda
                             python-decord
                             python-dm-control
                             python-einops
                             python-flax-cuda
                             python-gymnasium
                             python-gymnasium-robotics
                             python-h5py
                             python-hdf5plugin
                             python-hydra-core
                             python-hydra-submitit-launcher
                             python-imageio
                             python-imageio-ffmpeg
                             python-jax-cuda
                             python-jaxlib-cuda
                             python-lancedb
                             python-loguru
                             python-minigrid
                             python-moviepy
                             python-mujoco
                             python-matplotlib
                             python-numpy
                             python-ogbench
                             python-opencv-python-headless
                             python-packaging
                             python-pillow
                             python-pyarrow
                             python-pygame
                             python-pymunk
                             python-pylance
                             python-pytorch-cuda
                             python-rich
                             python-shapely
                             python-stable-baselines3-cuda
                             python-stable-pretraining
                             python-tabulate
                             python-torchvision-cuda
                             python-tqdm
                             python-transformers
                             python-typer
                             python-wandb
                             swig))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/galilai-group/stable-worldmodel")
    (synopsis
     "Stable world model library for control and reinforcement learning")
    (description
     "Stable World Model provides tools for building, evaluating, and using world
models for control and reinforcement learning workflows.")
    (license license:expat)))

(define-public python-tianshou
  (package
    (name "python-tianshou")
    (version "1.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "tianshou" version))
       (sha256
        (base32 "0cl7yiv4fjhn19w8faa9z40jm4c80x0hbz1w8v2hljn0k724b7m7"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (native-inputs (list python-poetry-core))
    (home-page "https://github.com/thu-ml/tianshou")
    (synopsis "A Library for Deep Reinforcement Learning")
    (description
     "This package provides a Library for Deep Reinforcement Learning.")
    (license license:expat)))

(define-public python-thop
  (package
    (name "python-thop")
    (version "2.0.17")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ultralytics/thop")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ghdcgfnnjskl9z7c5q5k3q9062nhcfspwind1n5q3mknr4p1czd"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'rename-dist-to-thop
            (lambda _
              ;; Upstream publishes as "ultralytics-thop" on PyPI, but
              ;; RecBole requires the distribution name "thop".
              ;; Rename the project for packaging so pkg_resources can
              ;; resolve the requirement "thop>=0.1.1" during sanity-check.
              (when (file-exists? "pyproject.toml")
                (substitute* "pyproject.toml"
                  (("name = \"ultralytics-thop\"")
                   "name = \"thop\""))))))))
    (propagated-inputs (list python-numpy python-pytorch))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/ultralytics/thop")
    (synopsis "Compute FLOPs and parameter counts of PyTorch models")
    (description
     "THOP provides utilities to profile PyTorch models, including fast
computation of floating-point operations (FLOPs) and parameter counts.  This
package tracks the upstream Ultralytics fork used widely by Ultralytics
<projects.")
    (license license:agpl3+)))

(define-public python-thop-cuda
  (package
    (inherit python-thop)
    (name "python-thop-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs python-thop)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-recbole
  (package
    (name "python-recbole")
    (version "1.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "recbole" version))
       (sha256
        (base32 "1a6hm6lzy3qi5xjmvq5p3sdljnimqvbvslmcnmy2vipigfz982ph"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-dependencies
            (lambda _
              (when (file-exists? "setup.py")
                (substitute* "setup.py"
                  ((".*ray>=1\\.13\\.0, <=2\\.6\\.3.*\n")
                   "")
                  (("colorama==0\\.4\\.4")
                   "colorama>=0.4.4")
                  (("colorlog==4\\.7\\.2")
                   "colorlog>=4.7.2"))))))))
    (propagated-inputs (list python-colorama
                             python-colorlog
                             python-numpy
                             python-pandas
                             python-plotly
                             python-psutil
                             python-pyyaml
                             python-scikit-learn
                             python-scipy
                             python-tabulate
                             python-tensorboard
                             python-texttable
                             python-thop
                             python-pytorch
                             python-tqdm))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/RUCAIBox/RecBole")
    (synopsis "A unified, comprehensive and efficient recommendation library")
    (description
     "This package provides a unified, comprehensive and efficient recommendation
library.")
    (license license:expat)))

(define-public python-recbole-cuda
  (package
    (inherit python-recbole)
    (name "python-recbole-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-recbole)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-setuptools-git-versioning
  (package
    (name "python-setuptools-git-versioning")
    (version "2.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "setuptools_git_versioning" version))
       (sha256
        (base32 "08cr0lm0949mvphc48zflbr6rnb1qnzprlj3nfv57ffgn65mpvva"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-packaging python-setuptools))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://setuptools-git-versioning.readthedocs.io")
    (synopsis
     "Use git repo data for building a version number according PEP-440")
    (description
     "Use git repo data for building a version number according PEP-440.")
    (license license:expat)))

(define-public python-logistro
  (package
    (name "python-logistro")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "logistro" version))
       (sha256
        (base32 "058z3qvnwss9vq3ahb3kwq8jl516imdm3iv70yg69kj2b269mv4a"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-setuptools python-setuptools-git-versioning
                         python-wheel))
    (home-page #f)
    (synopsis "Simple wrapper over logging for a couple basic features")
    (description "Simple wrapper over logging for a couple basic features.")
    (license #f)))

(define-public python-choreographer
  (package
    (name "python-choreographer")
    (version "1.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "choreographer" version))
       (sha256
        (base32 "0inkg58d3269wn81kbpwj172y1wykvk3jqa7w5l1vj6vndpaykn9"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-logistro python-simplejson))
    (native-inputs (list python-setuptools python-setuptools-git-versioning
                         python-wheel))
    (home-page #f)
    (synopsis "Devtools Protocol implementation for chrome.")
    (description "Devtools Protocol implementation for chrome.")
    (license #f)))

(define-public python-kaleido
  (package
    (name "python-kaleido")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "kaleido" version))
       (sha256
        (base32 "1djjmfqb6raw93nf0j58dd8yzs5zqals9glslvpk9h6laqx70isp"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'sanity-check)
          (add-after 'unpack 'relax-dependencies
            (lambda _
              (when (file-exists? "pyproject.toml")
                (substitute* "pyproject.toml"
                  (("pytest-timeout>=2\\.4\\.0")
                   "pytest-timeout>=2.3.1")
                  (("orjson>=3\\.10\\.15")
                   "orjson>=3.9.7"))))))))
    (propagated-inputs (list python-choreographer python-logistro
                             python-orjson python-packaging
                             python-pytest-timeout))
    (native-inputs (list python-setuptools
                         python-setuptools-git-versioning
                         python-wheel
                         python-pytest
                         python-pytest-asyncio
                         python-plotly))
    (home-page #f)
    (synopsis "Plotly graph export library")
    (description "Plotly graph export library.")
    (license #f)))

(define-public python-optuna
  (package
    (name "python-optuna")
    (version "4.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "optuna" version))
       (sha256
        (base32 "1fj2k7wxj0d26lndarvmqhln2r0qqa5ps1cmlbg49mys2vd48j16"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-alembic
                             python-colorlog
                             python-numpy
                             python-packaging
                             python-pyyaml
                             python-sqlalchemy
                             python-tqdm))
    (native-inputs (list python-coverage
                         python-fakeredis
                         python-grpcio
                         python-kaleido
                         python-moto
                         python-protobuf
                         python-pytest
                         python-pytest-xdist
                         python-scipy
                         python-setuptools
                         python-pytorch
                         python-wheel))
    (home-page #f)
    (synopsis "A hyperparameter optimization framework")
    (description
     "This package provides a hyperparameter optimization framework.")
    (license #f)))

(define-public python-webdataset
  (package
    (name "python-webdataset")
    (version "1.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "webdataset" version))
       (sha256
        (base32 "1d5azlddclwghghip9kn0r0nlb2fl9l8g99hak64dykwhaz9h13z"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-braceexpand python-numpy python-pyyaml))
    (native-inputs (list python-autoflake
                         python-bandit
                         python-black
                         python-bump2version
                         python-diffusers
                         python-flake8
                         python-icecream
                         python-imageio
                         python-isort
                         python-jupyter
                         python-jupyterlab
                         python-lmdb
                         python-matplotlib
                         python-mkdocs-next
                         python-mkdocs-autorefs
                         python-mkdocs-jupyter
                         python-mkdocs-material
                         python-mkdocs-material-extensions-next
                         python-mkdocs-minify-plugin
                         python-mkdocstrings
                         python-mkdocstrings
                         python-msgpack
                         python-mypy
                         python-nbconvert
                         python-notebook
                         python-papermill
                         python-pdm
                         python-pillow
                         pre-commit
                         python-pydocstyle
                         python-pytest
                         python-pytest-cov
                         python-pytorch-lightning
                         python-ruff
                         python-scipy
                         python-setuptools
                         python-pytorch
                         python-torchvision
                         python-transformers
                         python-twine
                         python-typer
                         python-types-pyyaml
                         python-wheel))
    (home-page #f)
    (synopsis
     "High performance storage and I/O for deep learning and data processing.")
    (description
     "High performance storage and I/O for deep learning and data processing.")
    (license #f)))

(define-public python-webdataset-cuda
  (package
    (inherit python-webdataset)
    (name "python-webdataset-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-webdataset)
                         (replace "python-pytorch" python-pytorch-cuda)
                         (replace "python-torchvision" python-torchvision-cuda)))))

(define-public python-torchlibrosa
  (package
    (name "python-torchlibrosa")
    (version "0.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "torchlibrosa" version))
       (sha256
        (base32 "0a200kpw97j80bpcqy3nws3bmxr90bqz6k930qd19d69z7nvxa32"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-librosa python-numpy python-pytorch))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/qiuqiangkong/torchlibrosa")
    (synopsis "PyTorch implemention of part of librosa functions.")
    (description "@code{PyTorch} implemention of part of librosa functions.")
    (license license:expat)))

(define-public python-torchlibrosa-cuda
  (package
    (inherit python-torchlibrosa)
    (name "python-torchlibrosa-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torchlibrosa)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-laion-clap
  (package
    (name "python-laion-clap")
    (version "1.1.7")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "laion_clap" version))
       (sha256
        (base32 "15s3c1bbpa87zv3n5n602fylx08lkhmfz1b6gpv482cydciwbfcs"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Avoid network access during import triggered by data.py creating a
      ;; BertTokenizer at module import time. This breaks Guix's offline build
      ;; sanity-check phase. Patch it to try local cache only and fall back to
      ;; a harmless None when unavailable.
      #:phases '(modify-phases %standard-phases
                  (add-after 'unpack 'avoid-online-downloads-on-import
                    (lambda _
                      (let* ((data-target "src/laion_clap/training/data.py")
                             (init-target "src/laion_clap/__init__.py"))
                        (when (file-exists? data-target)
                          (substitute* data-target
                            (("bert_tokenizer\\s*=\\s*BertTokenizer\\.from_pretrained\\(\\\"bert-base-uncased\\\"\\)"
                              all)
                             (string-append "import warnings\n"
                              "try:\n"
                              "    bert_tokenizer = BertTokenizer.from_pretrained(\"bert-base-uncased\", local_files_only=True)
"
                              "except Exception as e:\n"
                              "    warnings.warn(f\"Skipping online pretrained model load during import: {e}\")
"
                              "    bert_tokenizer = None\n"))
                            (("roberta_tokenizer\\s*=\\s*RobertaTokenizer\\.from_pretrained\\(\\\"roberta-base\\\"\\)"
                              all)
                             (string-append "import warnings\n"
                              "try:\n"
                              "    roberta_tokenizer = RobertaTokenizer.from_pretrained(\"roberta-base\", local_files_only=True)
"
                              "except Exception as e:\n"
                              "    warnings.warn(f\"Skipping online pretrained model load during import: {e}\")
"
                              "    roberta_tokenizer = None\n"))))
                        ;; Inject lazy loader and remove warnings in data.py
                        (when (file-exists? data-target)
                          (substitute* data-target
                            (("^[[:space:]]*warnings\\.warn\\(.*\\)$" all)
                             "")))
                        (when (file-exists? data-target)
                          (substitute* data-target
                            (("^bert_tokenizer = None$" all)
                             (string-append "bert_tokenizer = None\n"
                              "try:\n"
                              "    _LazyLoad\n"
                              "except NameError:\n"
                              "    class _LazyLoad:\n"
                              "        def __init__(self, local_loader, remote_loader=None):
"
                              "            self._local_loader = local_loader
"
                              "            self._remote_loader = remote_loader
"
                              "            self._obj = None\n"
                              "        def _load(self):\n"
                              "            if self._obj is None:\n"
                              "                try:\n"
                              "                    self._obj = self._local_loader()
"
                              "                except Exception:\n"
                              "                    if self._remote_loader is None:
"
                              "                        raise\n"
                              "                    self._obj = self._remote_loader()
"
                              "            return self._obj\n"
                              "        def __getattr__(self, name):\n"
                              "            return getattr(self._load(), name)
"
                              "\n"
                              "bert_tokenizer = _LazyLoad(\n"
                              "    lambda: BertTokenizer.from_pretrained(\"bert-base-uncased\", local_files_only=True),
"
                              "    lambda: BertTokenizer.from_pretrained(\"bert-base-uncased\")
"
                              ")\n"))
                            (("^roberta_tokenizer = None$" all)
                             (string-append "roberta_tokenizer = None\n"
                              "try:\n"
                              "    _LazyLoad\n"
                              "except NameError:\n"
                              "    class _LazyLoad:\n"
                              "        def __init__(self, local_loader, remote_loader=None):
"
                              "            self._local_loader = local_loader
"
                              "            self._remote_loader = remote_loader
"
                              "            self._obj = None\n"
                              "        def _load(self):\n"
                              "            if self._obj is None:\n"
                              "                try:\n"
                              "                    self._obj = self._local_loader()
"
                              "                except Exception:\n"
                              "                    if self._remote_loader is None:
"
                              "                        raise\n"
                              "                    self._obj = self._remote_loader()
"
                              "            return self._obj\n"
                              "        def __getattr__(self, name):\n"
                              "            return getattr(self._load(), name)
"
                              "\n"
                              "roberta_tokenizer = _LazyLoad(\n"
                              "    lambda: RobertaTokenizer.from_pretrained(\"roberta-base\", local_files_only=True),
"
                              "    lambda: RobertaTokenizer.from_pretrained(\"roberta-base\")
"
                              ")\n"))))
                        (when (file-exists? init-target)
                          (substitute* init-target
                            (("^from \\.hook import CLAP_Module" all)
                             (string-append "import warnings\n"
                              "try:\n"
                              "    from .hook import CLAP_Module\n"
                              "except Exception as e:\n"
                              "    warnings.warn(f\"Skipping optional import during init: {e}\")
"
                              "    CLAP_Module = None\n"))))
                        ;; Remove warnings from __init__.py too.
                        (when (file-exists? init-target)
                          (substitute* init-target
                            (("^[[:space:]]*warnings\\.warn\\(.*\\)$" all)
                             "")))))))))
    (propagated-inputs (list python-braceexpand
                             python-ftfy
                             python-h5py
                             python-librosa
                             python-llvmlite
                             python-numpy
                             python-pandas
                             python-progressbar
                             python-regex
                             python-scikit-learn
                             python-scipy
                             python-soundfile
                             python-torchlibrosa
                             python-torchvision
                             python-tqdm
                             python-transformers
                             python-wandb
                             python-webdataset
                             python-wget))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/LAION-AI/CLAP")
    (synopsis "Contrastive Language-Audio Pretraining Model from LAION")
    (description "Contrastive Language-Audio Pretraining Model from LAION.")
    (license license:cc0)))

(define-public python-laion-clap-cuda
  (package
    (inherit python-laion-clap)
    (name "python-laion-clap-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-laion-clap)
                         (replace "python-pytorch" python-pytorch-cuda)
                         (replace "python-torchlibrosa"
                                  python-torchlibrosa-cuda)
                         (replace "python-torchvision" python-torchvision-cuda)
                         (replace "python-webdataset" python-webdataset-cuda)))))

(define-public python-open-clip-torch
  (package
    (name "python-open-clip-torch")
    (version "3.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "open_clip_torch" version))
       (sha256
        (base32 "01i59jbw4n5yp8rwfnjqfkfi62ms5xvgl6a8qsvhzi6c28q79dv2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-ftfy
                             python-huggingface-hub
                             python-regex
                             python-safetensors
                             python-timm
                             python-pytorch
                             python-torchvision
                             python-tqdm))
    (native-inputs (list python-pdm-backend python-pytest))
    (home-page "https://github.com/mlfoundations/open_clip")
    (synopsis
     "Open reproduction of consastive language-image pretraining (CLIP) and related.")
    (description
     "Open reproduction of consastive language-image pretraining (CLIP) and related.")
    (license license:expat)))

(define-public python-open-clip-torch-cuda
  (package
    (inherit python-open-clip-torch)
    (name "python-open-clip-torch-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-open-clip-torch)
                         (replace "python-pytorch" python-pytorch-cuda)
                         (replace "python-torchvision" python-torchvision-cuda)))))

(define-public python-axial-positional-embedding
  (package
    (name "python-axial-positional-embedding")
    (version "0.3.12")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "axial_positional_embedding" version))
       (sha256
        (base32 "05xw61hrvg07bqbbj0l274fkzihgzckysdhbsb9x984g5ws8zn8h"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-einops python-pytorch))
    (native-inputs (list python-hatchling))
    (home-page "https://pypi.org/project/axial_positional_embedding/")
    (synopsis "Axial Positional Embedding")
    (description "Axial Positional Embedding.")
    (license license:expat)))

(define-public python-axial-positional-embedding-cuda
  (package
    (inherit python-axial-positional-embedding)
    (name "python-axial-positional-embedding-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-axial-positional-embedding)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-hyper-connections
  (package
    (name "python-hyper-connections")
    (version "0.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hyper_connections" version))
       (sha256
        (base32 "081fmidcwc0mml6lkp7mah083wg2wn85fal5p14xclkdxjh50y79"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-einops python-pytorch))
    (native-inputs (list python-hatchling))
    (home-page "https://pypi.org/project/hyper-connections/")
    (synopsis "Hyper-Connections")
    (description "Hyper-Connections.")
    (license license:expat)))

(define-public python-hyper-connections-cuda
  (package
    (inherit python-hyper-connections)
    (name "python-hyper-connections-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-hyper-connections)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-local-attention
  (package
    (name "python-local-attention")
    (version "1.11.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lucidrains/local-attention")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ib2dd46w7mvf2kk6ahfy9rcg1y3rl4yf2wgxpgm4zj0n804y06s"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-einops python-hyper-connections
                             python-pytorch))
    (native-inputs (list python-setuptools python-wheel python-pytest))
    (home-page "https://github.com/lucidrains/local-attention")
    (synopsis "Local attention, window with lookback, for language modeling")
    (description
     "Local attention, window with lookback, for language modeling.")
    (license license:expat)))

(define-public python-local-attention-cuda
  (package
    (inherit python-local-attention)
    (name "python-local-attention-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-local-attention)
                         (replace "python-hyper-connections"
                                  python-hyper-connections-cuda)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-linformer
  (package
    (name "python-linformer")
    (version "0.2.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lucidrains/linformer")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1c94zssa97jsv1sirrh6qg7wsk7plaxlhmsphb8fy50z0hzxbpnw"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-pytorch))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/lucidrains/linformer")
    (synopsis "Linformer implementation in Pytorch")
    (description "Linformer implementation in Pytorch.")
    (license license:expat)))

(define-public python-linformer-cuda
  (package
    (inherit python-linformer)
    (name "python-linformer-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-linformer)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-colt5-attention
  (package
    (name "python-colt5-attention")
    (version "0.11.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lucidrains/CoLT5-attention")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0sfi7xlqysl1yk2hl4fq4jsz7j074k2v204ipz0wmfwqklynng41"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-einops python-local-attention
                             python-packaging python-pytorch))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/lucidrains/CoLT5-attention")
    (synopsis "Conditionally Routed Attention")
    (description "Conditionally Routed Attention.")
    (license license:expat)))

(define-public python-colt5-attention-cuda
  (package
    (inherit python-colt5-attention)
    (name "python-colt5-attention-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-colt5-attention)
                         (replace "python-local-attention"
                                  python-local-attention-cuda)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-product-key-memory
  (package
    (name "python-product-key-memory")
    (version "0.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "product_key_memory" version))
       (sha256
        (base32 "0ajs0vppvhl4hqy26j8h7r8g887gzs9sdz0bfkk2aam63pkix5p4"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-colt5-attention python-einops
                             python-pytorch))
    (native-inputs (list python-hatchling))
    (home-page "https://github.com/lucidrains/product-key-memory")
    (synopsis "Product Key Memory")
    (description "Product Key Memory.")
    (license license:expat)))

(define-public python-product-key-memory-cuda
  (package
    (inherit python-product-key-memory)
    (name "python-product-key-memory-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-product-key-memory)
                         (replace "python-colt5-attention"
                                  python-colt5-attention-cuda)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-linear-attention-transformer
  (package
    (name "python-linear-attention-transformer")
    (version "0.19.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lucidrains/linear-attention-transformer")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07llz3613lkm03zk891cs6vx0884jf46ns7mv99cblhrmamv4zg8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-axial-positional-embedding
                             python-einops
                             python-linformer
                             python-local-attention
                             python-product-key-memory
                             python-pytorch))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/lucidrains/linear-attention-transformer")
    (synopsis "Linear Attention Transformer")
    (description "Linear Attention Transformer.")
    (license license:expat)))

(define-public python-linear-attention-transformer-cuda
  (package
    (inherit python-linear-attention-transformer)
    (name "python-linear-attention-transformer-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-linear-attention-transformer)
                         (replace "python-axial-positional-embedding"
                                  python-axial-positional-embedding-cuda)
                         (replace "python-linformer" python-linformer-cuda)
                         (replace "python-local-attention"
                                  python-local-attention-cuda)
                         (replace "python-product-key-memory"
                                  python-product-key-memory-cuda)
                         (replace "python-pytorch" python-pytorch-cuda)))))

(define-public python-skorch
  (package
    (name "python-skorch")
    (version "1.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "skorch" version))
       (sha256
        (base32 "001yv7hzyfk5h1fn33idhlq3d5fhpncmknid31gn0h1xzmgy9ylq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-numpy python-scikit-learn python-scipy
                             python-tabulate python-tqdm))
    (native-inputs (list python-flake8
                         python-flaky
                         python-future
                         python-pylint
                         python-pytest
                         python-pytest-cov
                         python-pytorch
                         python-setuptools
                         python-wheel))
    (home-page "https://github.com/skorch-dev/skorch")
    (synopsis "scikit-learn compatible neural network library for pytorch")
    (description "scikit-learn compatible neural network library for pytorch.")
    (license license:bsd-3)))

(define-public python-pytorch-msssim
  (package
    (name "python-pytorch-msssim")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/VainF/pytorch-msssim")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zqlj9lsmqs3c15r7rw5s9wpmysa4vr0x6qsxj11r0110jbn023f"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-pytorch))
    (native-inputs (list python-setuptools python-wheel python-pytest))
    (home-page "https://github.com/VainF/pytorch-msssim")
    (synopsis "Fast and differentiable MS-SSIM and SSIM for pytorch.")
    (description "Fast and differentiable MS-SSIM and SSIM for pytorch.")
    (license license:expat)))

(define-public python-compressai
  (package
    (name "python-compressai")
    (version "1.2.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/InterDigitalInc/CompressAI")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mc2lkn1l32vmbzdnlbaapap1797l4szsgasafdhfl371n5apbim"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-einops
                             python-matplotlib
                             python-numpy
                             python-pandas
                             python-pybind11
                             python-pytorch-msssim
                             python-scipy
                             python-setuptools
                             python-tomli
                             python-pytorch
                             python-pytorch-geometric
                             python-torchvision
                             python-tqdm
                             python-typing-extensions
                             python-wheel))
    (native-inputs (list python-black
                         python-flake8
                         python-flake8-bugbear
                         python-flake8-comprehensions
                         python-isort
                         python-mypy
                         python-plotly
                         python-pybind11
                         python-pytest
                         python-pytest-cov
                         python-ruff
                         python-setuptools
                         python-tomli
                         python-wheel))
    (home-page "https://github.com/InterDigitalInc/CompressAI")
    (synopsis
     "A PyTorch library and evaluation platform for end-to-end compression research")
    (description
     "This package provides a @code{PyTorch} library and evaluation platform for
end-to-end compression research.")
    (license #f)))

(define-public python-torchinfo
  (package
    (name "python-torchinfo")
    (version "1.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tyleryep/torchinfo")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0m77krkzw4i7x6xfzmpljmnsib64f4rj6slbdywcqkqsvziy1y54"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (native-inputs (list python-setuptools
                         python-wheel
                         python-pytest
                         python-numpy
                         python-pytorch
                         python-torchvision
                         python-compressai))
    (home-page "https://github.com/tyleryep/torchinfo")
    (synopsis
     "Model summary in PyTorch, based off of the original torchsummary.")
    (description
     "Model summary in @code{PyTorch}, based off of the original torchsummary.")
    (license license:expat)))

(define-public python-braindecode
  (package
    (name "python-braindecode")
    (version "1.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "braindecode" version))
       (sha256
        (base32 "0jpq5axp96yk4wmfsc2750jimv45zsxdka06rv05s4h43za62ldj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-docstring-inheritance
                             python-einops
                             python-h5py
                             python-joblib
                             python-linear-attention-transformer
                             python-matplotlib
                             python-mne
                             python-mne-bids
                             python-numpy
                             python-pandas
                             python-scipy-next
                             python-skorch
                             python-pytorch
                             python-torchaudio
                             python-torchinfo
                             python-wfdb))
    (native-inputs (list python-codecov
                         python-mypy
                         python-pytest
                         python-pytest-cov
                         python-pytest-cases
                         python-setuptools
                         python-wheel))
    (home-page "https://github.com/braindecode/braindecode")
    (synopsis "Deep learning software to decode EEG, ECG or MEG signals")
    (description "Deep learning software to decode EEG, ECG or MEG signals.")
    (license license:bsd-3)))

(define-public python-braindecode-cuda
  (package
    (inherit python-braindecode)
    (name "python-braindecode-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-braindecode)
                         (replace "python-linear-attention-transformer"
                                  python-linear-attention-transformer-cuda)
                         (replace "python-pytorch" python-pytorch-cuda)
                         (replace "python-torchaudio" python-torchaudio-cuda)))))

(define-public python-fvcore
  (package
    (name "python-fvcore")
    (version "0.1.5.post20221221")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "fvcore" version))
       (sha256
        (base32 "0q3q0gfpps3d5nxlnzhaam0256yi7r4j13n724f6bbkj0nwhpyzj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-iopath
                             python-numpy
                             python-pillow
                             python-pyyaml
                             python-tabulate
                             python-termcolor
                             python-tqdm
                             python-yacs))
    (native-inputs (list python-setuptools python-wheel python-pytest))
    (home-page "https://github.com/facebookresearch/fvcore")
    (synopsis
     "Collection of common code shared among different research projects in FAIR computer vision team")
    (description
     "Collection of common code shared among different research projects in FAIR
computer vision team.")
    (license license:asl2.0)))

(define-public python-pytorchvideo
  (package
    (name "python-pytorchvideo")
    (version "0.1.5")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pytorchvideo" version))
       (sha256
        (base32 "06rlys6352nhr9w5v3dss15rhmv6nlbyq34xllnl4w7bgx6458v9"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-av python-fvcore python-iopath
                             python-networkx python-parameterized))
    (native-inputs (list python-autoflake
                         python-black
                         python-bs4
                         python-coverage
                         python-decord
                         python-flake8
                         python-flake8-bugbear
                         python-flake8-comprehensions
                         python-isort
                         python-nbconvert
                         pre-commit
                         python-pytest
                         python-setuptools
                         python-sphinx
                         python-wheel))
    (home-page "https://github.com/facebookresearch/pytorchvideo")
    (synopsis "A video understanding deep learning library.")
    (description
     "This package provides a video understanding deep learning library.")
    (license license:asl2.0)))

(define-public python-pyriemann
  (package
    (name "python-pyriemann")
    (version "0.9")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyriemann" version))
       (sha256
        (base32 "00wqb6av50p4010hbvdmxmzcx00v606q8nzfgp5ppz0gyvsm4z4l"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f
       #:phases (modify-phases %standard-phases
                  (delete 'sanity-check)))) ;Skip because matplotlib requires numpy<2,>=1.21
    (propagated-inputs (list python-joblib python-matplotlib python-numpy
                             python-scikit-learn python-scipy))
    (native-inputs (list python-flake8 python-pytest python-seaborn
                         python-setuptools python-wheel))
    (home-page "https://pyriemann.readthedocs.io")
    (synopsis
     "Machine learning for multivariate data with Riemannian geometry")
    (description
     "Machine learning for multivariate data with Riemannian geometry.")
    (license license:bsd-3)))

(define-public python-edflib
  (package
    (name "python-edflib")
    (version "1.0.8")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "EDFlib-Python" version))
       (sha256
        (base32 "069f7ypzm7qzvlsi7a1pp5lpn8x36z4dsg2fqky3g7w0h1wkppj2"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-numpy))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://www.teuniz.net/edflib_python/")
    (synopsis
     "Library to read/write EDF+/BDF+ files written in pure Python by the same author as the original EDFlib.")
    (description
     "Library to read/write EDF+/BDF+ files written in pure Python by the same author
as the original EDFlib.")
    (license license:bsd-3)))

(define-public python-edfio
  (package
    (name "python-edfio")
    (version "0.4.11")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "edfio" version))
       (sha256
        (base32 "1g3lgf71nx1l01jqjggxadpjv8k7svhsdb2sr6pzx8jq60fs1bqf"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-numpy python-typing-extensions))
    (native-inputs (list python-hatch-vcs python-hatchling))
    (home-page "https://github.com/the-siesta-group/edfio")
    (synopsis "Read and write EDF/EDF+C/BDF/BDF+C files.")
    (description "Read and write EDF/EDF+C/BDF/BDF+C files.")
    (license license:asl2.0)))

(define-public python-moabb
  (package
    (name "python-moabb")
    (version "1.4.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "moabb" version))
       (sha256
        (base32 "1n1qwpiq0anbmmcvygg0kidcps9gds8hpd7y48lhbgvh08xxfhdp"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f
       #:phases (modify-phases %standard-phases
                  (delete 'sanity-check)))) ;Skip because matplotlib requires numpy<2,>=1.21
    (propagated-inputs (list python-coverage
                             python-edfio
                             python-edflib
                             python-h5py
                             python-matplotlib
                             python-memory-profiler
                             python-mne
                             python-mne-bids
                             python-numpy
                             python-pandas
                             python-pooch
                             python-pyriemann
                             python-pytest
                             python-pyyaml
                             python-requests
                             python-scikit-learn
                             python-scipy
                             python-seaborn
                             python-tqdm
                             python-urllib3))
    (native-inputs (list python-codecov
                         python-pytest
                         python-pytest-cov
                         python-pytest-xdist
                         python-pytest-cases
                         python-setuptools
                         python-wheel
                         python-filelock
                         python-optuna))
    (home-page "https://github.com/NeuroTechX/moabb")
    (synopsis "Mother of All BCI Benchmarks")
    (description "Mother of All BCI Benchmarks.")
    (license license:bsd-3)))

(define-public python-torchdyn
  (package
    (name "python-torchdyn")
    (version "1.0.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "torchdyn" version))
       (sha256
        (base32 "1gyd910k3jbpy0r3v9qca0v21yrr3pqil1nwclma9j6rwf2xfx1v"))))
    (build-system pyproject-build-system)
    (native-inputs (list poetry
                         python-setuptools-cpp
                         python-wheel
                         python-pytorch
                         python-torchcde
                         python-pytorch-lightning
                         python-scikit-learn))
    (home-page "https://github.com/DiffEqML/torchdyn")
    (synopsis
     "A PyTorch library entirely dedicated to neural differential equations, implicit models and related numerical methods.")
    (description
     "This package provides a @code{PyTorch} library entirely dedicated to neural
differential equations, implicit models and related numerical methods.")
    (license license:asl2.0)))

(define-public python-poethepoet
  (package
    (name "python-poethepoet")
    (version "0.10.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "poethepoet" version))
       (sha256
        (base32 "17713bbnm51mn6zkhjmqhbgwsippws2kwybh9i3dqy5rjjqprfbh"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))
    (propagated-inputs (list python-pastel python-pyyaml python-tomli))
    (native-inputs (list poetry python-setuptools python-pytest))
    (home-page "https://poethepoet.natn.io/")
    (synopsis "A task runner that works well with poetry and uv.")
    (description
     "This package provides a task runner that works well with poetry and uv.")
    (license license:expat)))

(define-public python-torchcfm
  (package
    (name "python-torchcfm")
    (version "1.0.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/atong01/conditional-flow-matching")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yz1s4imi1hp9qmf8ly574mz3siihjwf1r2hjy07blha92zwnml5"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-absl-py
                             python-ipywidgets
                             python-ipykernel
                             python-matplotlib
                             python-numpy
                             python-pandas
                             python-poethepoet
                             python-pot
                             python-scikit-learn
                             python-scipy
                             python-pytorch
                             python-tomlkit
                             python-torchsde
                             python-torchcde
                             python-torchdiffeq
                             python-torchdyn))
    (native-inputs (list python-pytest))
    (home-page "https://github.com/atong01/conditional-flow-matching")
    (synopsis
     "Conditional Flow Matching for Fast Continuous Normalizing Flow Training.")
    (description
     "Conditional Flow Matching for Fast Continuous Normalizing Flow Training.")
    (license license:expat)))

(define-public python-torchcfm-cuda
  (package
    (inherit python-torchdyn)
    (name "python-torchcfm-cuda")
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       python-torchcfm)
                         (replace "python-torchcde" python-torchcde-cuda)
                         (replace "python-torchsde" python-torchsde-cuda)
                         (replace "python-torch-diffeq"
                                  python-torch-diffeq-cuda)
                         (replace "python-pytorch" python-pytorch-cuda)))))

;; TODO: Lab-level R&D essential packages to add:
;; - python-pytorch3d: 3D deep learning with differentiable rendering
;; - python-detectron2: Facebook's detection/segmentation platform
;; - python-monai: Medical imaging deep learning framework
;; - python-imgaug: Advanced image augmentation library
;; - python-pytorch-ignite: High-level training abstractions
;; - python-fiftyone: Dataset visualization and debugging tool
;; - python-dvc: Data version control for ML
;; - python-aim: Lightweight experiment tracking
;; - python-lightning-bolts: Pre-built PyTorch Lightning models
