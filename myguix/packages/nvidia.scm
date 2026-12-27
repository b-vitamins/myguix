;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2020 Hebi Li <hebi@lihebi.com>
;;; Copyright © 2020 Malte Frank Gerdes <malte.f.gerdes@gmail.com>
;;; Copyright © 2020, 2021 Jean-Baptiste Volatier <jbv@pm.me>
;;; Copyright © 2020-2022 Jonathan Brielmaier <jonathan.brielmaier@web.de>
;;; Copyright © 2021 Pierre Langlois <pierre.langlois@gmx.com>
;;; Copyright © 2022, 2023 Petr Hodina <phodina@protonmail.com>
;;; Copyright © 2022 Alexey Abramov <levenson@mmer.org>
;;; Copyright © 2022, 2023, 2024 Hilton Chain <hako@ultrarare.space>
;;; Copyright © 2024 Nicolas Graves <ngraves@ngraves.fr>

(define-module (myguix packages nvidia)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages bootstrap)
  #:use-module (gnu packages check)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages commencement)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages cpp)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages m4)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-science)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages video)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages vulkan)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  #:use-module (guix build-system linux-module)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system trivial)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix search-paths)
  #:use-module ((guix licenses)
                #:prefix license-gnu:)
  #:use-module ((myguix licenses)
                #:prefix license:)
  #:use-module (myguix packages)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module ((myguix utils)
                #:select (package-input-grafting with-transformation/myguix))
  #:use-module (myguix packages linux)
  #:use-module (ice-9 match)
  #:export (replace-mesa))

(define-public %nvidia-environment-variable-regexps
  '("^__NV_" "^__GL_" ;NVIDIA OpenGL settings.
    "^__GLX_VENDOR_LIBRARY_NAME$" ;For GLVND.
    ;; NVIDIA PRIME Render Offload.
    "^__VK_LAYER_NV_optimus$"
    ;; NVIDIA NGX.
    "^__NGX_CONF_FILE$"
    "^PROTON_ENABLE_NGX_UPDATER$"
    ;; NVIDIA Smooth Motion.
    "^NVPRESENT_"
    ;; NVIDIA VDPAU settings.
    "^VDPAU_NVIDIA_"
    ;; CUDA runtime selection/tuning (useful in containers).
    "^CUDA_"
    "^NVIDIA_"
    "^CUPTI_"
    ;; Nsight tools.
    "^NCU_"
    "^NSYS_"
    ;; GSYNC control for Vulkan direct-to-display applications.
    "^VKDirectGSYNC(Compatible)?Allowed$"))


;;;
;;; NVIDIA driver checkouts
;;;

(define %nvidia-unbundle-libraries-580
  '(;; egl-gbm
    "libnvidia-egl-gbm\\.so\\."
    ;; egl-wayland
    "libnvidia-egl-wayland\\.so\\."
    ;; egl-x11
    "libnvidia-egl-xcb\\.so\\."
    "libnvidia-egl-xlib\\.so\\."
    ;; libglvnd
    "libEGL\\.so\\."
    "libGL\\.so\\."
    "libGLESv1_CM\\.so\\."
    "libGLESv2\\.so\\."
    "libGLX\\.so\\."
    "libGLdispatch\\.so\\."
    "libOpenGL\\.so\\."
    ;; nvidia-settings
    "libnvidia-gtk[23]\\.so\\."
    ;; opencl-icd-loader
    "libOpenCL\\.so\\."))

(define %nvidia-unbundle-libraries-590
  `(;; egl-wayland2
    "libnvidia-egl-wayland2\\.so\\."
    ,@%nvidia-unbundle-libraries-580))

(define (make-nvidia-driver-snippet unbundle-libraries)
  #~(begin
      (use-modules (guix build utils)
                   (ice-9 ftw)
                   (srfi srfi-1))
      (set-path-environment-variable "PATH"
                                     '("bin")
                                     '#+(list bash-minimal
                                              coreutils-minimal grep
                                              tar zstd))
      (let* ((this-file (last (scandir (getcwd)))))
        (invoke "sh" this-file "--extract-only" "--target" "extractdir")
        (for-each delete-file
                  (find-files "extractdir"
                              (string-join '#$unbundle-libraries "|")))
        (with-directory-excursion "extractdir"
          (invoke "tar"
                  "cvfa"
                  (string-append this-file ".tar")
                  "--mtime=1"
                  "--owner=root:0"
                  "--group=root:0" ;determinism
                  "--sort=name"
                  ".")
          (invoke "zstd"
                  (string-append this-file ".tar")))
        (rename-file (string-append "extractdir/" this-file ".tar.zst")
                     this-file))))

(define %nvidia-script-create-device-nodes
  (program-file "create-device-nodes.scm"
                (with-imported-modules '((guix build utils))
                  #~(begin
                      (use-modules (ice-9 regex)
                                   (rnrs io ports)
                                   (srfi srfi-1)
                                   (guix build utils))

                      (define %nvidia-character-devices
                        (call-with-input-file "/proc/devices"
                          (lambda (port)
                            (filter-map
                             (lambda (line)
                               (if (string-contains line "nvidia")
                                   (apply cons
                                          (reverse (string-tokenize line)))
                                   #f))
                             (string-split (get-string-all port) #\newline)))))

                      (define %nvidia-driver-device-minors
                        (let ((device-minor-regexp
                               (make-regexp "^Device Minor: \t (.*)")))
                          (append-map
                           (lambda (file)
                             (call-with-input-file file
                               (lambda (port)
                                 (filter-map
                                  (lambda (line)
                                    (let ((matched
                                           (regexp-exec device-minor-regexp
                                                        line)))
                                      (if matched
                                          (match:substring matched 1)
                                          #f)))
                                  (string-split (get-string-all port)
                                                #\newline)))))
                           (find-files "/proc/driver/nvidia/gpus/"
                                       "information$"))))

                      (define (create-device-node path name minor)
                        (let ((major (or (assoc-ref %nvidia-character-devices
                                                    name)
                                         (assoc-ref %nvidia-character-devices
                                                    "nvidia-frontend")))
                              (mknod #$(file-append coreutils "/bin/mknod")))
                          (system* mknod "-Zm0666" path "c" major minor)))

                      (define (main args)
                        (case (string->symbol (first args))
                          ((nvidia_modeset)
                           (create-device-node "/dev/nvidia-modeset"
                                               "nvidia-modeset" "254"))
                          ((nvidia_uvm)
                           (begin
                             (create-device-node "/dev/nvidia-uvm"
                                                 "nvidia-uvm" "0")
                             (create-device-node "/dev/nvidia-uvm-tools"
                                                 "nvidia-uvm" "1")))
                          ((nvidia)
                           (begin
                             (create-device-node "/dev/nvidiactl"
                                                 "nvidiactl" "255")
                             (for-each
                              (lambda (minor)
                                (create-device-node
                                 (string-append "/dev/nvidia" minor)
                                 "nvidia" minor))
                              %nvidia-driver-device-minors))))
                        (let ((caps-major
                               (assoc-ref %nvidia-character-devices
                                          "nvidia-caps")))
                          (when caps-major
                            (let ((caps-dir "/dev/nvidia-caps"))
                              (mkdir-p caps-dir)
                              (let ((cap1 (string-append caps-dir
                                                         "/nvidia-cap1"))
                                    (cap2 (string-append caps-dir
                                                         "/nvidia-cap2")))
                                (false-if-exception
                                 (begin
                                   (unless (file-exists? cap1)
                                     (create-device-node cap1
                                                         "nvidia-caps"
                                                         "1"))
                                   (chmod cap1 #o666)))
                                (false-if-exception
                                 (begin
                                   (unless (file-exists? cap2)
                                     (create-device-node cap2
                                                         "nvidia-caps"
                                                         "2"))
                                   (chmod cap2 #o666))))))))

                      (main (cdr (command-line)))))))

;; Adapted from
;; <https://github.com/Frogging-Family/nvidia-all/blob/master/60-nvidia.rules>
(define %nvidia-udev-rules
  (mixed-text-file "90-nvidia.rules"
   "# Make sure device nodes are present even when the DDX is not started for the Wayland/EGLStream case\n"
   "KERNEL==\"nvidia\", RUN+=\""
   %nvidia-script-create-device-nodes
   " nvidia\"\n"
   "KERNEL==\"nvidia_modeset\", RUN+=\""
   %nvidia-script-create-device-nodes
   " nvidia_modeset\"\n"
   "KERNEL==\"nvidia_uvm\", RUN+=\""
   %nvidia-script-create-device-nodes
   " nvidia_uvm\"\n\n"
   "# Allow non-root access to NVIDIA profiling capabilities devices (needed for Nsight Compute metrics).\n"
   "KERNEL==\"nvidia-cap[0-9]*\", MODE=\"0666\"\n\n"
   "# Enable runtime PM for NVIDIA VGA/3D controller devices\n"
   "ACTION==\"bind\", SUBSYSTEM==\"pci\", ATTR{vendor}==\"0x10de\", ATTR{class}==\"0x03[0-9]*\", TEST==\"power/control\", ATTR{power/control}=\"auto\"\n"
   "# Enable runtime PM for NVIDIA Audio devices\n"
   "ACTION==\"bind\", SUBSYSTEM==\"pci\", ATTR{vendor}==\"0x10de\", ATTR{class}==\"0x040300\", TEST==\"power/control\", ATTR{power/control}=\"auto\"\n"
   "# Enable runtime PM for NVIDIA USB xHCI Host Controller devices\n"
   "ACTION==\"bind\", SUBSYSTEM==\"pci\", ATTR{vendor}==\"0x10de\", ATTR{class}==\"0x0c0330\", TEST==\"power/control\", ATTR{power/control}=\"auto\"\n"
   "# Enable runtime PM for NVIDIA USB Type-C UCSI devices\n"
   "ACTION==\"bind\", SUBSYSTEM==\"pci\", ATTR{vendor}==\"0x10de\", ATTR{class}==\"0x0c8000\", TEST==\"power/control\", ATTR{power/control}=\"auto\"\n\n"
   "# Disable runtime PM for NVIDIA VGA/3D controller devices\n"
   "ACTION==\"unbind\", SUBSYSTEM==\"pci\", ATTR{vendor}==\"0x10de\", ATTR{class}==\"0x03[0-9]*\", TEST==\"power/control\", ATTR{power/control}=\"on\"\n"
   "# Disable runtime PM for NVIDIA Audio devices\n"
   "ACTION==\"unbind\", SUBSYSTEM==\"pci\", ATTR{vendor}==\"0x10de\", ATTR{class}==\"0x040300\", TEST==\"power/control\", ATTR{power/control}=\"on\"\n"
   "# Disable runtime PM for NVIDIA USB xHCI Host Controller devices\n"
   "ACTION==\"unbind\", SUBSYSTEM==\"pci\", ATTR{vendor}==\"0x10de\", ATTR{class}==\"0x0c0330\", TEST==\"power/control\", ATTR{power/control}=\"on\"\n"
   "# Disable runtime PM for NVIDIA USB Type-C UCSI devices\n"
   "ACTION==\"unbind\", SUBSYSTEM==\"pci\", ATTR{vendor}==\"0x10de\", ATTR{class}==\"0x0c8000\", TEST==\"power/control\", ATTR{power/control}=\"on\"\n"))


;;;
;;; NVIDIA driver dependencies
;;;

;; Define dependencies before NVIDIA driver definitions, since
;; binary-package-from-sources accesses non-delayed package fields.

(define-public egl-gbm
  (package
    (name "egl-gbm")
    (version "1.1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/egl-gbm")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1p9w7xc7zdrwxxiwmmhmsqf0jlzcgnrkgci2j5da4xzjasyf109s"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'patch-library-reference
            (lambda* (#:key outputs #:allow-other-keys)
              (let ((dir "share/egl/egl_external_platform.d"))
                (with-directory-excursion (in-vicinity #$output dir)
                  (substitute* "15_nvidia_gbm.json"
                    (("libnvidia-egl-.*\\.so\\.." lib)
                     (search-input-file
                      outputs (in-vicinity "lib" lib)))))))))))
    (native-inputs (list pkg-config))
    (inputs (list eglexternalplatform mesa-for-nvda))
    (synopsis "GBM EGL external platform library")
    (description
     "This package provides an EGL External Platform library implementation for
GBM EGL support.")
    (home-page "https://github.com/NVIDIA/egl-gbm")
    (license license-gnu:expat)))

(define-public egl-wayland2
  (package
    (inherit egl-wayland)
    (name "egl-wayland2")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/egl-wayland2")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15n6jf8kxkha0bxhjj9x720i88nqar8k6wkirav2izbi52vgxnji"))))
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'patch-library-reference
            (lambda* (#:key outputs #:allow-other-keys)
              (let ((dir "share/egl/egl_external_platform.d"))
                (with-directory-excursion (in-vicinity #$output dir)
                  (substitute* "09_nvidia_wayland2.json"
                    (("libnvidia-egl-.*\\.so\\.." lib)
                     (search-input-file
                      outputs (in-vicinity "lib" lib)))))))))))
    (inputs
     (modify-inputs (package-inputs egl-wayland)
       (replace "mesa" mesa-for-nvda)))
    (synopsis "Dma-buf-based Wayland external platform library")
    (description
     "This is a new implementation of the EGL External Platform Library for
Wayland (@code{EGL_KHR_platform_wayland}), using the NVIDIA driver's new
platform surface interface, which simplifies a lot of the library and improves
window resizing.")
    (home-page "https://github.com/NVIDIA/egl-wayland2")
    (license license-gnu:asl2.0)))

(define-public egl-x11
  (package
    (name "egl-x11")
    (version "1.0.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/egl-x11")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07d72z4dm2w9ys01li2v770j51zciahn0m5yn4bxrns7gxrylpsa"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'patch-library-reference
            (lambda* (#:key outputs #:allow-other-keys)
              (let ((dir "share/egl/egl_external_platform.d"))
                (with-directory-excursion (in-vicinity #$output dir)
                  (substitute* '("20_nvidia_xcb.json"
                                 "20_nvidia_xlib.json")
                    (("libnvidia-egl-.*\\.so\\.." lib)
                     (search-input-file
                      outputs (in-vicinity "lib" lib)))))))))))
    (native-inputs (list pkg-config))
    (inputs (list eglexternalplatform mesa-for-nvda))
    (synopsis "X11 and XCB EGL external platform library")
    (description
     "This package provides an EGL platform library for the NVIDIA driver to
support XWayland via xlib (using @code{EGL_KHR_platform_x11}) or xcb (using
@code{EGL_EXT_platform_xcb}).")
    (home-page "https://github.com/NVIDIA/egl-x11")
    (license license-gnu:expat)))


;;;
;;; NVIDIA drivers
;;;

(define-public nvidia-driver-580
  (package
    (name "nvidia-driver")
    (version "580.178.04")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.nvidia.com/XFree86/Linux-x86_64/"
             version "/NVIDIA-Linux-x86_64-" version ".run"))
       (file-name (string-append "NVIDIA-Linux-x86_64-" version))
       (sha256 (base32 "1yfnnsj3zwbj3rjssizala38244v2v8k7bjidxicpzsvwipahxar"))
       (modules '((guix build utils)))
       (snippet (make-nvidia-driver-snippet %nvidia-unbundle-libraries-580))))
    (build-system copy-build-system)
    (arguments
     (list
      #:modules '((guix build copy-build-system)
                  (guix build utils)
                  (ice-9 popen)
                  (ice-9 rdelim)
                  (ice-9 regex)
                  (srfi srfi-26))
      #:install-plan
      #~`((#$(match (or (%current-target-system)
                        (%current-system))
               ("i686-linux" "32")
               ("x86_64-linux" ".")
               (_ "."))
           "lib/"
           #:include-regexp ("^./[^/]+\\.so"))
          ("." "lib/nvidia/wine/"
           #:include-regexp ("_?nvngx.*?\\.dll$"))
          ("." "share/nvidia/"
           #:include-regexp ("nvidia-application-profiles|nvoptix.bin"))
          ("." "share/egl/egl_external_platform.d/"
           #:include-regexp ("(gbm|wayland|xcb|xlib)\\.json"))
          ("10_nvidia.json" "share/glvnd/egl_vendor.d/")
          ("90-nvidia.rules" "lib/udev/rules.d/")
          ("nvidia-drm-outputclass.conf" "share/X11/xorg.conf.d/")
          ("nvidia-dbus.conf" "share/dbus-1/system.d/")
          ("nvidia.icd" "etc/OpenCL/vendors/")
          ("nvidia_icd.json" "share/vulkan/icd.d/")
          ("nvidia_icd_vksc.json" "etc/vulkansc/icd.d/")
          ("nvidia_layers.json" "share/vulkan/implicit_layer.d/")
          ("sandboxutils-filelist.json" "share/nvidia/files.d/"))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (invoke "tar" "xvf" source)))
          (delete 'strip)
          (add-after 'unpack 'create-misc-files
            (lambda* (#:key inputs #:allow-other-keys)
              ;; EGL external platform configuraiton
              (substitute* '("10_nvidia_wayland.json" "15_nvidia_gbm.json"
                             "20_nvidia_xcb.json" "20_nvidia_xlib.json")
                (("libnvidia-egl-(wayland|gbm|xcb|xlib)\\.so\\.." all)
                 (search-input-file inputs
                                    (string-append "lib/" all))))

              ;; EGL vendor ICD configuration
              (substitute* "10_nvidia.json"
                (("libEGL_nvidia\\.so\\.." all)
                 (string-append #$output "/lib/" all)))

              ;; OpenCL vendor ICD configuration
              (substitute* "nvidia.icd"
                (("libnvidia-opencl\\.so\\.." all)
                 (string-append #$output "/lib/" all)))

              ;; Vulkan ICD & layer configuraiton
              (substitute* '("nvidia_icd.json" "nvidia_layers.json")
                (("libGLX_nvidia\\.so\\.." all)
                 (string-append #$output "/lib/" all))
                (("libnvidia-present\\.so\\.[0-9.]*" all)
                 (string-append #$output "/lib/" all)))

              ;; VulkanSC ICD configuration
              (substitute* "nvidia_icd_vksc.json"
                (("libnvidia-vksc-core\\.so\\.." all)
                 (string-append #$output "/lib/" all)))

              ;; Add udev rules.
              (symlink #$%nvidia-udev-rules "90-nvidia.rules")))
          (add-after 'install 'add-architecture-to-filename
            (lambda _
              (for-each (lambda (path)
                          (let* ((out #$output)
                                 (system #$(or (%current-target-system)
                                               (%current-system)))
                                 (dash (string-index system #\-))
                                 (arch (string-take system dash))

                                 (dot (string-index-right path #\.))
                                 (base (string-take path dot))
                                 (ext (string-drop path
                                                   (+ 1 dot))))
                            ;; <...>/nvidia.icd -> <...>/nvidia.x86_64.icd
                            ;; <...>/nvidia_icd.json -> <...>/nvidia_icd.x86_64.json
                            (rename-file (string-append out path)
                                         (string-append out
                                                        base
                                                        "."
                                                        arch
                                                        "."
                                                        ext))))
                        '("/etc/OpenCL/vendors/nvidia.icd"
                          "/share/egl/egl_external_platform.d/10_nvidia_wayland.json"
                          "/share/egl/egl_external_platform.d/15_nvidia_gbm.json"
                          "/share/egl/egl_external_platform.d/20_nvidia_xcb.json"
                          "/share/egl/egl_external_platform.d/20_nvidia_xlib.json"
                          "/share/glvnd/egl_vendor.d/10_nvidia.json"
                          "/share/vulkan/icd.d/nvidia_icd.json"
                          "/share/vulkan/implicit_layer.d/nvidia_layers.json"))))
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs #:allow-other-keys)
              (let* ((ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (rpath (string-join (cons* (dirname ld.so)
                                                (string-append #$output "/lib")
                                                (map (lambda (name)
                                                       (dirname (search-input-file
                                                                 inputs
                                                                 (string-append
                                                                  "lib/" name))))
                                                     '("libX11.so.6"
                                                       "libXext.so.6"
                                                       "libcrypto.so.1.1"
                                                       "libcrypto.so.3"
                                                       "libdbus-1.so.3"
                                                       "libdrm.so.2"
                                                       "libgbm.so.1"
                                                       "libgcc_s.so.1"
                                                       "libwayland-client.so.0"
                                                       "libxcb.so.1"))) ":")))
                (define (patch-elf file)
                  (format #t "Patching ~a ..." file)
                  (unless (string-contains file ".so")
                    (invoke "patchelf" "--set-interpreter" ld.so file))
                  (invoke "patchelf" "--set-rpath" rpath file)
                  (display " done\n"))

                (for-each (lambda (file)
                            (when (elf-file? file)
                              (patch-elf file)))
                          (find-files #$output)))))
          (add-after 'patch-elf 'wrap-program-580
            (lambda* (#:key inputs #:allow-other-keys)
              (let* ((lscpu (search-input-file inputs "bin/lscpu"))
                     (nvidia-powerd (string-append #$output "/bin/nvidia-powerd")))
                (when (file-exists? nvidia-powerd)
                  (wrap-program nvidia-powerd
                    `("PATH" = (,(dirname lscpu))))))))
          (add-before 'patch-elf 'install-commands
            (lambda _
              (let ((binaries (append '("nvidia-cuda-mps-control"
                                        "nvidia-cuda-mps-server"
                                        "nvidia-pcc"
                                        "nvidia-smi")
                                      (if #$(target-64bit?)
                                          '("nvidia-powerd")
                                          '()))))
                (when (string-match "x86_64-linux"
                                    (or #$(%current-target-system)
                                        #$(%current-system)))
                  (for-each (lambda (binary)
                              (let ((bindir (string-append #$output "/bin"))
                                    (manual (string-append binary ".1.gz"))
                                    (mandir (string-append #$output
                                                           "/share/man/man1")))
                                (install-file binary bindir)
                                (when (file-exists? manual)
                                  (install-file manual mandir))))
                            binaries)))))
          (add-before 'patch-elf 'relocate-libraries
            (lambda _
              (let* ((version #$(package-version this-package))
                     (libdir (string-append #$output "/lib"))
                     (gbmdir (string-append libdir "/gbm"))
                     (vdpaudir (string-append libdir "/vdpau"))
                     (xorgmoddir (string-append libdir "/xorg/modules"))
                     (xorgdrvdir (string-append xorgmoddir "/drivers"))
                     (xorgextdir (string-append xorgmoddir "/extensions"))
                     (move-to-dir (lambda (file dir)
                                    (install-file file dir)
                                    (delete-file file))))
                (for-each (lambda (file)
                            (mkdir-p gbmdir)
                            (with-directory-excursion gbmdir
                              (symlink file "nvidia-drm_gbm.so")))
                          (find-files libdir "libnvidia-allocator\\.so\\."))

                (for-each (cut move-to-dir <> vdpaudir)
                          (find-files libdir "libvdpau_nvidia\\.so\\."))

                (for-each (cut move-to-dir <> xorgdrvdir)
                          (find-files libdir "nvidia_drv\\.so$"))

                (for-each (lambda (file)
                            (move-to-dir file xorgextdir)
                            (with-directory-excursion xorgextdir
                              (symlink (basename file)
                                       "libglxserver_nvidia.so")))
                          (find-files libdir "libglxserver_nvidia\\.so\\.")))))
          (add-after 'patch-elf 'create-short-name-symlinks
            (lambda _
              (define (get-soname file)
                (when (elf-file? file)
                  (let* ((cmd (string-append "patchelf --print-soname " file))
                         (port (open-input-pipe cmd))
                         (soname (read-line port)))
                    (close-pipe port) soname)))
              (for-each (lambda (lib)
                          (let ((lib-soname (get-soname lib)))
                            (when (string? lib-soname)
                              (let* ((soname (string-append (dirname lib) "/"
                                                            lib-soname))
                                     (base (string-append
                                            (regexp-substitute
                                             #f
                                             (string-match "(.*)\\.so.*"
                                                           soname)
                                             1)
                                            ".so"))
                                     (source (basename lib)))
                                (for-each (lambda (target)
                                            (unless (file-exists? target)
                                              (format #t
                                               "Symlinking ~a -> ~a..." target
                                               source)
                                              (symlink source target)
                                              (display " done\n")))
                                          (list soname base))))))
                        (find-files #$output "\\.so\\.")))))))
    (supported-systems '("i686-linux" "x86_64-linux"))
    (native-search-paths
     (list (search-path-specification
            (variable "LD_LIBRARY_PATH")
            (files '("lib")))))
    (native-inputs (list patchelf-0.16))
    (inputs (list bash-minimal
                  dbus
                  egl-gbm
                  egl-wayland
                  egl-x11
                  `(,gcc "lib")
                  glibc
                  mesa-for-nvda
                  openssl
                  openssl-1.1
                  util-linux
                  wayland))
    (home-page "https://www.nvidia.com")
    (synopsis "Proprietary NVIDIA driver (libraries)")
    (description
     "This package provides libraries of the proprietary NVIDIA driver.  It's
mainly used as a dependency of other packages.  For user-facing purpose, use
@code{nvda} instead.")
    (license (license:nonfree (format #f
                               "file:///share/doc/nvidia-driver-~a/LICENSE"
                               version)))))
(define-public nvidia-driver-595
  (package
    (inherit nvidia-driver-580)
    (name "nvidia-driver")
    (version "595.112.07")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.nvidia.com/XFree86/Linux-x86_64/"
             version "/NVIDIA-Linux-x86_64-" version ".run"))
       (file-name (string-append "NVIDIA-Linux-x86_64-" version))
       (sha256 (base32 "1w5r92c901xxanjwq2698v4rz7pm7838809klwr65nm273ayqf0s"))
       (modules '((guix build utils)))
       (snippet (make-nvidia-driver-snippet %nvidia-unbundle-libraries-590))))
    (arguments
     (substitute-keyword-arguments (package-arguments nvidia-driver-580)
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-after 'create-misc-files 'create-misc-files-595
              (lambda* (#:key inputs #:allow-other-keys)
                ;; EGL external platform configuration.
                (let ((dir "share/egl/egl_external_platform.d"))
                  (for-each
                   (lambda (file)
                     (install-file
                      (search-input-file inputs (in-vicinity dir file))
                      (in-vicinity #$output dir)))
                   '("09_nvidia_wayland2.json")))))))))
    (inputs
     (modify-inputs (package-inputs nvidia-driver-580)
       (prepend egl-wayland2)))))

(define-public nvidia-driver-new-feature
  (package
    (inherit nvidia-driver-595)
    (name "nvidia-driver-new-feature")
    (version "615.78.08")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.nvidia.com/XFree86/Linux-x86_64/"
             version "/NVIDIA-Linux-x86_64-" version ".run"))
       (file-name (string-append "NVIDIA-Linux-x86_64-" version))
       (sha256 (base32 "1zkzs219fn946pg2v3b9fv76wa6bwdxsy02k3047lxpfqbfnsgry"))
       (modules '((guix build utils)))
       (snippet (make-nvidia-driver-snippet %nvidia-unbundle-libraries-590))))))

(define-public nvidia-driver-beta
  (package
    (inherit nvidia-driver-595)
    (name "nvidia-driver-beta")
    (version "595.45.04")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.nvidia.com/XFree86/Linux-x86_64/"
             version "/NVIDIA-Linux-x86_64-" version ".run"))
       (file-name (string-append "NVIDIA-Linux-x86_64-" version))
       (sha256 (base32 "0plg9vsim8252c7k3slxblvrspy4xqa6q719flxjmfkc4i4najfd"))
       (modules '((guix build utils)))
       (snippet (make-nvidia-driver-snippet %nvidia-unbundle-libraries-590))))))

(define-public nvidia-driver nvidia-driver-580)

(define-public nvidia-libs
  (deprecated-package "nvidia-libs" nvidia-driver))


;;;
;;; NVIDIA firmwares
;;;

(define-public nvidia-firmware-580
  (let ((base nvidia-driver-580))
    (package
      (inherit base)
      (name "nvidia-firmware")
      (arguments
       (list
        #:install-plan
        #~'(("firmware" #$(string-append "lib/firmware/nvidia/"
                                         (package-version this-package))))
        #:phases
        #~(modify-phases %standard-phases
            (delete 'strip)
            (replace 'unpack
              (lambda* (#:key source #:allow-other-keys)
                (invoke "tar" "xvf" source))))))
      (propagated-inputs '())
      (inputs '())
      (native-inputs '())
      (synopsis "Proprietary NVIDIA driver (GSP firmwares)")
      (description
       "This package provides firmwares for NVIDIA's GPU System Processor.
Firmware installation can be done with @code{nvidia-service-type}, however
whether GSP mode is enabled by default or not depends on the specific GPU
product.

To enable GSP mode manually, add @code{\"NVreg_EnableGpuFirmware=1\"} to
@code{kernel-arguments} field of the @code{operating-system} configuration."))))

(define-public nvidia-firmware-595
  (package
    (inherit nvidia-firmware-580)
    (version (package-version nvidia-driver-595))
    (source
     (package-source nvidia-driver-595))))

(define-public nvidia-firmware-new-feature
  (package
    (inherit nvidia-firmware-595)
    (name "nvidia-firmware-new-feature")
    (version (package-version nvidia-driver-new-feature))
    (source
     (package-source nvidia-driver-new-feature))))

(define-public nvidia-firmware-beta
  (package
    (inherit nvidia-firmware-580)
    (name "nvidia-firmware-beta")
    (version (package-version nvidia-driver-beta))
    (source
     (package-source nvidia-driver-beta))))

(define-public nvidia-firmware nvidia-firmware-580)


;;;
;;; NVIDIA kernel modules
;;;

(define-public nvidia-module-580
  (package
    (name "nvidia-module")
    (version (package-version nvidia-driver-580))
    (source
     (package-source nvidia-driver-580))
    (build-system linux-module-build-system)
    (arguments
     (list
      #:linux linux-lts
      #:source-directory "kernel"
      #:tests? #f
      #:make-flags
      #~(list (string-append "CC="
                             #$(cc-for-target)))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (invoke "tar" "xvf" source)))
          (add-after 'unpack 'apply-module-patches
            (lambda _
              (when (member #$(package-version this-package)
                            '("580.159.03" "580.159.04"))
                (for-each
                 (lambda (patch)
                   (invoke "patch" "--force" "--no-backup-if-mismatch" "-p1"
                           "--input" patch))
                 (list #$@%nvidia-module-580-patches)))))
          (delete 'strip)
          (add-before 'configure 'fixpath
            (lambda* (#:key (source-directory ".") #:allow-other-keys)
              (substitute* (string-append source-directory "/Kbuild")
                (("/bin/sh")
                 (which "sh")))))
          (replace 'build
            (lambda* (#:key (make-flags '())
                      (parallel-build? #t)
                      (source-directory ".") inputs #:allow-other-keys)
              (apply invoke
                     "make"
                     "-C"
                     (canonicalize-path source-directory)
                     (string-append "SYSSRC="
                                    (search-input-directory inputs
                                     "/lib/modules/build"))
                     `(,@(if parallel-build?
                             `("-j" ,(number->string (parallel-job-count)))
                             '()) ,@make-flags)))))))
    (supported-systems '("x86_64-linux"))
    (home-page "https://www.nvidia.com")
    (synopsis "Proprietary NVIDIA driver (kernel modules)")
    (description
     "This package provides kernel modules of the proprietary NVIDIA driver.
Module setup can be done with @code{nvidia-service-type}, to actually use these
modules, also add @code{modprobe.blacklist=nouveau} to @code{kernel-arguments}
field of the @code{operating-system} configuration.

If the NVIDIA card is not used for displaying, or on a Wayland environment,
add @code{nvidia_drm.modeset=1} to @code{kernel-arguments} as well.")
    (license (license:nonfree (format #f
                               "file:///share/doc/nvidia-driver-~a/LICENSE"
                               version)))))

(define-public nvidia-module-595
  (package
    (inherit nvidia-module-580)
    (version (package-version nvidia-driver-595))
    (source
     (package-source nvidia-driver-595))))

(define-public nvidia-module-new-feature
  (package
    (inherit nvidia-module-595)
    (name "nvidia-module-new-feature")
    (version (package-version nvidia-driver-new-feature))
    (source
     (package-source nvidia-driver-new-feature))))

(define-public nvidia-module-beta
  (package
    (inherit nvidia-module-580)
    (name "nvidia-module-beta")
    (version (package-version nvidia-driver-beta))
    (source
     (package-source nvidia-driver-beta))))

(define-public nvidia-module nvidia-module-580)

(define-syntax-rule (myguix-local-patches file-name ...)
  (list (local-file (car (myguix-patches file-name))
                    file-name)
        ...))

(define %nvidia-module-580-patches
  (myguix-local-patches "nvidia-module-580-revert-drm-fb-regression.patch"))

(define %nvidia-module-open-ibt-patches
  (myguix-local-patches "nvidia-module-open-add-ibt-support.patch"
                        "nvidia-module-open-bsb-dsc-fix.patch"))

(define (nvidia-module-open-arguments)
  (list
   #:linux linux-lts
   #:source-directory "kernel-open"
   #:tests? #f
   #:make-flags
   #~(list (string-append "CC="
                          #$(cc-for-target)))
   #:phases
   #~(modify-phases %standard-phases
       (delete 'strip)
       (add-before 'configure 'fixpath
         (lambda* (#:key (source-directory ".") #:allow-other-keys)
           (substitute* (string-append source-directory "/Kbuild")
             (("/bin/sh")
              (which "sh")))))
       (replace 'build
         (lambda* (#:key (make-flags '())
                   (parallel-build? #t)
                   inputs #:allow-other-keys)
           (let ((kernel-dir
                  (search-input-directory inputs "lib/modules/build")))
             (apply invoke
                    "make"
                    (string-append "SYSSRC=" kernel-dir)
                    ;; Avoid introducing store paths into the build output.
                    ;; https://codeberg.org/guix/guix/issues/10409
                    (format #f "KCFLAGS=-ffile-prefix-map=~a=" kernel-dir)
                    `(,@(if parallel-build?
                            `("-j" ,(number->string (parallel-job-count)))
                            '()) ,@make-flags "modules"))))))))

(define-public nvidia-module-open-580
  (package
    (inherit nvidia-module-580)
    (name "nvidia-module-open")
    (version (package-version nvidia-driver-580))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/open-gpu-kernel-modules")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "1x3497404278s885aydglyffnlwcp1qyldh8z2yh5bdnw52c9rgd"))
       (patches %nvidia-module-open-ibt-patches)))
    (arguments
     ;; NOTE: Kernels compiled with CONFIG_LTO_CLANG_THIN would cause an
     ;; error here.  See also:
     ;; <https://github.com/NVIDIA/open-gpu-kernel-modules/issues/214>
     ;; <https://github.com/llvm/llvm-project/issues/55820>
     (nvidia-module-open-arguments))
    (home-page "https://github.com/NVIDIA/open-gpu-kernel-modules")
    (synopsis "Open source NVIDIA kernel modules")
    (description
     "This package provides open source NVIDIA kernel modules, however
proprietary firmware and libraries are still necessary, and these modules
require GPU System Processor to be present (Turing or later architectures) and
enabled (see also the description of @code{nvidia-firmware} package).

Module setup can be done with @code{nvidia-service-type} (with @code{module}
field of @code{nvidia-configuration} set to @code{nvidia-module-open}), to
actually use these modules, also add @code{modprobe.blacklist=nouveau} to
@code{kernel-arguments} field of the @code{operating-system} configuration.

If the NVIDIA card is not used for displaying, or on a Wayland environment,
add @code{nvidia_drm.modeset=1} to @code{kernel-arguments} as well.")
    (license license-gnu:gpl2)))

(define-public nvidia-module-open-beta
  (package
    (inherit nvidia-module-open-580)
    (name "nvidia-module-open-beta")
    (version (package-version nvidia-driver-beta))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/open-gpu-kernel-modules")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "108faqi446ck42gc9q10dbl0779yagyp853phay14ahkdhi5z8xs"))
       (patches %nvidia-module-open-ibt-patches)))))

(define-public nvidia-module-open-595
  (package
    (inherit nvidia-module-open-580)
    (version "595.112.07")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/open-gpu-kernel-modules")
             (commit version)))
       (file-name (git-file-name "nvidia-module-open" version))
       (sha256
        (base32
         "12zx4a77rp6fidczzln7yd853mvkszfpx5b6g2xqi8rg4wcdf2cx"))
       (patches %nvidia-module-open-ibt-patches)))))

(define-public nvidia-module-open-new-feature
  (package
    (inherit nvidia-module-open-595)
    (name "nvidia-module-open-new-feature")
    (version "615.78.08")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/open-gpu-kernel-modules")
             (commit version)))
       (file-name (git-file-name "nvidia-module-open" version))
       (sha256
        (base32
         "0pn0b26h0sbinv7h6dzd8n0z068wb2038ph2415r5lfbx240s4hw"))))))

(define-public nvidia-module-open nvidia-module-open-580)


;;;
;;; ‘nvidia-settings’ packages
;;;

(define-public nvidia-settings-580
  (package
    (name "nvidia-settings")
    (version "580.178.04")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/nvidia-settings")
             (commit version)))
       (file-name (git-file-name name version))
       (modules '((guix build utils)))
       (snippet '(delete-file-recursively "src/jansson"))
       (sha256 (base32 "08vpcxv2dxpqbx9466pwcyrnbrgx7hjrnf122xncfr3yhhgcdji9"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f ;no test suite
      #:make-flags
      #~(list "NV_USE_BUNDLED_LIBJANSSON=0"
              (string-append "PREFIX="
                             #$output)
              (string-append "CC="
                             #$(cc-for-target)))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-after 'unpack 'fix-application-profile-path
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "src/gtk+-2.x/ctkappprofile.c"
                (("/usr")
                 "/run/booted-system/profile"))))
          (add-after 'install 'install-desktop-file
            (lambda _
              (substitute* "doc/nvidia-settings.desktop"
                (("^Exec=.*")
                 "Exec=nvidia-settings\n")
                (("__NVIDIA_SETTINGS_DESKTOP_CATEGORIES__")
                 "Settings"))
              (install-file "doc/nvidia-settings.desktop"
                            (string-append #$output "/share/applications"))
              (install-file "doc/nvidia-settings.png"
                            (string-append #$output
                             "/share/icons/hicolor/128x128/apps"))))
          (add-after 'install 'wrap-program
            (lambda* (#:key outputs #:allow-other-keys)
              (let ((out (assoc-ref outputs "out")))
                (wrap-program (string-append out "/bin/nvidia-settings")
                  `("LD_LIBRARY_PATH" ":" prefix
                    (,(string-append out "/lib/"))))))))))
    (native-inputs (list m4 pkg-config))
    (inputs (list bash-minimal
                  dbus
                  glu
                  gtk+
                  gtk+-2
                  jansson
                  libvdpau
                  libx11
                  libxext
                  libxrandr
                  libxv
                  libxxf86vm
                  vulkan-headers))
    (synopsis "Nvidia driver control panel")
    (description
     "This package provides Nvidia driver control panel for monitor
configuration, creating application profiles, gpu monitoring and more.")
    (home-page "https://github.com/NVIDIA/nvidia-settings")
    (license license-gnu:gpl2)))

(define-public nvidia-settings-595
  (package
    (inherit nvidia-settings-580)
    (name "nvidia-settings")
    (version "595.112.07")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/nvidia-settings")
             (commit version)))
       (file-name (git-file-name name version))
       (modules '((guix build utils)))
       (snippet '(delete-file-recursively "src/jansson"))
       (sha256 (base32 "0pikqyjycnwv18pa2rwpxld8dv7z4ld5r48liql729zxxyi95dfr"))))))

(define-public nvidia-settings-new-feature
  (package
    (inherit nvidia-settings-595)
    (name "nvidia-settings-new-feature")
    (version "615.78.08")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/nvidia-settings")
             (commit version)))
       (file-name (git-file-name name version))
       (modules '((guix build utils)))
       (snippet '(delete-file-recursively "src/jansson"))
       (sha256 (base32 "1xqb8qcpd5wc47cmgdsfawwbq0mjqgpq4sk93vhd1c9ndnjd2w4a"))))))

(define-public nvidia-settings-beta
  (package
    (inherit nvidia-settings-580)
    (name "nvidia-settings-beta")
    (version "595.45.04")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/nvidia-settings")
             (commit version)))
       (file-name (git-file-name name version))
       (modules '((guix build utils)))
       (snippet '(delete-file-recursively "src/jansson"))
       (sha256 (base32 "0w7ndc2p2131h1wh3rj1dhhs59ihrdfl8ni44x9sdywc5jpnk3k3"))))))

(define-public nvidia-settings nvidia-settings-580)


;;;
;;; ‘nvda’ packages
;;;

(define-public libglvnd-for-nvda
  (hidden-package (package
                    (inherit libglvnd)
                    (arguments
                     (substitute-keyword-arguments (package-arguments libglvnd)
                       ((#:configure-flags flags
                         #~'())
                        #~(cons* "-Dc_link_args=-Wl,-rpath=$ORIGIN"
                                 #$flags))
                       ((#:phases phases
                         #~%standard-phases)
                        #~(modify-phases #$phases
                            (delete 'shrink-runpath))))))))

(define-public mesa-for-nvda
  (hidden-package (package
                    (inherit mesa)
                    (propagated-inputs (modify-inputs (package-propagated-inputs mesa)
                                         (prepend libglvnd-for-nvda)))
                    (arguments
                     (substitute-keyword-arguments (package-arguments mesa)
                       ((#:configure-flags flags
                         #~'())
                        #~(cons* "-Dglvnd=true"
                                 #$flags))
                       ((#:phases phases
                         #~%standard-phases)
                        #~(modify-phases #$phases
                            (add-after 'install 'fix-egl-vendor-icd
                              (lambda _
                                (substitute* (string-append #$output
                                              "/share/glvnd/egl_vendor.d/50_mesa.json")
                                  (("libEGL_mesa\\.so\\.." all)
                                   (string-append #$output "/lib/" all)))))
                            (add-after 'set-layer-path-in-manifests
                                'add-architecture-to-filename
                              (lambda _
                                (for-each (lambda (path)
                                            (let* ((out #$output)
                                                   (system #$(or (%current-target-system)
                                                                 (%current-system)))
                                                   (dash (string-index system
                                                                       #\-))
                                                   (arch (string-take system
                                                                      dash))

                                                   (dot (string-index-right
                                                         path #\.))
                                                   (base (string-take path dot))
                                                   (ext (string-drop path
                                                                     (+ 1 dot))))
                                              ;; <...>/50_mesa.json ->
                                              ;; <...>/50_mesa.x86_64.json
                                              (rename-file (string-append out
                                                            path)
                                                           (string-append out
                                                            base
                                                            "."
                                                            arch
                                                            "."
                                                            ext))))
                                          '("/share/glvnd/egl_vendor.d/50_mesa.json"
                                            "/share/vulkan/explicit_layer.d/VkLayer_MESA_overlay.json"
                                            "/share/vulkan/implicit_layer.d/VkLayer_MESA_device_select.json")))))))))))

(define-public nv-codec-headers
  (package
    (name "nv-codec-headers")
    (version "13.0.19.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/FFmpeg/nv-codec-headers")
             (commit (string-append "n" version))))
       (sha256
        (base32 "01p6bjbgm6hfc1snf0hw63b7f7hif40v7bb1xn84ic3cww2m2fcw"))))
    (build-system gnu-build-system)
    (arguments
     `(#:make-flags (list "PREFIX=" "LIBDIR=lib")
       #:phases (modify-phases %standard-phases
                  (delete 'configure)
                  (replace 'install
                    (lambda* (#:key make-flags outputs #:allow-other-keys)
                      (let ((out (assoc-ref outputs "out")))
                        (apply invoke "make" "install"
                               (string-append "DESTDIR=" out) make-flags))))
                  (delete 'check))))
    (native-inputs (list pkg-config))
    (home-page "https://github.com/FFmpeg/nv-codec-headers")
    (synopsis
     "FFmpeg version of headers required to interface with NVIDIA codec APIs")
    (description
     "NV Codec headers are required for FFmpeg and other multimedia frameworks
to interface with NVIDIA's hardware-accelerated video encoding and decoding.")
    (license license-gnu:expat)))

(define* (make-ffmpeg-nvidia ffmpeg-package
                             #:key
                             (name "ffmpeg-nvidia"))
  (package/inherit ffmpeg-package
    (name name)
    (inputs
     (modify-inputs (package-inputs ffmpeg-package)
       (prepend nv-codec-headers)))
    (arguments
     (substitute-keyword-arguments (package-arguments ffmpeg-package)
       ((#:configure-flags flags)
        ;; All the codecs from the original plus NVENC support.
        #~(append #$flags
                  (list "--enable-nonfree"
                        "--enable-nvdec"
                        "--enable-nvenc"
                        "--enable-cuvid"
                        "--enable-ffnvcodec"
                        "--enable-encoder=hevc_nvenc"
                        "--enable-encoder=h264_nvenc"
                        "--enable-decoder=hevc_cuvid"
                        "--enable-decoder=h264_cuvid"
                        "--enable-decoder=mjpeg_cuvid"
                        "--enable-decoder=mpeg1_cuvid"
                        "--enable-decoder=mpeg2_cuvid"
                        "--enable-decoder=mpeg4_cuvid"
                        "--enable-decoder=vc1_cuvid"
                        "--enable-decoder=vp8_cuvid"
                        "--enable-decoder=vp9_cuvid"
                        "--enable-decoder=av1_cuvid"
                        "--enable-decoder=aac"
                        "--enable-decoder=h264"
                        "--enable-decoder=rawvideo"
                        "--enable-indev=lavfi"
                        "--enable-demuxer=mov"
                        "--enable-muxer=mp4"
                        "--enable-filter=scale"
                        "--enable-filter=testsrc2"
                        "--enable-protocol=file"
                        "--enable-protocol=https")))))
    (description
     (string-append
      (package-description ffmpeg-package)
      "  This build of FFmpeg includes nonfree NVIDIA encoders and decoders for
hardware acceleration including h264_nvenc, hevc_nvenc encoders and various
cuvid decoders."))))

(define-public ffmpeg-nvidia
  (make-ffmpeg-nvidia ffmpeg))

(define-public ffmpeg-6-nvidia
  (make-ffmpeg-nvidia ffmpeg-6
                      #:name "ffmpeg-6-nvidia"))

(define-public nvidia-vaapi-driver
  (package
    (name "nvidia-vaapi-driver")
    (version "0.0.17")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/elFarto/nvidia-vaapi-driver")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0sh2zhqpcj8hd4d0n4db1p7pidp85ngy03gl8wz8n1r6a7g7d7kq"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'configure 'fix-install-path
            (lambda _
              (substitute* "meson.build"
                (("(nvidia_install_dir = ).*" _ prefix)
                 (format #f "~a'~a/lib/dri'" prefix
                         #$output))))))))
    (native-inputs (list pkg-config))
    (inputs (list libva mesa nv-codec-headers))
    ;; XXX Because of <https://issues.guix.gnu.org/issue/22138>, we need to add
    ;; this to all VA-API back ends instead of once to libva.
    (native-search-paths
     (list (search-path-specification
            (variable "LIBVA_DRIVERS_PATH")
            (files '("lib/dri")))))
    (home-page "https://github.com/elFarto/nvidia-vaapi-driver")
    (synopsis "VA-API implemention using NVIDIA's NVDEC.")
    (description
     "This is an VA-API implementation that uses NVDEC as a backend,
specifically designed to be used by Firefox for accelerated decoding of web
content.")
    (license license-gnu:expat)))

;; nvda is used as a name because it has the same length as mesa which is
;; required for grafting
(define* (make-nvda driver
                    #:key
                    (name "nvda"))
  (package
    (name name)
    (version (string-pad-right (package-version driver)
                               (string-length (package-version mesa-for-nvda))
                               #\0))
    (source
     #f)
    (build-system trivial-build-system)
    (arguments
     (list
      #:modules '((guix build union))
      #:builder
      #~(begin
          (use-modules (guix build union))
          (union-build #$output
                       '#$(list (this-package-input "libglvnd")
                                (this-package-input "mesa")
                                (or (this-package-input "nvidia-driver")
                                    (this-package-input "nvidia-driver-new-feature")
                                    (this-package-input "nvidia-driver-beta"))
                                (this-package-input "nvidia-vaapi-driver"))))))
    (native-search-paths
     (list
      ;; https://github.com/NVIDIA/egl-wayland/issues/39
      (search-path-specification
       (variable "__EGL_EXTERNAL_PLATFORM_CONFIG_DIRS")
       (files '("share/egl/egl_external_platform.d")))
      ;; https://gitlab.freedesktop.org/glvnd/libglvnd/-/blob/master/src/EGL/icd_enumeration.md
      (search-path-specification
       (variable "__EGL_VENDOR_LIBRARY_DIRS")
       (files '("share/glvnd/egl_vendor.d")))
      ;; Needed for dlopen("libcuda.so.1") on Guix (there is no global ld.so cache).
      (search-path-specification
       (variable "LD_LIBRARY_PATH")
       (files '("lib")))
      ;; See also: ‘src/gbm/main/backend.c’ in mesa source.
      (search-path-specification
       (variable "GBM_BACKENDS_PATH")
       (files '("lib/gbm")))
      ;; XXX Because of <https://issues.guix.gnu.org/issue/22138>, we need to add
      ;; this to all VA-API back ends instead of once to libva.
      (search-path-specification
       (variable "LIBVA_DRIVERS_PATH")
       (files '("lib/dri")))
      (search-path-specification
       (variable "VDPAU_DRIVER_PATH")
       (files '("lib/vdpau"))
       (separator #f))
      ;; https://github.com/KhronosGroup/Vulkan-Loader/blob/main/docs/LoaderInterfaceArchitecture.md#active-environment-variables
      $XDG_DATA_DIRS
      (search-path-specification
       (variable "VK_ADD_DRIVER_FILES")
       (files '("share/vulkan/icd.d"))
       (file-type 'regular)
       (file-pattern "^.*\\.json$"))
      (search-path-specification
       (variable "VK_ADD_LAYER_PATH")
       (files '("share/vulkan/explicit_layer.d")))
      (search-path-specification
       (variable "VK_ADD_IMPLICIT_LAYER_PATH")
       (files '("share/vulkan/implicit_layer.d")))))
    (synopsis "Nonguix's user-facing NVIDIA driver package")
    (description
     "This package provides a drop-in replacement for @code{mesa} and is
intended to be installed by @code{nvidia-service-type}.

To actually use the NVIDIA card, replacement must be applied for individual
packages, this can be done either by rewriting inputs with
@code{--with-input=mesa=nvda} or grafting with @code{--with-graft=mesa=nvda}.
For a programmatical way, the procedure @code{replace-mesa} can be used.

Additionally, if the NVIDIA card is not used for displaying, environment
variables @code{__GLX_VENDOR_LIBRARY_NAME=nvidia} and
@code{__NV_PRIME_RENDER_OFFLOAD=1} may be set.")
    (native-inputs '())
    (propagated-inputs (append (package-propagated-inputs mesa-for-nvda)
                               (package-propagated-inputs driver)))
    (inputs (list mesa-for-nvda driver nvidia-vaapi-driver))
    (outputs '("out"))
    (license (package-license driver))
    (home-page (package-home-page driver))))

(define-public nvda
  (make-nvda nvidia-driver))

(define-public nvda-595
  (make-nvda nvidia-driver-595))

(define-public nvda-new-feature
  (make-nvda nvidia-driver-new-feature))

(define-public nvdb
  (make-nvda nvidia-driver-beta
             #:name "nvdb"))

(define* (replace-mesa obj #:key (driver nvda))
  (with-transformation/myguix
      (package-input-grafting
       `((,mesa . ,driver)
         (,nvidia-driver . ,driver)
         (,ffmpeg . ,ffmpeg-nvidia)
         (,ffmpeg-6 . ,ffmpeg-6-nvidia)))
    obj))


;;;
;;; Other packages
;;;

(define-public nvidia-prime
  (package
    (name "nvidia-prime")
    (version "1.0-5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url
               (string-append "https://gitlab.archlinux.org/archlinux/packaging/"
                              "packages/nvidia-prime.git"))
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "017xjk4lp25ib6jn3lpf80x7bfybj6lfam7xd1byyjj5rd60jp7f"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (replace 'install
            (lambda _
              (chmod "prime-run" #o555)
              (install-file "prime-run" (in-vicinity #$output "bin")))))))
    (inputs (list bash-minimal))
    (home-page "https://www.archlinux.org/packages/extra/any/nvidia-prime/")
    (synopsis "NVIDIA PRIME render offload configuration and utilities")
    (description
     "This package provides @command{prime-run} to run a program on the NVIDIA
GPU in switchable graphics setup.")
    (license license-gnu:gpl3+)))

(define-public nvidia-htop
  (package
    (name "nvidia-htop")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/peci1/nvidia-htop")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1d5cd4cp7swq5np8b9ryibhg2zpfwzh2dzbsvsrp0gx33krxjvyj"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               (replace 'check
                 (lambda args
                   (with-directory-excursion "test"
                     (apply (assoc-ref %standard-phases 'check) args))))
               (add-after 'unpack 'fix-libnvidia
                 (lambda* (#:key inputs #:allow-other-keys)
                   (substitute* "nvidia-htop.py"
                     (("nvidia-smi" file)
                      (search-input-file inputs (in-vicinity "bin" file)))))))))
    (native-inputs (list python-pytest python-setuptools))
    (inputs (list nvidia-driver))
    (propagated-inputs (list python-termcolor))
    (home-page "https://github.com/peci1/nvidia-htop")
    (synopsis "Enriched nvidia-smi output")
    (description
     "This package provides a tool for enriching the output of
@command{nvidia-smi}.")
    (license license-gnu:bsd-3)))

(define-public nvidia-system-monitor
  (package
    (name "nvidia-system-monitor")
    (version "1.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/congard/nvidia-system-monitor-qt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0wgcrbpp30pi30pb0l2rvw3q16xzflj2bl30gj2gigda00r3py0s"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-nvidia-smi
            (lambda _
              (let ((nvidia-smi (string-append #$(this-package-input
                                                  "nvidia-driver")
                                               "/bin/nvidia-smi")))
                (substitute* "src/core/InfoProvider.cpp"
                  (("nvidia-smi")
                   nvidia-smi))
                (substitute* "src/main.cpp"
                  (("which nvidia-smi")
                   (string-append "which " nvidia-smi))
                  (("exec..nvidia-smi")
                   (string-append "exec(\"" nvidia-smi))))))
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let ((bin (string-append #$output "/bin")))
                (mkdir-p bin)
                (install-file "qnvsm" bin)))))))
    (inputs (list qtbase-5 qtdeclarative-5 nvidia-driver))
    (home-page "https://github.com/congard/nvidia-system-monitor-qt")
    (synopsis "Task manager for Nvidia graphics cards")
    (description
     "This package provides a task manager for Nvidia graphics cards.")
    (license license-gnu:expat)))

(define-public gpustat
  (package
    (name "gpustat")
    (version "1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/wookayin/gpustat")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0d1ln9wrb4ij0yl3fz03vyby598y5hwlxbvcjw33pnndg8hvwi2v"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'set-version
                 (lambda _
                   (setenv "SETUPTOOLS_SCM_PRETEND_VERSION"
                           #$(package-version this-package)))))))
    (propagated-inputs
     (list python-blessed python-nvidia-ml-py python-psutil))
    (native-inputs
     (list python-mockito
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (home-page "https://github.com/wookayin/gpustat")
    (synopsis "Utility to monitor NVIDIA GPU status and usage")
    (description
     "This package provides a command-line utility for reporting NVIDIA GPU
status and usage.")
    (license license-gnu:expat)))

(define-public python-nvidia-ml-py
  (package
    (name "python-nvidia-ml-py")
    (version "13.580.65")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "nvidia_ml_py" version))
       (sha256
        (base32 "1jd3yqa6542a1ad3arcy8g73cnqmqb3g1x8w04kqfrfkqw1qpwbv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f                       ;No tests in PyPi archive.
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-libnvidia
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "pynvml.py"
                (("libnvidia-ml.so.1" file)
                 (search-input-file inputs (in-vicinity "lib" file)))))))))
    (native-inputs (list python-setuptools))
    (inputs (list nvidia-driver))
    (home-page "https://forums.developer.nvidia.com")
    (synopsis "Python bindings to NVIDIA Management Library")
    (description
     "This package is a wrapper around @acronym{NVML, NVIDIA Management
Library}.  It provides a Python interface to GPU management and monitoring
functions.")
    (license license-gnu:bsd-3)))

(define-public python-py3nvml
  (package
    (name "python-py3nvml")
    (version "0.2.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/fbcotter/py3nvml")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "012j13jg8qbl5lvr4gww0jvl9i8yk42za4fxvdg2h1sy866yk49m"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags
           ;; These tests require the NVIDIA driver to be loaded.
           #~(list "-k" (string-join (list "not test_readme1"
                                           "test_grabgpus2"
                                           "test_grabgpus3")
                                     " and not "))
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'fix-libnvidia
                 (lambda* (#:key inputs #:allow-other-keys)
                   (substitute* "py3nvml/py3nvml.py"
                     (("libnvidia-ml.so.1" file)
                      (search-input-file inputs (in-vicinity "lib" file)))))))))
    (native-inputs (list python-numpy python-pytest python-setuptools))
    (propagated-inputs (list nvidia-driver python-xmltodict))
    (home-page "https://github.com/fbcotter/py3nvml")
    (synopsis "Python bindings to NVIDIA Management Library")
    (description
     "This package provides unofficial Python bindings to @acronym{NVML, NVIDIA
Management Library}.

See @code{python-nvidia-ml-py} package for the official bindings provided by
NVIDIA.")
    (license license-gnu:bsd-3)))

(define-public cuda-toolkit
  (package
    (name "cuda-toolkit")
    (version "13.0.0")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://developer.download.nvidia.com/compute/cuda/13.0.0/"
                       "local_installers/cuda_13.0.0_580.65.06_linux.run"))
       (sha256
        (base32 "19jvnslh11kpafl1dk3sl1n0q5am4g9f7f5cx3wz76yrbbrnjjf6"))))
    (supported-systems '("x86_64-linux"))
    (build-system gnu-build-system)
    (outputs '("out"))
    (arguments
     (list
      #:modules '((guix build utils)
                  (guix build gnu-build-system)
                  (ice-9 match)
                  (ice-9 ftw)
                  (ice-9 rdelim)
                  (ice-9 regex))
      #:substitutable? #t
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key inputs #:allow-other-keys)
              (define ld.so
                (search-input-file inputs
                                   #$(glibc-dynamic-linker)))
              (let ((source (assoc-ref inputs "source")))
                (invoke "sh" source "--keep" "--noexec")
                (chdir "pkg"))))
          (delete 'configure)
          (delete 'check)
          (replace 'build
            (lambda* (#:key inputs #:allow-other-keys)
              (define libc
                (assoc-ref inputs "libc"))
              (define gcc-lib
                (assoc-ref inputs "gcc:lib"))
              (define ld.so
                (search-input-file inputs
                                   #$(glibc-dynamic-linker)))
              (define rpath
                (let ((lib (lambda (input)
                             (string-append input "/lib"))))
                  (string-join (list "$ORIGIN"
                                     (string-append #$output "/lib")
                                     (string-append #$output "/nvvm/lib64")
                                     (lib (assoc-ref inputs "libglvnd"))
                                     (lib (assoc-ref inputs "mesa"))
                                     (lib (assoc-ref inputs "nss"))
                                     (lib (assoc-ref inputs "wayland"))
                                     (lib (assoc-ref inputs "libx11"))
                                     (lib (assoc-ref inputs "libxcb"))
                                     (lib (assoc-ref inputs "xcb-util-cursor"))
                                     (lib (assoc-ref inputs "xcb-util-image"))
                                     (lib (assoc-ref inputs "xcb-util-keysyms"))
                                     (lib (assoc-ref inputs
                                                     "xcb-util-renderutil"))
                                     (lib (assoc-ref inputs "xcb-util-wm"))
                                     (lib (assoc-ref inputs "libxkbcommon"))
                                     (lib (assoc-ref inputs "fontconfig"))
                                     (lib (assoc-ref inputs "glib"))
                                     (lib (assoc-ref inputs "dbus"))
                                     (lib (assoc-ref inputs "zstd"))
                                     (string-append libc "/lib")
                                     (string-append gcc-lib "/lib")) ":")))
              (define (patch-elf file)
                (make-file-writable file)
                (format #t "Setting RPATH on '~a'...~%" file)
                ;; RPATH should be modified before the interpreter. If
                ;; done the other way around, it nukes the resulting
                ;; binary.
                (invoke "patchelf" "--set-rpath" rpath "--force-rpath" file)
                (unless (string-contains file ".so")
                  (format #t "Setting interpreter on '~a'...~%" file)
                  (invoke "patchelf" "--set-interpreter" ld.so file)))
              (for-each (lambda (file)
                          (when (elf-file? file)
                            (patch-elf file)))
                        (find-files "."
                                    (lambda (file stat)
                                      (eq? 'regular
                                           (stat:type stat)))))))
          (replace 'install
            (lambda _
              (let ((nsight-compute-version #f)
                    (nsight-systems-version #f))
                (define (copy-from-directory directory)
                  (for-each (lambda (entry)
                              (define sub-directory
                                (string-append directory "/" entry))

                              (define target
                                (string-append #$output "/"
                                               (basename entry)))

                              (when (file-exists? sub-directory)
                                (copy-recursively sub-directory target)))
                            '("bin" "targets/x86_64-linux/lib"
                              "targets/x86_64-linux/include" "nvvm/bin"
                              "nvvm/include" "nvvm/lib64"
                              "compute-sanitizer")))

                (setenv "COLUMNS" "200")
                (with-directory-excursion "builds"
                  (for-each copy-from-directory
                            (scandir "."
                                     (match-lambda
                                       ((or "." "..")
                                        #f)
                                       (_ #t))))
                  (copy-recursively "cuda_nvcc/nvvm"
                                    (string-append #$output "/nvvm"))
                  (define (extract-version file pattern)
                    (and (file-exists? file)
                         (let ((rx (make-regexp pattern regexp/extended)))
                           (call-with-input-file file
                             (lambda (port)
                               (let loop
                                 ((line (read-line port)))
                                 (cond
                                   ((eof-object? line)
                                    #f)
                                   ((regexp-exec rx line)
                                    =>
                                    (lambda (m)
                                      (string-trim-both (match:substring m 1))))
                                   (else (loop (read-line port))))))))))
                  (let ((nsight-compute-dir "nsight_compute")
                        (nsight-systems-dir "nsight_systems"))
                    (set! nsight-compute-version
                          (or (extract-version
                               (string-append
                                nsight-compute-dir
                                "/host/linux-desktop-glibc_2_11_3-x64/ncu-ui")
                               "([0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+)")
                              (extract-version
                               (string-append
                                nsight-compute-dir
                                "/host/linux-desktop-glibc_2_11_3-x64/ncu-ui")
                               "([0-9]+\\.[0-9]+\\.[0-9]+)")
                              (extract-version
                               (string-append
                                nsight-compute-dir
                                "/docs/index.html")
                               "v([0-9.]+)")
                              #f))
                    (set! nsight-systems-version
                          (or (extract-version
                               "integration/nsight-systems/nsys"
                               "nsight-systems-([0-9.]+)/target")
                              (extract-version
                               (string-append
                                nsight-systems-dir
                                "/host-linux-x64/nsys-ui.desktop.template")
                               "Nsight Systems ([0-9.]+)")
                              #f))
                    (when nsight-compute-version
                      (copy-recursively nsight-compute-dir
                                        (string-append #$output
                                                       "/nsight-compute-"
                                                       nsight-compute-version)))
                    (when nsight-systems-version
                      (copy-recursively nsight-systems-dir
                                        (string-append #$output
                                                       "/nsight-systems-"
                                                       nsight-systems-version)))))
                (let ((bin (string-append #$output "/bin")))
                  (mkdir-p bin)
                  (define (maybe-link target name)
                    (let ((link (string-append bin "/" name)))
                      (when (and target
                                 (file-exists? target))
                        (false-if-exception (delete-file link))
                        (symlink target link))))
                  (when nsight-compute-version
                    (let ((prefix (string-append #$output "/nsight-compute-"
                                                 nsight-compute-version)))
                      (maybe-link (string-append prefix "/ncu") "ncu")
                      (maybe-link (string-append prefix "/ncu-ui") "ncu-ui")))
                  (when nsight-systems-version
                    (let ((prefix (string-append #$output "/nsight-systems-"
                                                 nsight-systems-version)))
                      (maybe-link (string-append prefix
                                                 "/target-linux-x64/nsys")
                                  "nsys")
                      (maybe-link (string-append prefix
                                                 "/host-linux-x64/nsys-ui")
                                  "nsys-ui")
                      (maybe-link (string-append prefix
                                                 "/target-linux-x64/nsys")
                                  "nsight-sys")))
                  (maybe-link (string-append #$output
                                             "/compute-sanitizer/"
                                             "compute-sanitizer")
                              "compute-sanitizer"))
                (let ((applications (string-append #$output
                                                   "/share/applications"))
                      (icons (string-append #$output
                              "/share/icons/hicolor/256x256/apps")))
                  (mkdir-p applications)
                  (mkdir-p icons)
                  (define (install-icon source name)
                    (let ((target (string-append icons "/" name ".png")))
                      (when (file-exists? source)
                        (false-if-exception (delete-file target))
                        (copy-file source target))))
                  (define (install-desktop-entry file
                                                 name
                                                 exec
                                                 icon
                                                 comment
                                                 wm-class)
                    (make-desktop-entry-file file
                                             #:name name
                                             #:type "Application"
                                             #:exec exec
                                             #:icon icon
                                             #:categories '("Development")
                                             #:comment comment
                                             #:startup-w-m-class wm-class
                                             #:terminal #f
                                             #:startup-notify #t))
                  (when nsight-compute-version
                    (let* ((prefix (string-append #$output "/nsight-compute-"
                                                  nsight-compute-version))
                           (icon-source
                            (string-append
                             prefix
                             "/host/linux-desktop-glibc_2_11_3-x64/ncu-ui.png")))
                      (install-icon icon-source "nsight-compute")
                      (install-desktop-entry (string-append applications
                                              "/nsight-compute.desktop")
                                             "NVIDIA Nsight Compute"
                                             (string-append #$output
                                                            "/bin/ncu-ui")
                                             "nsight-compute"
                                             "CUDA kernel profiler"
                                             "ncu-ui")))
                  (when nsight-systems-version
                    (let* ((prefix (string-append #$output "/nsight-systems-"
                                                  nsight-systems-version))
                           (icon-source (string-append prefix
                                         "/host-linux-x64/nsys-ui.png")))
                      (install-icon icon-source "nsight-systems")
                      (install-desktop-entry (string-append applications
                                              "/nsight-systems.desktop")
                                             "NVIDIA Nsight Systems"
                                             (string-append #$output
                                                            "/bin/nsys-ui")
                                             "nsight-systems"
                                             "System-wide CUDA profiler"
                                             "nsys-ui"))))
                (symlink (string-append #$output "/lib/stubs")
                         (string-append #$output "/lib64/stubs")))))
          (add-after 'install 'fix-cccl-placement-new-header
            (lambda _
              (let ((block-load (string-append
                                  #$output
                                  "/include/cccl/cub/block/block_load.cuh")))
                ;; CUDA 13.0's CUB block_load.cuh uses placement new but does
                ;; not include a header that declares the placement form when
                ;; compiled with Clang.  Newer CCCL includes an internal
                ;; placement-new header here, but CUDA 13.0 lacks that header.
                (make-file-writable block-load)
                (substitute* block-load
                  (("#include <cub/util_type\\.cuh>\n")
                   "#include <cub/util_type.cuh>\n\n#include <new>\n")))))
          (add-after 'install 'symlink-cicc
            (lambda _
              (let* ((bin (string-append #$output "/bin"))
                     (cicc (string-append bin "/cicc"))
                     (nvvm-bin (string-append #$output "/nvvm/bin"))
                     (nvvm-cicc (string-append nvvm-bin "/cicc")))
                (when (file-exists? cicc)
                  (mkdir-p nvvm-bin)
                  (false-if-exception (delete-file nvvm-cicc))
                  (symlink cicc nvvm-cicc)))))

          (add-after 'install 'symlink-libcuda
            (lambda _
              (with-directory-excursion (string-append #$output "/lib/stubs")
                (symlink "libcuda.so" "libcuda.so.1"))))

          (add-after 'install 'fix-nsight-compute-driver-library-path
            (lambda _
              ;; Nsight Compute loads libcuda.so.1 at runtime.  On Guix, there is
              ;; no global ld.so cache and the NVIDIA driver libraries live in a
              ;; profile (typically /run/booted-system/profile/lib).  When
              ;; running under a sanitized environment (e.g., via sudo), the
              ;; LD_LIBRARY_PATH set by profiles is not present and Nsight
              ;; Compute falls back to the stub libcuda shipped with the CUDA
              ;; toolkit, failing with:
              ;; "failed to connect to the CUDA driver (stub libcuda.so[.1])"
              ;;
              ;; Patch the launcher scripts to always include the system profile
              ;; driver library directory when present.
              (define (string-prefix? prefix str)
                (and (<= (string-length prefix)
                         (string-length str))
                     (string=? prefix
                               (substring str 0
                                          (string-length prefix)))))

              (define (patch-nsight-script script)
                (substitute* script
                  (("ARCH=\"\\$\\(uname -m\\)\"")
                   (string-append "ARCH=\"$(uname -m)\"\n\n"
                    "# Ensure the NVIDIA driver libcuda is visible even when
"
                    "# LD_LIBRARY_PATH is sanitized (e.g., under sudo).
"
                    "for _guix_drv in /run/booted-system/profile/lib /run/current-system/profile/lib; do
"
                    "    if [ -e \"${_guix_drv}/libcuda.so.1\" ]; then
"
                    "        case \":${LD_LIBRARY_PATH-}:\" in\n"
                    "            *\":${_guix_drv}:\"*) ;;\n"
                    "            *) export LD_LIBRARY_PATH=\"${_guix_drv}${LD_LIBRARY_PATH:+:${LD_LIBRARY_PATH}}\" ;;
"
                    "        esac\n"
                    "        break\n"
                    "    fi\n"
                    "done\n"
                    "unset _guix_drv\n\n"
                    "# Ensure Guix Python packages remain visible even when
"
                    "# GUIX_PYTHONPATH is sanitized (e.g., under sudo).
"
                    "for _guix_py in /run/booted-system/profile/lib/python*/site-packages /run/current-system/profile/lib/python*/site-packages; do
"
                    "    if [ -d \"${_guix_py}\" ]; then\n"
                    "        case \":${GUIX_PYTHONPATH-}:\" in\n"
                    "            *\":${_guix_py}:\"*) ;;\n"
                    "            *) export GUIX_PYTHONPATH=\"${_guix_py}${GUIX_PYTHONPATH:+:${GUIX_PYTHONPATH}}\" ;;
"
                    "        esac\n"
                    "    fi\n"
                    "done\n"
                    "unset _guix_py\n"))))

              (for-each (lambda (entry)
                          (when (string-prefix? "nsight-compute-" entry)
                            (let ((prefix (string-append #$output "/" entry)))
                              (for-each (lambda (name)
                                          (let ((script (string-append prefix
                                                                       "/"
                                                                       name)))
                                            (when (file-exists? script)
                                              (patch-nsight-script script))))
                                        '("ncu" "ncu-ui")))))
                        (scandir #$output
                                 (match-lambda
                                   ((or "." "..")
                                    #f)
                                   (_ #t))))))

          (add-after 'install 'install-cupti
            (lambda _
              (copy-recursively "builds/cuda_cupti/extras/CUPTI"
                                #$output)))
          (add-after 'install 'delete-stray-symlinks
            (lambda _
              (delete-file (string-append #$output "/include/include")))))))
    (native-inputs (list which patchelf-0.16 perl python-2))
    (inputs (list (list "gcc:lib" gcc "lib")
                  (list "dbus" dbus)
                  (list "fontconfig" fontconfig)
                  (list "glib" glib)
                  (list "libglvnd" libglvnd)
                  (list "libx11" libx11)
                  (list "libxcb" libxcb)
                  (list "libxkbcommon" libxkbcommon)
                  (list "mesa" mesa)
                  (list "nss" nss)
                  (list "wayland" wayland)
                  (list "xcb-util-cursor" xcb-util-cursor)
                  (list "xcb-util-image" xcb-util-image)
                  (list "xcb-util-keysyms" xcb-util-keysyms)
                  (list "xcb-util-renderutil" xcb-util-renderutil)
                  (list "xcb-util-wm" xcb-util-wm)
                  (list "zstd" zstd)))
    (propagated-inputs (list mesa nss))
    (home-page "https://developer.nvidia.com/cuda-toolkit")
    (synopsis "Compiler for the CUDA language and associated run-time support")
    (description
     "This package provides the CUDA compiler and the CUDA run-time support
libraries for NVIDIA GPUs, all of which are proprietary.")
    (license (license:nonfree
              "https://developer.nvidia.com/nvidia-cuda-license"))))

(define-public cuda-nvvm
  (package
    (name "cuda-nvvm")
    (version "13.0.48")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://developer.download.nvidia.com/compute/cuda/redist/"
             "libnvvm/linux-x86_64/libnvvm-linux-x86_64-"
             version "-archive.tar.xz"))
       (sha256
        (base32 "16xik2khy81jx4prjxqd49nf8zb732pjbw19qbii6v9fbak7cmlc"))))
    (supported-systems '("x86_64-linux"))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("nvvm" "nvvm")
          ("LICENSE" "share/doc/cuda-nvvm/LICENSE"))))
    (home-page "https://developer.nvidia.com/cuda-toolkit")
    (synopsis "NVIDIA CUDA NVVM compiler library and libdevice")
    (description
     "This package provides NVIDIA's NVVM compiler support files, including
@file{libnvvm.so} and @file{nvvm/libdevice/libdevice.10.bc}.")
    (license (license:nonfree
              "https://developer.nvidia.com/nvidia-cuda-license"))))

(define-public nvshmem
  (package
    (name "nvshmem")
    (version "3.3.20")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://storage.googleapis.com/mirror.tensorflow.org/"
             "developer.download.nvidia.com/compute/nvshmem/redist/"
             "libnvshmem/linux-x86_64/libnvshmem-linux-x86_64-"
             version "_cuda13-archive.tar"))
       (sha256
        (base32 "1fvajfp1w8f4hmwvv9x0ra5dz5as229lfbqzi4aqrk4r44gshrkd"))))
    (supported-systems '("x86_64-linux"))
    (build-system gnu-build-system)
    (arguments
     (list
      #:modules '((guix build utils)
                  (guix build gnu-build-system))
      #:substitutable? #t
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (delete 'check)
          (delete 'make-dynamic-linker-cache)
          (replace 'build
            (lambda* (#:key inputs #:allow-other-keys)
              (let* ((libc (assoc-ref inputs "libc"))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     (cuda (assoc-ref inputs "cuda-toolkit"))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (rpath (string-join
                             (list "$ORIGIN"
                                   (string-append #$output "/lib")
                                   (string-append cuda "/lib")
                                   (string-append cuda "/lib64")
                                   (string-append libc "/lib")
                                   (string-append gcc-lib "/lib"))
                             ":")))
                (define (patch-elf file)
                  (make-file-writable file)
                  (unless (string-contains file ".so")
                    (format #t "Setting interpreter on '~a'...~%" file)
                    (invoke "patchelf" "--set-interpreter" ld.so file))
                  (format #t "Setting RPATH on '~a'...~%" file)
                  (invoke "patchelf" "--set-rpath" rpath "--force-rpath" file))

                (for-each (lambda (file)
                            (when (and (elf-file? file)
                                       ;; CUDA device images are ELF-like
                                       ;; inputs consumed by the driver, not
                                       ;; host binaries with an interpreter.
                                       (not (string-contains file ".cubin")))
                              (patch-elf file)))
                          (find-files "."
                                      (lambda (file stat)
                                        (eq? 'regular (stat:type stat))))))))
          (replace 'install
            (lambda _
              (for-each (lambda (dir)
                          (copy-recursively
                           dir
                           (string-append #$output "/" dir)))
                        '("bin" "include" "lib" "share"))
              (install-file "LICENSE" #$output))))))
    (native-inputs (list patchelf-0.16))
    (inputs `(("cuda-toolkit" ,cuda-toolkit)
              ("gcc:lib" ,gcc "lib")))
    (home-page "https://developer.nvidia.com/nvshmem")
    (synopsis "NVIDIA OpenSHMEM implementation for NVIDIA GPUs")
    (description
     "NVSHMEM is NVIDIA's OpenSHMEM implementation for clusters of NVIDIA
GPUs.  This package provides the CUDA 13 NVSHMEM runtime, headers, device
libraries, plugins, examples, and performance test binaries.")
    (license (license:nonfree "https://developer.nvidia.com/nvshmem"))))

(define-public cuda-toolkit-11.8
  (package
    (inherit cuda-toolkit)
    (version "11.8.0")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://developer.download.nvidia.com/compute/cuda/11.8.0/"
                       "local_installers/cuda_11.8.0_520.61.05_linux.run"))
       (sha256
        (base32 "05jskb06lw0v1m52pg2zhm5v78837cb9pgcsxnxsgr7b7apw88wj"))))))

(define-public cudnn
  (package
    (name "cudnn")
    (version "9.17.0.29")
    (source
     (origin
       (uri (string-append
             "https://developer.download.nvidia.com/compute/cudnn/redist/cudnn/"
             "linux-x86_64/cudnn-linux-x86_64-"
             version "_cuda13-archive.tar.xz"))
       (sha256
        (base32 "17jhbf5n22ifrg0mdvybazjgg9iz1w9fdajhi0d2mj4kah3iaps5"))
       (method url-fetch)))
    (supported-systems '("x86_64-linux"))
    (build-system gnu-build-system)
    (arguments
     (list
      #:modules '((guix build utils)
                  (guix build gnu-build-system)
                  (ice-9 match))
      #:substitutable? #t
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (delete 'check)
          (replace 'build
            (lambda* (#:key inputs #:allow-other-keys)
              (define libc
                (assoc-ref inputs "libc"))
              (define gcc-lib
                (assoc-ref inputs "gcc:lib"))
              (define ld.so
                (search-input-file inputs
                                   #$(glibc-dynamic-linker)))
              (define rpath
                (string-join (list "$ORIGIN"
                                   (string-append #$output "/lib")
                                   (string-append #$output "/nvvm/lib64")
                                   (string-append libc "/lib")
                                   (string-append gcc-lib "/lib")) ":"))

              (define (patch-elf file)
                (make-file-writable file)
                (unless (string-contains file ".so")
                  (format #t "Setting interpreter on '~a'...~%" file)
                  (invoke "patchelf" "--set-interpreter" ld.so file))
                (format #t "Setting RPATH on '~a'...~%" file)
                (invoke "patchelf" "--set-rpath" rpath "--force-rpath" file))

              (for-each (lambda (file)
                          (when (elf-file? file)
                            (patch-elf file)))
                        (find-files "."
                                    (lambda (file stat)
                                      (eq? 'regular
                                           (stat:type stat)))))))
          (replace 'install
            (lambda _
              (let ((lib (string-append #$output "/lib"))
                    (include (string-append #$output "/include")))
                (mkdir-p #$output)
                (copy-recursively "lib" lib)
                (copy-recursively "include" include)))))))
    (native-inputs (list patchelf-0.16))
    (inputs `(("gcc:lib" ,gcc "lib")))
    (home-page "https://developer.nvidia.com/cuda-toolkit")
    (synopsis "NVIDIA CUDA Deep Neural Network library (cuDNN)")
    (description "This package provides the CUDA Deep Neural Network library.")
    (license (license:nonfree
              "https://docs.nvidia.com/deeplearning/cudnn/sla/index.html"))))

(define-public cudnn-8.9
  (package
    (inherit cudnn)
    (version "8.9.1.23")
    (source
     (origin
       (uri (string-append
             "https://developer.download.nvidia.com/compute/cudnn/redist/cudnn/"
             "linux-x86_64/cudnn-linux-x86_64-"
             version "_cuda11-archive.tar.xz"))
       (sha256
        (base32 "0p286gnjslz06z9vff136pq8srkax75nbklmvg4r11g2cxr8ind6"))
       (method url-fetch)))))

(define-public cudnn-8.6
  (package
    (inherit cudnn)
    (version "8.6.0.163")
    (source
     (origin
       (uri (string-append
             "https://developer.download.nvidia.com/compute/cudnn/redist/cudnn/"
             "linux-x86_64/cudnn-linux-x86_64-"
             version "_cuda11-archive.tar.xz"))
       (sha256
        (base32 "0p286gnjslz06z9vff136pq8srkax75nbklmvg4r11g2cxr8ind6"))
       (method url-fetch)))))

(define-public dlpack
  (package
    (name "dlpack")
    (version "1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dmlc/dlpack")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vlp8gcf7s3snalj6xmvgqxxn96fki6gw9hzph30gmgdbaz730j6"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f)) ;no tests.
    (home-page "https://github.com/dmlc/dlpack")
    (synopsis "In Memory Tensor Structure")
    (description
     "This package provides an open in-memory tensor structure for
sharing tensors among frameworks.  DLPack enables
@itemize
@item Easier sharing of operators between deep learning frameworks.
@item Easier wrapping of vendor level operator implementations, allowing
collaboration when introducing new devices/ops.
@item Quick swapping of backend implementations, like different version of
BLAS
@item For final users,this could bring more operators, and possibility of
mixing usage between frameworks.
@end itemize

This package does not intend to implement Tensor and Ops, but instead use this
as common bridge to reuse tensor and ops across frameworks.")
    (license license-gnu:asl2.0)))

(define-public cudnn-frontend
  (package
    (name "cudnn-frontend")
    (version "1.16.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/cudnn-frontend")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01bpfcr12xlg5wmg0bdgaic2an71mqvpnp60nplzhk8djmb725sb"))
       (modules '((guix build utils)))
       (snippet #~(begin
                    (delete-file-recursively
                     "include/cudnn_frontend/thirdparty")
                    (substitute* (find-files "include" "\\.(cpp|h|hpp)")
                      (("\"cudnn_frontend/thirdparty/nlohmann/json\\.hpp\"")
                       "<nlohmann/json.hpp>"))))
       (patches (myguix-patches
                 "nvidia-cudnn-frontend_find_built_dlpack.patch"
                 "nvidia-cudnn-frontend_use_store_so.patch"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;No tests defined
      #:modules '((guix build pyproject-build-system)
                  (guix build union)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build union))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set_cuda_paths
            (lambda _
              (substitute* "python/cudnn/__init__.py"
                (("@store-cudnn\\.so-path@")
                 (format #f "\"~a/lib/libcudnn.so\""
                         #$(this-package-input "cudnn"))))
              (setenv "CUDA_PATH"
                      #$(this-package-input "cuda-toolkit"))
              (setenv "CUDNN_PATH"
                      #$(this-package-input "cudnn"))
              (setenv "CUDNN_FRONTEND_FETCH_PYBINDS_IN_CMAKE" "0")
              (setenv "CMAKE_BUILD_PARALLEL_LEVEL"
                      (number->string (parallel-job-count)))))
          (add-after 'install 'post-install
            (lambda _
              (union-build (string-append #$output "/include")
                           (find-files (string-append #$output "/lib")
                                       (lambda (file stat)
                                         (string-suffix? "include" file))
                                       #:directories? #t)))))))
    (native-inputs (list cmake dlpack pybind11 python-setuptools python-wheel))
    (inputs (list cuda-toolkit nlohmann-json cudnn))
    (home-page "https://github.com/NVIDIA/cudnn-frontend")
    (synopsis "cuDNN API header-only library")
    (description
     "This package provides a C++ header-only library that wraps
the NVIDIA CUDA Deep Neural Network library (cuDNN) C backend API.  This entry
point to the same API is less verbose (without loss of control), and adds
functionality on top of the backend API, such as errata filters and
autotuning.")
    (license license-gnu:expat)))

(define-public cutlass
  (package
    (name "cutlass")
    (version "4.1.0")
    (home-page "https://github.com/NVIDIA/cutlass")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/cutlass")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yxss2jxbgjija8c7cryjq75irrnj17f5yjfppmaf2y21x7bm3v5"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DCUTLASS_ENABLE_EXAMPLES=NO"
              "-DCUTLASS_ENABLE_TOOLS=YES"
              "-DCUTLASS_ENABLE_LIBRARY=YES"
              "-DCUTLASS_ENABLE_PROFILER=YES"
              "-DCUTLASS_ENABLE_PERFORMANCE=YES"
              "-DCUTLASS_ENABLE_CUDNN=YES"
              "-DCUTLASS_ENABLE_CUBLAS=YES"
              "-DCUTLASS_ENABLE_F16C=YES"
              "-DCUTLASS_ENABLE_TESTS=NO"
              "-DCUTLASS_INSTALL_TESTS=NO"
              "-DCUTLASS_NVCC_ARCHS=80;86;89"
              "-DCUTLASS_LIBRARY_KERNELS=all")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-cuda-build
            (lambda _
              (substitute* "CMakeLists.txt"
                (("--user")
                 (string-append "--prefix="
                                #$output)))
              (setenv "PYTHONPATH"
                      (string-append (getcwd) "/python"))))
          (add-before 'build 'set_cuda_paths
            (lambda _
              (setenv "CUDACXX"
                      #$(file-append (this-package-input "cuda-toolkit")
                                     "/bin/nvcc"))))
          (add-after 'install 'cleanup
            (lambda _
              (delete-file-recursively (string-append #$output "/test")))))))
    (native-inputs (list python python-setuptools git-minimal))
    (inputs (list cuda-toolkit cudnn))
    (propagated-inputs (list nvidia-driver
                             python-networkx
                             python-numpy
                             python-pydot
                             python-scipy
                             python-treelib))
    (synopsis
     "CUDA C++ template abstractions for high-performance linear algebra")
    (description
     "CUTLASS is a collection of CUDA C++ template abstractions for implementing
high-performance matrix-matrix multiplication (GEMM) and related computations
at all levels and scales within CUDA.  It incorporates strategies for
hierarchical decomposition and data movement similar to those used to
implement cuBLAS and cuDNN.

CUTLASS decomposes these ``moving parts'' into reusable, modular software
components abstracted by C++ template classes.  Primitives for different
levels of a conceptual parallelization hierarchy can be specialized and tuned
via custom tiling sizes, data types, and other algorithmic policy.  The
resulting flexibility simplifies their use as building blocks within custom
kernels and applications.")
    (license license-gnu:bsd-3)))

(define-public cutlass-headers
  (package
    (name "cutlass-headers")
    (version "4.1.0")
    (home-page "https://github.com/NVIDIA/cutlass")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/cutlass")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yxss2jxbgjija8c7cryjq75irrnj17f5yjfppmaf2y21x7bm3v5"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:substitutable? #t
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan ''(("include" "include")
                        ("LICENSE.txt" "LICENSE"))))
    (synopsis
     "CUDA C++ template abstractions for high-performance linear algebra")
    (description
     "CUTLASS is a collection of CUDA C++ template abstractions for implementing
high-performance matrix-matrix multiplication (GEMM) and related computations
at all levels and scales within CUDA.  It incorporates strategies for
hierarchical decomposition and data movement similar to those used to
implement cuBLAS and cuDNN.")
    (license license-gnu:bsd-3)))

(define-public cutlass-headers-3.4
  (package
    (inherit cutlass-headers)
    (name "cutlass-headers")
    (version "3.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/cutlass")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0i8h7hfa7ixlhk58p7cyam6l7zzbsir6jm6zv3vfjc6cbp8bqlzk"))))))

(define-public cutlass-tools
  (package
    (name "cutlass-tools")
    (version "4.1.0")
    (home-page "https://github.com/NVIDIA/cutlass")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/cutlass")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yxss2jxbgjija8c7cryjq75irrnj17f5yjfppmaf2y21x7bm3v5"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:substitutable? #t
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan ''(("tools" "tools")
                        ("LICENSE.txt" "LICENSE"))))
    (synopsis
     "CUDA C++ template abstractions for high-performance linear algebra")
    (description
     "CUTLASS is a collection of CUDA C++ template abstractions for implementing
high-performance matrix-matrix multiplication (GEMM) and related computations
at all levels and scales within CUDA.  It incorporates strategies for
hierarchical decomposition and data movement similar to those used to
implement cuBLAS and cuDNN.")
    (license license-gnu:bsd-3)))

(define-public cutlass-tools-3.4
  (package
    (inherit cutlass-tools)
    (name "cutlass-tools")
    (version "3.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/cutlass")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0i8h7hfa7ixlhk58p7cyam6l7zzbsir6jm6zv3vfjc6cbp8bqlzk"))))))

;; Python helpers from CUTLASS needed by vLLM's CUTLASS codegen (machete).
;; Package the "python/" subtree of CUTLASS so that the module
;; `cutlass_library` is importable at build time.
(define-public cutlass-python
  (package
    (name "cutlass-python")
    (version "4.1.0")
    (home-page "https://github.com/NVIDIA/cutlass")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/cutlass")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yxss2jxbgjija8c7cryjq75irrnj17f5yjfppmaf2y21x7bm3v5"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:substitutable? #t
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan ''(("python" "python")
                        ("LICENSE.txt" "LICENSE"))))
    (synopsis "CUTLASS Python utilities (cutlass_library)")
    (description
     "This package provides the Python helpers from CUTLASS used for code
generation (the @code{cutlass_library} module).  It is useful for projects
like vLLM that import CUTLASS' Python tooling during their build.")
    (license license-gnu:bsd-3)))

(define-public cutlass-python-3.4
  (package
    (inherit cutlass-python)
    (name "cutlass-python")
    (version "3.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/cutlass")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0i8h7hfa7ixlhk58p7cyam6l7zzbsir6jm6zv3vfjc6cbp8bqlzk"))))))

(define-public python-cuda-core
  (package
    (name "python-cuda-core")
    ;; Keep this version aligned with the consumers currently packaged in this
    ;; channel (e.g. nvmath-python requires cuda-core < 0.4).
    (version "0.3.2")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/b2/75/"
                       "cb52e7d8c44ef4bf1313251685adc0c6568d51b9790edf7a1ecdf0135394/"
                       "cuda_core-0.3.2-cp312-cp312-manylinux_2_24_x86_64.manylinux_"
                       "2_28_x86_64.whl"))
       (sha256
        (base32 "0klyi5wgjvg3n4ym7md0dzkp8vndf4js3i13wv6szcr99lranf0k"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          ;; The wheel is the source; just place it where the installer expects it.
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     (cuda (assoc-ref inputs "cuda-toolkit"))
                     (cuda-lib64 (string-append cuda "/lib64"))
                     (nvda (assoc-ref inputs "nvidia-driver"))
                     (nvda-lib (and nvda
                                    (string-append nvda "/lib")))
                     (rpath-common (string-append (dirname ld.so)
                                                  ":"
                                                  cuda-lib64
                                                  ":"
                                                  nvda-lib
                                                  ":"
                                                  gcc-lib
                                                  "/lib"))
                     (rpath (string-append
                             "$ORIGIN:$ORIGIN/..:$ORIGIN/_internal:$ORIGIN/../_internal:"
                             rpath-common)))
                (for-each (lambda (file)
                            (invoke "patchelf" "--set-rpath" rpath file))
                          (find-files site "\\.so$"))))))))
    (native-inputs (list patchelf-0.16))
    (inputs (list (list "cuda-toolkit" cuda-toolkit)
                  (list "nvidia-driver" nvidia-driver)
                  (list "gcc:lib" gcc "lib")))
    (propagated-inputs (list python-cuda-bindings python-cuda-pathfinder
                             python-numpy))
    (home-page "https://github.com/NVIDIA/cuda-python")
    (supported-systems '("x86_64-linux"))
    (synopsis "Pythonic access to core CUDA functionality")
    (description
     "This package provides @code{cuda.core}, a Pythonic interface to the CUDA
Driver, Runtime and related core functionality, packaged from the pre-built
wheel.")
    (license license-gnu:asl2.0)))

(define-public python-cuda-tile
  (package
    (name "python-cuda-tile")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/63/7a/"
                       "bcbcb783bb07bfbdc3e9c4ed28da9603d6a1c71f59e79ac25e974ec3d7e2/"
                       "cuda_tile-1.0.1-cp312-cp312-manylinux2014_x86_64.whl"))
       (sha256
        (base32 "1kb6by7i4yf66d3qf13icinhwr6dkr7c8i5hqs57j0bb1gchh5vx"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))
          (add-after 'install 'patch-libcuda-loader
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (loader (string-append site "/cuda/tile/_load_libcuda.py"))
                     (nvda (assoc-ref inputs "nvidia-driver"))
                     (libcuda (string-append nvda "/lib/libcuda.so.1")))
                ;; cuda.tile eagerly loads libcuda via ctypes.  Under sanitized
                ;; environments (e.g. `guix shell --pure`), libcuda is not
                ;; discoverable by name unless the driver package is in the
                ;; profile.  Prefer the system search path, but fall back to
                ;; the libcuda shipped with the driver input.
                (when (file-exists? loader)
                  (substitute* loader
                    (("^    _dll = CDLL\\(\"libcuda\\.so\\.1\"\\)$")
                     (string-append "    try:\n"
                                    "        _dll = CDLL(\"libcuda.so.1\")\n"
                                    "    except OSError:\n"
                                    "        _dll = CDLL(\""
                                    libcuda
                                    "\")")))))))
          (add-after 'patch-libcuda-loader 'patch-elf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (python (assoc-ref inputs "python:lib"))
                     (python-lib (string-append python "/lib"))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     (cuda (assoc-ref inputs "cuda-toolkit"))
                     (cuda-lib64 (string-append cuda "/lib64"))
                     (nvda (assoc-ref inputs "nvidia-driver"))
                     (nvda-lib (and nvda
                                    (string-append nvda "/lib")))
                     (rpath-common (string-append (dirname ld.so)
                                                  ":"
                                                  python-lib
                                                  ":"
                                                  cuda-lib64
                                                  ":"
                                                  nvda-lib
                                                  ":"
                                                  gcc-lib
                                                  "/lib"))
                     (rpath (string-append "$ORIGIN:$ORIGIN/..:" rpath-common)))
                (for-each (lambda (file)
                            (invoke "patchelf" "--set-rpath" rpath file))
                          (find-files site "\\.so$"))))))))
    (native-inputs (list patchelf-0.16))
    (inputs (list (list "python:lib" python)
                  (list "cuda-toolkit" cuda-toolkit)
                  (list "gcc:lib" gcc "lib")))
    (propagated-inputs (list python-typing-extensions nvidia-driver))
    (home-page "https://docs.nvidia.com/cuda/cutile-python/")
    (supported-systems '("x86_64-linux"))
    (synopsis "CUDA Tile programming model for Python")
    (description
     "This package provides @code{cuda.tile}, a Python DSL exposing the CUDA
Tile programming model, installed from the pre-built wheel.")
    (license license-gnu:asl2.0)))

(define-public python-nvtx
  (package
    (name "python-nvtx")
    (version "0.2.14")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/81/94/"
                       "b37d634fef8677ce525b5bfd2886737ea2c064bc3576fc84423973ff5b97/"
                       "nvtx-0.2.14-cp312-cp312-manylinux_2_17_x86_64.manylinux2014_"
                       "x86_64.whl"))
       (sha256
        (base32 "1n5b3apsbhlfknyj6nc9xvkvwrlvza0awb51r2qcwswr0gcybvqp"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist"))))))
    (home-page "https://github.com/NVIDIA/NVTX")
    (supported-systems '("x86_64-linux"))
    (synopsis "Python bindings for NVTX")
    (description
     "This package provides the @code{nvtx} Python bindings, installed from the
pre-built wheel.")
    (license license-gnu:asl2.0)))

(define-public python-ncu-report
  (package
    (name "python-ncu-report")
    (version "2025.3.1")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/ab/cc/"
                       "c6c6962ef799168571ef816e46662a31f0d39b4db4f79ab52d375dd975ac/"
                       "ncu_report-2025.3.1-cp37-abi3-manylinux_2_25_x86_64.whl"))
       (sha256
        (base32 "0yjr488c696z4aba0pzywa9pndlinn10rz5yrm38wrajhxi9hm3n"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))
          (replace 'install
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let ((site-dir (site-packages inputs outputs)))
                (define (extract file)
                  (invoke "python"
                          "-m"
                          "zipfile"
                          "-e"
                          file
                          site-dir))

                (let* ((wheel-dir (or (assoc-ref outputs "wheel") "dist"))
                       (wheels (find-files wheel-dir "\\.whl$")))
                  (when (null? wheels)
                    (error "no wheels found in" wheel-dir))
                  (when (> (length wheels) 1)
                    (error "multiple wheels are not supported" wheels))
                  (for-each extract wheels))

                (for-each (lambda (directory)
                            (let ((purelib (string-append directory "/purelib"))
                                  (platlib (string-append directory "/platlib")))
                              (when (file-exists? purelib)
                                (copy-recursively purelib site-dir)
                                (delete-file-recursively purelib))
                              (when (file-exists? platlib)
                                (copy-recursively platlib site-dir)
                                (delete-file-recursively platlib))
                              (delete-file-recursively directory)))
                          (find-files site-dir "\\.data$"
                                      #:directories? #t)))))
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     (rpath (string-append "$ORIGIN:"
                                           (dirname ld.so) ":" gcc-lib "/lib")))
                (for-each (lambda (file)
                            (invoke "patchelf" "--set-rpath" rpath file))
                          (find-files site "\\.so$"))))))))
    (native-inputs (list patchelf-0.16))
    (inputs (list (list "gcc:lib" gcc "lib")))
    (home-page "https://developer.nvidia.com/nsight-compute")
    (supported-systems '("x86_64-linux"))
    (synopsis "Nsight Compute report parsing library")
    (description
     "This package provides @code{ncu_report}, a Python interface for reading
and processing NVIDIA Nsight Compute reports, installed from the pre-built
wheel.")
    (license (license:nonfree "https://developer.nvidia.com/nsight-compute"))))

(define-public python-nsight-python
  (package
    (name "python-nsight-python")
    (version "0.9.5")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/83/ad/"
                       "7fc6b4d3f0e9f66e2f4f674fbfc723065e871ae11d3b62517ace5a6db659/"
                       "nsight_python-0.9.5-py3-none-any.whl"))
       (sha256
        (base32 "0a2py7rjhalm38c962m8sg957rzczsygx2b3wn24nqzp9d2a3jn2"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist"))))))
    (propagated-inputs (list python-cuda-core
                             python-matplotlib
                             python-ncu-report
                             python-numpy
                             python-nvidia-ml-py
                             python-nvtx
                             python-pandas))
    (home-page "https://docs.nvidia.com/nsight-python/index.html")
    (supported-systems '("x86_64-linux"))
    (synopsis "Python kernel profiling interface for NVIDIA Nsight tools")
    (description
     "This package provides NVIDIA's Nsight Python interface, which automates
kernel profiling and performance analysis across multiple configurations.")
    (license license-gnu:asl2.0)))

(define-public python-cupti-python
  (package
    (name "python-cupti-python")
    (version "13.0.1")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/5b/03/"
                       "8ac5665795e995ab37e0be132a2ea32088c6a6294da709039b11a9029c25/"
                       "cupti_python-13.0.1-cp312-cp312-manylinux2014_x86_64."
                       "manylinux_2_17_x86_64.whl"))
       (sha256
        (base32 "0vmrfbwg450dnaa0q9cai0b6famq9nj9jwsflahix2y4kb8h0sc6"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     (cuda (assoc-ref inputs "cuda-toolkit"))
                     (cuda-lib64 (string-append cuda "/lib64"))
                     (nvda (assoc-ref inputs "nvidia-driver"))
                     (nvda-lib (and nvda
                                    (string-append nvda "/lib")))
                     (rpath (string-append "$ORIGIN:$ORIGIN/..:"
                                           (dirname ld.so)
                                           ":"
                                           cuda-lib64
                                           ":"
                                           nvda-lib
                                           ":"
                                           gcc-lib
                                           "/lib")))
                (for-each (lambda (file)
                            (invoke "patchelf" "--set-rpath" rpath file))
                          (find-files site "\\.so$"))))))))
    (native-inputs (list patchelf-0.16))
    (inputs (list (list "cuda-toolkit" cuda-toolkit)
                  (list "nvidia-driver" nvidia-driver)
                  (list "gcc:lib" gcc "lib")))
    (propagated-inputs (list python-cuda-bindings python-numpy))
    (home-page "https://docs.nvidia.com/cupti-python/")
    (supported-systems '("x86_64-linux"))
    (synopsis "Python bindings for the CUDA Profiling Tools Interface")
    (description
     "This package provides Python APIs for NVIDIA CUPTI (CUDA Profiling Tools
Interface), installed from the pre-built wheel.")
    (license (license:nonfree "https://docs.nvidia.com/cupti-python/"))))

(define-public python-cuda-pathfinder
  (package
    (name "python-cuda-pathfinder")
    (version "1.3.3")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/0b/02/"
                       "4dbe7568a42e46582248942f54dc64ad094769532adbe21e525e4edf7bc4/"
                       "cuda_pathfinder-1.3.3-py3-none-any.whl"))
       (sha256
        (base32 "1cdvv42vxm1pb95fy6hyxa063zaxfzl1nxsajlsc3xq4wijbd14r"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          ;; The wheel is the source; just place it where the installer expects it.
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist"))))))
    (home-page "https://github.com/NVIDIA/cuda-python")
    (supported-systems '("x86_64-linux"))
    (synopsis "Pathfinder for CUDA Python components")
    (description
     "This package provides @code{cuda.pathfinder}, utilities for locating CUDA
components installed in the user's Python environment.")
    (license license-gnu:asl2.0)))

(define-public python-cuda-bindings
  (package
    (name "python-cuda-bindings")
    (version "13.1.1")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/4a/8e/"
                       "368295623ee43fba622909d780fbb6863efc1638dff55f67a0f04eac6470/"
                       "cuda_bindings-13.1.1-cp312-cp312-manylinux_2_24_x86_64."
                       "manylinux_2_28_x86_64.whl"))
       (sha256
        (base32 "126l94bj8ad9wbg1g8i0cyd322an0bymxza028aqznfw7hd5sy15"))
       (file-name (string-append "cuda-bindings-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          ;; The wheel is the source; just place it where the installer expects it.
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (nvda (assoc-ref inputs "nvidia-driver"))
                     (nvda-lib (and nvda
                                    (string-append nvda "/lib")))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     ;; NOTE: cuda-bindings resolves CUDA libraries at runtime via
                     ;; dlopen, so include CUDA driver libs in RUNPATH when present.
                     (rpath-common (if nvda-lib
                                       (string-append (dirname ld.so)
                                                      ":"
                                                      nvda-lib
                                                      ":"
                                                      gcc-lib
                                                      "/lib")
                                       (string-append (dirname ld.so) ":"
                                                      gcc-lib "/lib")))
                     (rpath (string-append
                             "$ORIGIN:$ORIGIN/..:$ORIGIN/_internal:$ORIGIN/_bindings:"
                             "$ORIGIN/../_internal:$ORIGIN/../_bindings:"
                             rpath-common)))
                (for-each (lambda (file)
                            (invoke "patchelf" "--set-rpath" rpath file))
                          (find-files site "\\.so$"))))))))
    (native-inputs (list patchelf-0.16))
    (inputs (list (list "nvidia-driver" nvidia-driver)
                  (list "gcc:lib" gcc "lib")))
    (propagated-inputs (list python-cuda-pathfinder))
    (home-page "https://github.com/NVIDIA/cuda-python")
    (supported-systems '("x86_64-linux"))
    (synopsis "Low-level CUDA C API bindings for Python")
    (description
     "This package provides @code{cuda.bindings}, low-level Python bindings to
the CUDA Driver, Runtime, NVRTC, nvJitLink, NVVM and other CUDA APIs.")
    (license (license:nonfree "https://docs.nvidia.com/cuda/cuda-python/"))))

(define-public python-cuda-python
  (package
    (name "python-cuda-python")
    (version "13.1.1")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/cd/08/"
                       "b5e3b9822662d72d540d830531e3ab6a7cabbda3dd56175696aabccfeb76/"
                       "cuda_python-13.1.1-py3-none-any.whl"))
       (sha256
        (base32 "1nahf17vxsfi5bx2i4vkd0b5m520i2i9fmslvll3srw2ckzc8k4l"))
       (file-name (string-append "cuda-python-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     (rpath (string-append "$ORIGIN:"
                                           (dirname ld.so) ":" gcc-lib "/lib")))
                (for-each (lambda (file)
                            (invoke "patchelf" "--set-rpath" rpath file))
                          (find-files site "\\.so$"))))))))
    (inputs (list (list "gcc:lib" gcc "lib")))
    (native-inputs (list patchelf-0.16))
    (propagated-inputs (list python-cuda-bindings
                             python-cuda-pathfinder))
    (home-page "https://github.com/NVIDIA/cuda-python")
    (supported-systems '("x86_64-linux"))
    (synopsis "Metapackage for CUDA Python subpackages")
    (description
     "This package provides the NVIDIA CUDA Python metapackage, packaged from
the pre-built wheel.  It propagates the runtime dependencies declared by the
upstream wheel so the @code{cuda} Python namespace is available in Guix
environments just as it would be when installed with pip.")
    (license (license:nonfree "https://docs.nvidia.com/cuda/cuda-python/"))))

(define-public python-apache-tvm-ffi
  (package
    (name "python-apache-tvm-ffi")
    (version "0.1.9")
    (home-page "https://github.com/apache/tvm-ffi")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/70/ef/"
                       "5402da5d37f5270fd88ea0348acca78dba9be8bdbf6c2bcae0935eb03ef1/"
                       "apache_tvm_ffi-0.1.9-cp312-abi3-manylinux_2_24_x86_64."
                       "manylinux_2_28_x86_64.whl"))
       (sha256
        (base32 "0rac1cfdanffavyl1manjsv2gjnky87lymlkdkzlbb5ck4sb8ppl"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;Tests are not distributed with the wheel.
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     (rpath (string-append "$ORIGIN:$ORIGIN/lib:"
                                           (dirname ld.so) ":"
                                           gcc-lib "/lib")))
                (for-each (lambda (file)
                            (invoke "patchelf" "--set-rpath" rpath file))
                          (find-files site "\\.so$"))))))))
    (native-inputs (list patchelf-0.16))
    (inputs (list (list "gcc:lib" gcc "lib")))
    (propagated-inputs (list python-typing-extensions))
    (supported-systems '("x86_64-linux"))
    (synopsis "Open ABI and FFI runtime for machine learning systems")
    (description
     "This package provides Apache TVM FFI, an open ABI and FFI runtime used by
machine learning systems and DSLs such as the NVIDIA CUTLASS Python DSL.  It
is installed from the pre-built PyPI wheel.")
    (license license-gnu:asl2.0)))

(define-public python-nvidia-cutlass-dsl-libs-base
  (package
    (name "python-nvidia-cutlass-dsl-libs-base")
    (version "4.4.1")
    (home-page "https://github.com/NVIDIA/cutlass")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/b4/c1/"
                       "acca814bc209562ef6cefbdec2ca36520f9a0380cdc7c6feaa69874bb50d/"
                       "nvidia_cutlass_dsl_libs_base-4.4.1-cp312-cp312-manylinux_2_"
                       "28_x86_64.whl"))
       (sha256
        (base32 "0092av7j68fsjqnxvpvb171d34672g1m7d1wpc8jk27p91qkspms"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (dsl-root (string-append site "/nvidia_cutlass_dsl"))
                     (lib-dir (string-append dsl-root "/lib"))
                     (mlir-dir (string-append dsl-root
                                "/python_packages/cutlass/_mlir" "/_mlir_libs"))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (nvda (assoc-ref inputs "nvidia-driver"))
                     (nvda-lib (and nvda
                                    (string-append nvda "/lib")))
                     (rpath-common (if nvda-lib
                                       (string-append (dirname ld.so) ":"
                                                      nvda-lib)
                                       (dirname ld.so)))
                     (lib-rpath (string-append "$ORIGIN:" rpath-common))
                     (mlir-rpath (string-append
                                  "$ORIGIN:$ORIGIN/../../../../lib:"
                                  rpath-common)))
                (define (patch dir rpath)
                  (when (file-exists? dir)
                    (for-each (lambda (file)
                                (invoke "patchelf" "--set-rpath" rpath file))
                              (find-files dir "\\.so$"))))
                (patch lib-dir lib-rpath)
                (patch mlir-dir mlir-rpath)))))))
    (native-inputs (list patchelf-0.16))
    (inputs (list nvidia-driver))
    (propagated-inputs (list python-cuda-python
                             python-numpy
                             python-typing-extensions))
    (supported-systems '("x86_64-linux"))
    (synopsis "Base runtime for the NVIDIA CUTLASS Python DSL")
    (description
     "This package provides the base Python modules and shared libraries for
the NVIDIA CUTLASS Python DSL (CuTe DSL), installed from the pre-built PyPI
wheel.")
    (license (license:nonfree
              "https://docs.nvidia.com/cutlass/index.html#license"))))

(define-public python-nvidia-cutlass-dsl-libs-cu13
  (package
    (name "python-nvidia-cutlass-dsl-libs-cu13")
    (version "4.4.1")
    (home-page "https://github.com/NVIDIA/cutlass")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "https://files.pythonhosted.org/packages/81/36/"
                       "a8ea89547d3a7a73e1bde28010e744b10f4c866f43532b286b1e62ac50d5/"
                       "nvidia_cutlass_dsl_libs_cu13-4.4.1-cp312-cp312-manylinux_2_"
                       "28_x86_64.whl"))
       (sha256
        (base32 "1iya07jn6zla0701r4idfqnvs7q9kl0d397cggz0m5lkq8ayvzir"))
       (file-name (string-append name "-" version ".whl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:modules '((guix build pyproject-build-system)
                  (guix build utils))
      #:imported-modules `(,@%pyproject-build-system-modules (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key source #:allow-other-keys)
              (mkdir-p "dist")
              (install-file source "dist")))
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "site-packages$"
                                            #:directories? #t)))
                     (dsl-root (string-append site "/nvidia_cutlass_dsl"))
                     (lib-dir (string-append dsl-root "/lib"))
                     (mlir-dir (string-append dsl-root
                                "/python_packages/cutlass/_mlir" "/_mlir_libs"))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (nvda (assoc-ref inputs "nvidia-driver"))
                     (nvda-lib (and nvda
                                    (string-append nvda "/lib")))
                     (rpath-common (if nvda-lib
                                       (string-append (dirname ld.so) ":"
                                                      nvda-lib)
                                       (dirname ld.so)))
                     (lib-rpath (string-append "$ORIGIN:" rpath-common))
                     (mlir-rpath (string-append
                                  "$ORIGIN:$ORIGIN/../../../../lib:"
                                  rpath-common)))
                (define (patch dir rpath)
                  (when (file-exists? dir)
                    (for-each (lambda (file)
                                (invoke "patchelf" "--set-rpath" rpath file))
                              (find-files dir "\\.so$"))))
                (patch lib-dir lib-rpath)
                (patch mlir-dir mlir-rpath)))))))
    (native-inputs (list patchelf-0.16))
    (inputs (list nvidia-driver))
    (propagated-inputs (list python-cuda-python
                             python-numpy
                             python-typing-extensions))
    (supported-systems '("x86_64-linux"))
    (synopsis "CUDA 13 runtime for the NVIDIA CUTLASS Python DSL")
    (description
     "This package provides the CUDA 13-specific shared libraries for the
NVIDIA CUTLASS Python DSL (CuTe DSL), installed from the pre-built PyPI wheel.")
    (license (license:nonfree
              "https://docs.nvidia.com/cutlass/index.html#license"))))

;; Upstream 4.4.1 split this into a meta wheel plus base and CUDA 13 wheels.
;; Package the CUDA 13 wheel directly because it is a strict superset of the
;; base payload on x86_64-linux and fits Guix's Python packaging model.
(define-public python-nvidia-cutlass-dsl
  (package
    (inherit python-nvidia-cutlass-dsl-libs-cu13)
    (name "python-nvidia-cutlass-dsl")
    (propagated-inputs
     (modify-inputs (package-propagated-inputs python-nvidia-cutlass-dsl-libs-cu13)
       (append python-apache-tvm-ffi)))
    (synopsis "NVIDIA CUTLASS Python DSL")
    (description
     "This package provides the NVIDIA CUTLASS Python DSL (CuTe DSL).
Upstream split version 4.4.1 into a meta wheel plus base and CUDA 13 wheels; on
x86_64-linux this package installs the CUDA 13 wheel directly because it is a
strict superset of the base payload and includes the required runtime
artifacts.  It also propagates Apache TVM FFI so TVM FFI-backed compilation
works out of the box.")))

(define-public nccl
  (package
    (name "nccl")
    (version "2.28.9-1")
    (source
     (origin
       (method git-fetch)
       (file-name (git-file-name name version))
       (uri (git-reference
             (url "https://github.com/NVIDIA/nccl")
             (commit (string-append "v" version))))
       (sha256
        (base32 "0s4plrdik6xslkhvlwnqblimbrjzrfsdpxw7dl37pl655xqlnwyn"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:make-flags
      #~(list (string-append "CUDA_HOME="
                             #$(this-package-input "cuda-toolkit")))
      ;; No tests in source.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          ;; No configure script.
          (delete 'configure)
          (add-before 'install 'set-prefix
            (lambda _
              (setenv "PREFIX"
                      #$output))))))
    (native-inputs (list python which))
    (inputs (list cuda-toolkit))
    (propagated-inputs (list nvidia-driver))
    (home-page "https://developer.nvidia.com/nccl")
    (synopsis
     "Optimized primitives for collective multi-GPU communication between
NVIDIA GPUs")
    (description
     "NCCL (pronounced \"Nickel\") is a stand-alone library of standard
communication routines for NVIDIA GPUs, implementing all-reduce, all-gather,
reduce, broadcast, reduce-scatter, as well as any send/receive based
communication pattern.  It has been optimized to achieve high bandwidth on
platforms using PCIe, NVLink, NVswitch, as well as networking using InfiniBand
Verbs or TCP/IP sockets.  NCCL supports an arbitrary number of GPUs installed
in a single node or across multiple nodes, and can be used in either single-
or multi-process (e.g., MPI) applications.")
    (license license-gnu:bsd-3)))

(define-public cutensor
  (package
    (name "cutensor")
    (version "2.4.1.4")
    (home-page "https://developer.nvidia.com/cutensor")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://developer.download.nvidia.com/compute/cutensor/redist/"
             "libcutensor/linux-x86_64/libcutensor-linux-x86_64-"
             version "_cuda13-archive.tar.xz"))
       (sha256
        (base32 "1zii7z1xjmjgkl7ylpwp3jkf8m0wmgr8gdb76qi66rkv7fd0myr1"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:substitutable? #t
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan ''(("include" "include")
                        ("lib" "lib")
                        ("LICENSE" "LICENSE"))))
    (synopsis "Nvidia cuTENSOR library")
    (description "This package provides the proprietary cuTENSOR
library for NVIDIA GPUs.")
    (license (license:nonfree
              "https://docs.nvidia.com/cuda/cutensor/latest/license.html"))))

(define-public no-float128
  ;; FIXME: We cannot simply add it to 'propagated-inputs' of cuda-toolkit
  ;; because then it would come after glibc in CPLUS_INCLUDE_PATH.
  (package
    (name "no-float128")
    (version "0")
    (source
     #f)
    (build-system trivial-build-system)
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils))

          (let* ((header "/include/bits/floatn.h")
                 (target (string-append #$output
                                        (dirname header)))
                 (libc #$(this-package-input "libc")))
            (mkdir-p target)
            (install-file (string-append libc header) target)
            (substitute* (string-append target "/"
                                        (basename header))
              (("#([[:blank:]]*)define __HAVE_FLOAT128[[:blank:]]+1" _ space)
               (string-append "#" space "define __HAVE_FLOAT128 0")))))))
    (inputs `(("libc" ,glibc)))
    (home-page "https://hpc.guix.info")
    (synopsis "@file{<bits/floatn.h>} header that disables float128 support")
    (description
     "This package provides a @file{<bits/floatn.h>} header to override that
of glibc and disable float128 support.  This is required allow the use of
@command{nvcc} with CUDA 8.0 and glibc 2.26+.  Otherwise, @command{nvcc} fails
like this:

@example
/gnu/store/…-glibc-2.26.105-g0890d5379c/include/bits/floatn.h(61): error: invalid argument to attribute \"__mode__\"

/gnu/store/…-glibc-2.26.105-g0890d5379c/include/bits/floatn.h(73): error: identifier \"__float128\" is undefined
@end example

See also
@url{https://devtalk.nvidia.com/default/topic/1023776/cuda-programming-and-performance/-request-add-nvcc-compatibility-with-glibc-2-26/1}.")
    (license license-gnu:gpl3+)))

(define-public cusparselt
  (package
    (name "cusparselt")
    (version "0.8.1.1")
    (home-page "https://docs.nvidia.com/cuda/cusparselt/")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://developer.download.nvidia.com/compute/cusparselt/redist/"
             "libcusparse_lt/linux-x86_64/libcusparse_lt-linux-x86_64-"
             version "_cuda13-archive.tar.xz"))
       (sha256
        (base32 "16mqbl8i6kixpa325arllsxpfpl2rn07m1aq3w0jg6hrpig3xpc2"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:substitutable? #t
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan ''(("include" "include")
                        ("lib" "lib")
                        ("LICENSE" "LICENSE"))))
    (synopsis
     "A High-Performance CUDA Library for Sparse Matrix-Matrix Multiplication")
    (description
     "NVIDIA cuSPARSELt is a high-performance CUDA library dedicated to
general matrix-matrix operations in which at least one operand is a sparse
matrix.  The cuSPARSELt APIs allow flexibility in the algorithm/operation
selection, epilogue, and matrix characteristics, including memory layout,
alignment, and data types.")
    (license (license:nonfree
              "https://docs.nvidia.com/cuda/cusparselt/license.html"))))

(define-public cudss
  (package
    (name "cudss")
    (version "0.7.1.4")
    (home-page "https://docs.nvidia.com/cuda/cudss/")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://developer.download.nvidia.com/compute/cudss/redist/libcudss/"
             "linux-x86_64/libcudss-linux-x86_64-"
             version "_cuda13-archive.tar.xz"))
       (sha256
        (base32 "0iv34lbp7b5wwsisvqqnrvc0n1xncdx9bcmay88fqh5dgyz4xcw4"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:substitutable? #t
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan ''(("include" "include")
                        ("lib" "lib")
                        ("LICENSE" "LICENSE"))))
    (synopsis "A high-performance CUDA Library for Direct Sparse Solvers")
    (description
     "NVIDIA cuDSS (Preview) is a library of GPU-accelerated linear solvers
with sparse matrices.  It provides algorithms for solving linear systems of
the following type: AX = B with a sparse matrix A, right-hand side B, and
unknown solution X (could be a matrix or a vector).  The cuDSS functionality
allows flexibility in matrix properties and solver configuration, as well as
execution parameters like CUDA streams.")
    (license (license:nonfree
              "https://docs.nvidia.com/cuda/cudss/license.html"))))

(define-public nvidia-modprobe-580
  (package
    (name "nvidia-modprobe")
    (version "580.178.04")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/nvidia-modprobe")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "08h8r5w0z9y854yp8k0c75rnigjh78wi8xk4jfibj3hhq08m6dyv"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-before 'build 'set-correct-cflags
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (setenv "CFLAGS" "-fPIC")
              (display "setting CFLAGS\n")
              (substitute* "modprobe-utils/nvidia-modprobe-utils.c"
                (("^static int nvidia_cap_get_device_file_attrs")
                 "int nvidia_cap_get_device_file_attrs"))))
          (add-after 'build 'build-static-link-libraries
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (invoke "ar" "rcs"
                      "_out/Linux_x86_64/libnvidia-modprobe-utils.a"
                      "_out/Linux_x86_64/nvidia-modprobe-utils.o"
                      "_out/Linux_x86_64/pci-sysfs.o")
              (copy-recursively "_out/Linux_x86_64/"
                                (string-append (assoc-ref %outputs "out")
                                               "/lib"))))
          (delete 'check)
          (add-after 'patch-source-shebangs 'replace-prefix
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (setenv "CC" "gcc")
              (setenv "PREFIX"
                      (assoc-ref %outputs "out"))
              (copy-recursively "modprobe-utils/"
                                (string-append (assoc-ref %outputs "out")
                                               "/include"))
              ;; Must return true for success.
              #t)))
      #:tests? #f))
    (native-inputs (list gcc-toolchain m4))
    (synopsis
     "Load the NVIDIA kernel module and create NVIDIA character device files")
    (description
     "Load the NVIDIA kernel module and create NVIDIA character device files.")
    (home-page "https://github.com/NVIDIA/nvidia-modprobe")
    (license license-gnu:gpl2)))

(define-public nvidia-modprobe-595
  (package
    (inherit nvidia-modprobe-580)
    (name "nvidia-modprobe")
    (version "595.112.07")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/nvidia-modprobe")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1r54fkh8r1my75v6flxnx0zfi919r17ygzi84pvcnmma8v3ccjf3"))))))

(define-public nvidia-modprobe-new-feature
  (package
    (inherit nvidia-modprobe-595)
    (name "nvidia-modprobe-new-feature")
    (version "615.78.08")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/nvidia-modprobe")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bp0j7xi15nizpnirzqxr7k09d8zs9nm9ww78g4mss4fcyh2h1v4"))))))

(define-public nvidia-modprobe-beta
  (package
    (inherit nvidia-modprobe-580)
    (name "nvidia-modprobe-beta")
    (version "595.45.04")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/nvidia-modprobe")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0s1p89js7f65pzss7fqglddz052lq357xjxyqwpca9kmljxr4dqc"))))))

(define-public nvidia-modprobe nvidia-modprobe-580)

(define-public nvtx
  (package
    (name "nvtx")
    (version "3.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/NVIDIA/NVTX")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06rg63i21d9zybjz0nf2nlxmkr335v0ldyiz2w6xk77nhw4bq5sf"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("c/include" "include")
          ("LICENSE.txt" "share/doc/nvtx/LICENSE.txt"))))
    (home-page "https://github.com/NVIDIA/NVTX")
    (synopsis "NVIDIA Tools Extension Library")
    (description
     "NVTX (NVIDIA Tools Extension) is a C-based API for annotating events,
code ranges, and resources in applications.  These annotations are used by
developer tools from NVIDIA and third parties to visualize the execution of
applications.  NVTX provides a platform-independent API that can be used to
instrument CPU and GPU code.  It is particularly useful for profiling and
debugging CUDA applications with tools like NVIDIA Nsight Systems and NVIDIA
Nsight Compute.")
    (license license-gnu:asl2.0)))

;;;
;;; Isaac Sim: Main Application (Standalone)
;;;

(define-public isaac-sim
  (package
    (name "isaac-sim")
    (version "5.0.0")
    (supported-systems '("x86_64-linux"))
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.isaacsim.omniverse.nvidia.com/"
                           "isaac-sim-standalone-" version "-linux-x86_64.zip"))
       (sha256
        (base32 "17x8plwv2jm209zpimnxvxby5wim50f319fcphjz6wbf7d8wmr9x"))))
    (build-system gnu-build-system)
    (native-inputs (list unzip which bash-minimal patchelf-0.16))
    (inputs (list nvda nvidia-driver egl-gbm egl-x11))
    (arguments
     (list
      #:modules '((guix build utils)
                  (guix build gnu-build-system)
                  (ice-9 ftw))
      #:tests? #f
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (invoke "unzip" "-q" source)))
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (replace 'install
            (lambda* (#:key outputs inputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (root (string-append out "/opt/isaac-sim"))
                     (bin (string-append out "/bin"))
                     (nvda (assoc-ref inputs "nvda"))
                     (nvda-lib (string-append nvda "/lib"))
                     (nvda-share (string-append nvda "/share")))
                ;; Define wrappers first (definitions must be at top of body).
                (define (write-wrapper target script)
                  (call-with-output-file target
                    (lambda (port)
                      (display (string-append "#!"
                                #$(file-append bash-minimal "/bin/bash")
                                "\n"
                                "set -euo pipefail\n"
                                "export PATH=\""
                                #$(file-append nvidia-driver "/bin")
                                ":$PATH\"\n"
                                "export __EGL_EXTERNAL_PLATFORM_CONFIG_DIRS=\""
                                nvda-share
                                "/egl/egl_external_platform.d\"\n"
                                "export __EGL_VENDOR_LIBRARY_DIRS=\""
                                nvda-share
                                "/glvnd/egl_vendor.d\"\n"
                                "export GBM_BACKENDS_PATH=\""
                                nvda-lib
                                "/gbm\"\n"
                                "export LIBVA_DRIVERS_PATH=\""
                                nvda-lib
                                "/dri\"\n"
                                "export VDPAU_DRIVER_PATH=\""
                                nvda-lib
                                "/vdpau\"\n"
                                "export XDG_DATA_DIRS=\""
                                nvda-share
                                ":${XDG_DATA_DIRS:-}\"\n"
                                "export LD_LIBRARY_PATH=\""
                                root
                                "/kit/lib:"
                                root
                                "/kit/lib64:"
                                nvda-lib
                                ":${LD_LIBRARY_PATH:-}\"\n"
                                "cd \""
                                root
                                "\"\n"
                                "exec ./"
                                script
                                " \"$@\"\n") port)))
                  (chmod target #o755))

                (mkdir-p root)
                (mkdir-p bin)
                (copy-recursively "." root)
                ;; Ensure scripts are executable
                (for-each (lambda (name)
                            (let ((p (string-append root "/" name)))
                              (when (file-exists? p)
                                (make-file-writable p)
                                (chmod p #o755))))
                          '("isaac-sim.sh" "isaac-sim.selector.sh"
                            "isaac-sim.streaming.sh"))

                (write-wrapper (string-append bin "/isaac-sim") "isaac-sim.sh")
                (write-wrapper (string-append bin "/isaac-sim.selector")
                               "isaac-sim.selector.sh")
                (write-wrapper (string-append bin "/isaac-sim.streaming")
                               "isaac-sim.streaming.sh"))))
          (add-after 'install 'patch-elf
            (lambda* (#:key outputs inputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (root (string-append out "/opt/isaac-sim"))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (nvda (assoc-ref inputs "nvda"))
                     (nvda-lib (string-append nvda "/lib"))
                     (rpath (string-join (list (dirname ld.so)
                                               (string-append root "/kit/lib")
                                               (string-append root
                                                              "/kit/lib64")
                                               nvda-lib) ":")))
                (define (patch file)
                  (when (elf-file? file)
                    (format #t "Patching ~a ..." file)
                    (make-file-writable file)
                    ;; Set interpreter only for dynamically linked executables.
                    (when (and (not (string-contains file ".so"))
                               (zero? (system* "patchelf"
                                               "--print-interpreter" file)))
                      (invoke "patchelf" "--set-interpreter" ld.so file))
                    ;; Set RPATH only when patchelf can query RPATH (dynamic binaries).
                    (when (zero? (system* "patchelf" "--print-rpath" file))
                      (invoke "patchelf" "--set-rpath" rpath file))
                    (display " done\n")))
                (for-each patch
                          (find-files root))))))))
    (home-page "https://developer.nvidia.com/isaac-sim")
    (synopsis "NVIDIA Isaac Sim (Standalone Workstation Build)")
    (description
     "NVIDIA Isaac Sim provides a robotics simulation and synthetic data
generation environment built on Omniverse Kit.  This package installs the
standalone workstation build and provides launch wrappers that integrate with
the NVIDIA driver stack packaged in this channel (nvda).")
    (license (license:nonfree "https://developer.nvidia.com/omniverse/eula"))))

;;;
;;; Isaac Sim: WebRTC Streaming Client (AppImage)
;;;

(define-public isaac-sim-webrtc-client
  (package
    (name "isaac-sim-webrtc-client")
    (version "1.1.4")
    (supported-systems '("x86_64-linux"))
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.isaacsim.omniverse.nvidia.com/"
                           "isaacsim-webrtc-streaming-client-" version
                           "-linux-x64.AppImage"))
       (sha256
        (base32 "0hdbf233f956afykw47gma3gjcqhkb4sw3xc40as8z1fyqjy0vx5"))))
    (build-system gnu-build-system)
    (native-inputs (list bash-minimal patchelf-0.16))
    (inputs `(("zlib" ,zlib)
              ("gcc:lib" ,gcc "lib")))
    (arguments
     (list
      #:modules '((guix build utils)
                  (guix build gnu-build-system))
      #:tests? #f
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (copy-file source "client.AppImage")))
          (delete 'configure)
          (replace 'build
            (lambda* (#:key inputs #:allow-other-keys)
              (let* ((ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (zlib (assoc-ref inputs "zlib"))
                     (gcc-lib (assoc-ref inputs "gcc:lib"))
                     (ldpath (string-join (list (string-append zlib "/lib")
                                                (string-append gcc-lib "/lib"))
                                          ":")))
                (chmod "client.AppImage" #o755)
                (invoke "patchelf" "--set-interpreter" ld.so "client.AppImage")
                (setenv "LD_LIBRARY_PATH" ldpath)
                (invoke "./client.AppImage" "--appimage-extract"))))
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (opt (string-append out "/opt/isaac-sim-webrtc-client"))
                     (bin (string-append out "/bin")))
                (mkdir-p opt)
                (mkdir-p bin)
                (copy-recursively "squashfs-root" opt)
                (call-with-output-file (string-append bin
                                        "/isaac-sim-webrtc-client")
                  (lambda (port)
                    (display (string-append "#!"
                                            #$(file-append bash-minimal
                                                           "/bin/bash")
                                            "\n"
                                            "set -euo pipefail\n"
                                            "cd \""
                                            opt
                                            "\"\n"
                                            "exec ./AppRun \"$@\"\n") port)))
                (chmod (string-append bin "/isaac-sim-webrtc-client") #o755))))
          (add-after 'install 'patch-elf
            (lambda* (#:key outputs inputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (root (string-append out "/opt/isaac-sim-webrtc-client"))
                     (ld.so (search-input-file inputs
                                               #$(glibc-dynamic-linker)))
                     (rpath (string-join '("$ORIGIN" "$ORIGIN/lib"
                                           "$ORIGIN/lib64"
                                           "$ORIGIN/../lib"
                                           "$ORIGIN/../lib64"
                                           "$ORIGIN/usr/lib"
                                           "$ORIGIN/usr/lib64"
                                           "$ORIGIN/../usr/lib"
                                           "$ORIGIN/../usr/lib64") ":")))
                (define (patch file)
                  (when (elf-file? file)
                    (format #t "Patching ~a ..." file)
                    (unless (string-contains file ".so")
                      (invoke "patchelf" "--set-interpreter" ld.so file))
                    (invoke "patchelf" "--set-rpath" rpath file)
                    (display " done\n")))
                (for-each patch
                          (find-files root))))))))
    (home-page "https://developer.nvidia.com/isaac-sim")
    (synopsis "NVIDIA Isaac Sim WebRTC Streaming Client")
    (description
     "A desktop client to view Isaac Sim remotely over WebRTC without
requiring local high-end GPU resources.  This package extracts the AppImage at
build time and provides a wrapper executable.")
    (license (license:nonfree "https://developer.nvidia.com/omniverse/eula"))))

;;;
;;; Isaac Sim: Compatibility Checker
;;;

(define-public isaac-sim-compat-checker
  (package
    (name "isaac-sim-compat-checker")
    (version "5.0.0")
    (supported-systems '("x86_64-linux"))
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.isaacsim.omniverse.nvidia.com/"
                           "isaac-sim-comp-check-" version "-linux-x86_64.zip"))
       (sha256
        (base32 "1w7v7d9yhv93n2l3lfqbhfrjdyzaxfz2vrfjpqysxz28lvw61l8s"))))
    (build-system gnu-build-system)
    (native-inputs (list unzip which bash-minimal))
    (inputs (list nvidia-driver))
    (arguments
     (list
      #:modules '((guix build utils)
                  (guix build gnu-build-system)
                  (ice-9 ftw))
      #:tests? #f
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (invoke "unzip" "-q" source)))
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (opt (string-append out "/opt/isaac-sim-compat-checker")))
                (mkdir-p opt)
                (copy-recursively "." opt)
                (let* ((script (car (or (find-files opt
                                         "omni\\.isaac\\.sim\\.compatibility_check\\.sh$")
                                        '()))))
                  (when script
                    (make-file-writable script)
                    (chmod script #o755)
                    (let* ((bin (string-append out "/bin"))
                           (sdir (dirname script))
                           (sbase (basename script)))
                      (mkdir-p bin)
                      (call-with-output-file (string-append bin
                                              "/isaac-sim-compat-check")
                        (lambda (port)
                          (display (string-append "#!"
                                                  #$(file-append bash-minimal
                                                                 "/bin/bash")
                                                  "\n"
                                                  "set -euo pipefail\n"
                                                  "export PATH=\""
                                                  #$(file-append nvidia-driver
                                                     "/bin")
                                                  ":$PATH\"\n"
                                                  "cd \""
                                                  sdir
                                                  "\"\n"
                                                  "exec ./"
                                                  sbase
                                                  " \"$@\"\n") port)))
                      (chmod (string-append bin "/isaac-sim-compat-check")
                             #o755))))))))))
    (home-page "https://developer.nvidia.com/isaac-sim")
    (synopsis "NVIDIA Isaac Sim Compatibility Checker")
    (description
     "Lightweight tool to validate system requirements for running NVIDIA Isaac
Sim, including GPU/driver, CPU, RAM, storage, OS and a minimal Kit test.")
    (license (license:nonfree "https://developer.nvidia.com/omniverse/eula"))))

;;;
;;; Isaac Sim: Asset Packs
;;;

(define-public isaac-sim-assets-robots-sensors
  (package
    (name "isaac-sim-assets-robots-sensors")
    (version "5.0.0")
    (supported-systems '("x86_64-linux"))
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.isaacsim.omniverse.nvidia.com/"
                           "isaac-sim-assets-robots_and_sensors-" version
                           ".zip"))
       (sha256
        (base32 "0ah0dld58zkpawnilsgjgqblym60d02nf3vc19xa2nzmd4d1xrpl"))))
    (build-system gnu-build-system)
    (native-inputs (list unzip))
    (arguments
     (list
      #:tests? #f
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (invoke "unzip" "-q" source)))
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (dest (string-append out
                            "/share/isaac-sim/assets/robots_and_sensors")))
                (mkdir-p dest)
                (copy-recursively "." dest)))))))
    (home-page "https://developer.nvidia.com/isaac-sim")
    (synopsis "Isaac Sim asset pack: Robots and Sensors")
    (description "Robots and Sensors asset pack for NVIDIA Isaac Sim.")
    (license (license:nonfree "https://developer.nvidia.com/omniverse/eula"))))

(define-public isaac-sim-assets-materials-props
  (package
    (name "isaac-sim-assets-materials-props")
    (version "5.0.0")
    (supported-systems '("x86_64-linux"))
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.isaacsim.omniverse.nvidia.com/"
                           "isaac-sim-assets-materials_and_props-" version
                           ".zip"))
       (sha256
        (base32 "0qrq598cdiv5adqsq0pmcj4r04z6miwa2hpgy3k52vxcc9ffxzwn"))))
    (build-system gnu-build-system)
    (native-inputs (list unzip))
    (arguments
     (list
      #:tests? #f
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (invoke "unzip" "-q" source)))
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (dest (string-append out
                            "/share/isaac-sim/assets/materials_and_props")))
                (mkdir-p dest)
                (copy-recursively "." dest)))))))
    (home-page "https://developer.nvidia.com/isaac-sim")
    (synopsis "Isaac Sim asset pack: Materials and Props")
    (description "Materials and Props asset pack for NVIDIA Isaac Sim.")
    (license (license:nonfree "https://developer.nvidia.com/omniverse/eula"))))

(define-public isaac-sim-assets-environments
  (package
    (name "isaac-sim-assets-environments")
    (version "5.0.0")
    (supported-systems '("x86_64-linux"))
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.isaacsim.omniverse.nvidia.com/"
                           "isaac-sim-assets-environments-" version ".zip"))
       (sha256
        (base32 "0mwn9bawkri0rvm6w4nkbpnzzagzb3b7q1dssfhza8yk7rrcp40p"))))
    (build-system gnu-build-system)
    (native-inputs (list unzip))
    (arguments
     (list
      #:tests? #f
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (invoke "unzip" "-q" source)))
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (dest (string-append out
                            "/share/isaac-sim/assets/environments")))
                (mkdir-p dest)
                (copy-recursively "." dest)))))))
    (home-page "https://developer.nvidia.com/isaac-sim")
    (synopsis "Isaac Sim asset pack: Environments")
    (description "Environments asset pack for NVIDIA Isaac Sim.")
    (license (license:nonfree "https://developer.nvidia.com/omniverse/eula"))))
