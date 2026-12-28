;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Ayan Das <bvits@riseup.net>

(define-module (myguix packages gnome)
  #:use-module (guix memoization)
  #:use-module (guix packages)
  #:use-module (gnu packages gnome)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (myguix packages)
  #:export (gnome-session-shepherd/inhibitors graft-gnome-session-shepherd))

(define gnome-session-shepherd/inhibitors
  ;; Hidden, as it shares its name and version with the package it replaces,
  ;; which it must for grafting.
  (hidden-package (package
                    (inherit gnome-session-shepherd)
                    (source
                     (origin
                       (inherit (package-source gnome-session-shepherd))
                       (patches (myguix-patches
                                 "gnome-session-shepherd-inhibitors.patch")))))))

(define graft-gnome-session-shepherd
  (letrec* ((grafted (package
                       (inherit gnome-session-shepherd)
                       (replacement gnome-session-shepherd/inhibitors)))
            (depends?
             ;; Whether P is gnome-session-shepherd or needs it at run time.
             (mlambdaq (p)
                       (or (eq? p gnome-session-shepherd)
                           (any (match-lambda
                                  ((_ (? package? input) . _) (depends? input))
                                  (_ #f))
                                (append (package-inputs p)
                                        (package-propagated-inputs p))))))
            (rewrite
             ;; Copy only the packages that lead to gnome-session-shepherd and
             ;; return the others as is, so their derivations stay memoized.
             (package-mapping (lambda (p)
                                (if (eq? p gnome-session-shepherd) grafted p))
                              (lambda (p)
                                (or (eq? p gnome-session-shepherd)
                                    (not (depends? p))))
                              #:deep? #f)))
    (lambda (obj)
      "Graft gnome-session-shepherd/inhibitors in place of
gnome-session-shepherd into OBJ if it is a package, for use as the
'transformation' field of an operating system.  Grafting spares rebuilding
GDM, GNOME Settings and the rest of the packages that propagate it."
      (if (package? obj)
          (rewrite obj) obj))))
