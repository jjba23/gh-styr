;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; A package definition for the working tree.  Build or enter it with:
;;
;;   guix shell -f guix.scm -- gh-styr --help
;;
;; The version is stated once, in `src/gh-styr/version.scm', and read from
;; there: a package definition is code, so it reads the number rather than
;; keep a second copy that a release would have to remember to rewrite.
;;
;; The GTK 4 interface is built out of g-golf and the GTK typelibs, so the
;; package carries both and the launcher names the typelibs it was built with:
;; a run of `gh-styr gui' finds Gtk even when the profile's environment is not
;; in effect.

(use-modules (ice-9 regex)
             (ice-9 textual-ports)
             (guix gexp)
             (guix git-download)
             (guix packages)
             (guix utils)
             (gnu packages fontutils)
             (gnu packages glib)
             (gnu packages gtk)
             (gnu packages guile)
             (gnu packages guile-xyz)
             (guix build-system guile)
             ((guix licenses)
              #:prefix license:))

(define %source-dir
  (dirname (current-filename)))

(define %gh-styr-version
  (let* ((text (call-with-input-file (string-append %source-dir
                                      "/src/gh-styr/version.scm")
                 get-string-all))
         (found (string-match
                 "\\(define gh-styr-version[[:space:]]+\"([0-9]+\\.[0-9]+\\.[0-9]+)\"\\)"
                 text)))
    (unless found
      (error "guix.scm: src/gh-styr/version.scm does not state a version"))
    (match:substring found 1)))

;; The packages whose `lib/girepository-1.0' holds a typelib Gtk needs: Gtk's
;; own Gdk and Gsk, and the libraries they name in turn.
(define %typelib-inputs
  '("gtk"
    "glib"
    "gdk-pixbuf"
    "pango"
    "graphene"
    "cairo"
    "harfbuzz"
    "freetype"
    "gobject-introspection"))

(define-public gh-styr
  (package
    (name "gh-styr")
    (version %gh-styr-version)
    (source
     (local-file %source-dir
                 #:recursive? #t
                 #:select? (git-predicate %source-dir)))
    (build-system guile-build-system)
    (arguments
     (list
      #:source-directory "src"
      #:phases
      #~(modify-phases %standard-phases
          ;; Compiling `(gh-styr gui)' imports the Gtk typelib, so the build
          ;; has to find it the same way a run does.
          (add-before 'build 'set-gi-typelib-path
            (lambda* (#:key inputs #:allow-other-keys)
              (setenv "GI_TYPELIB_PATH"
                      (string-join (map (lambda (name)
                                          (string-append
                                           (assoc-ref inputs name)
                                           "/lib/girepository-1.0"))
                                        '#$%typelib-inputs)
                                   ":"))))
          ;; guile-build-system has no `install' phase to add to: its
          ;; `build' phase is the one that puts the modules in the store.
          (add-after 'install-documentation 'install-launcher
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (string-append out "/share/guile/site/3.0"))
                     (bin (string-append out "/bin"))
                     (typelibs (string-join
                                (map (lambda (name)
                                       (string-append
                                        (assoc-ref inputs name)
                                        "/lib/girepository-1.0"))
                                     '#$%typelib-inputs)
                                ":"))
                     (data-dirs (string-join
                                 (map (lambda (name)
                                        (string-append
                                         (assoc-ref inputs name) "/share"))
                                      '("gtk" "glib" "gdk-pixbuf"))
                                 ":")))
                (mkdir-p bin)
                (call-with-output-file (string-append bin "/gh-styr")
                  (lambda (port)
                    ;; The launcher names the modules it was installed
                    ;; with and the libraries they need, so it answers
                    ;; outside a profile as well as inside one.
                    (format port
                     "#!/bin/sh~%
GI_TYPELIB_PATH=~a${GI_TYPELIB_PATH:+:$GI_TYPELIB_PATH}
XDG_DATA_DIRS=~a${XDG_DATA_DIRS:+:$XDG_DATA_DIRS}
GSETTINGS_SCHEMA_DIR=~a:~a
export GI_TYPELIB_PATH XDG_DATA_DIRS GSETTINGS_SCHEMA_DIR
exec ~a -C ~a/lib/guile/3.0/site-ccache ~a -c '(begin (use-modules (gh-styr cli)) (call (command-line) spec))' \"$@\"~%"
                     typelibs
                     data-dirs
                     (string-append (assoc-ref inputs "glib")
                                    "/share/glib-2.0/schemas")
                     (string-append (assoc-ref inputs "gtk")
                                    "/share/glib-2.0/schemas")
                     (string-append (assoc-ref inputs "guile") "/bin/guile")
                     out
                     (string-join (map (lambda (directory)
                                         (format #f
                                                 "-L ~a/share/guile/site/3.0"
                                                 directory))
                                       (list out
                                             (assoc-ref inputs "guile-json")
                                             (assoc-ref inputs "guile-config")
                                             (assoc-ref inputs "guile-g-golf")))
                                  " "))
                  #:encoding "UTF-8")
                (chmod (string-append bin "/gh-styr") #o755))))))))
    (inputs (list guile-3.0
                  gtk
                  glib
                  gdk-pixbuf
                  pango
                  graphene
                  cairo
                  harfbuzz
                  freetype
                  gobject-introspection))
    (propagated-inputs (list guile-config guile-json-4 guile-g-golf))
    (synopsis
     "Declarative GitHub repository configuration in GNU Guile Scheme")
    (description
     "gh-styr reads a Scheme file that says what each of your GitHub
repositories should look like -- its description, its topics, the merge
buttons it offers, the features it switches on and the security analysis it
runs -- compares that with what the forge actually holds, and applies the
difference through the GitHub CLI.  It also opens the same comparison as a
GTK 4 window built entirely from Guile Scheme.")
    (home-page "https://github.com/jjba23/gh-styr")
    (license license:expat)))

gh-styr
