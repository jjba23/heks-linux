;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Renders @file{mimeapps.list}: which program opens a page, a file, a picture
;; and a video.
;;
;; The file is the XDG association database, and @file{~/.config/mimeapps.list}
;; is the copy that wins.  The lookup order is the association spec's -
;; @file{$XDG_CONFIG_HOME/mimeapps.list}, then the desktop's own
;; @file{mimeapps.list}, then @file{/etc/xdg/mimeapps.list}, then the
;; @code{MimeType} lines of the desktop entries themselves - so a file written
;; here overrides whatever a distribution, an application or a previous session
;; left in a lower place, and nothing has to be un-installed to correct it.  It
;; is also the file @command{xdg-mime default} writes: the format is the same
;; one, and a person who prefers their own answer can still give it with
;; @command{xdg-mime}, one line at a time.
;;
;; Two rules decide what is in it, and both are about the programs this desktop
;; actually installs.
;;
;;   - *A handler names a program that is on the machine.*  An association is a
;;     promise: @command{xdg-open} hands the file to the program and reports
;;     nothing when the program is not there, so a default that names an
;;     uninstalled application turns a double click into a silence.  Every
;;     desktop id below belongs to a package in the lists this tree installs -
;;     @code{chromium.desktop}, @code{org.gnome.Nautilus.desktop},
;;     @code{gimp.desktop}, @code{mpv.desktop} and the GNOME parts the
;;     application list names - and the spec holds them against the package
;;     lists so a list that drops an application drops its association with it.
;;   - *A default is one program, and the alternatives are not this file's job.*
;;     @code{[Default Applications]} answers the double click.  The "Open With"
;;     list is built by the desktop from every entry's own @code{MimeType} line,
;;     which is where Chromium, Nautilus, GIMP, mpv, Papers, eog, File Roller,
;;     Text Editor, Calendar and the font viewer already say what they open, so
;;     @code{[Added Associations]} here would be a second copy of an answer the
;;     programs give themselves - and one that would have to spell Firefox's
;;     desktop file differently per target, since Void's package ships
;;     @code{firefox.desktop} and Debian's @code{firefox-esr.desktop}.
;;
;; The GNOME parts are the handlers for everything a workstation opens by name:
;; a PDF, a DjVu or a comic book is Papers'; a picture is the image viewer's,
;; with GIMP keeping its own @code{.xcf}; an archive is File Roller's, which
;; lists the formats a file manager only extracts; a text file is Text Editor's,
;; an invitation is Calendar's, and a font is the font viewer's.  The desktop ids
;; are the ones Void's packages and Debian 13's both ship, so one file answers
;; both targets.
;;
;; @code{[Removed Associations]} is written empty on purpose.  It exists to drop
;; an association inherited from a lower place, and there is nothing this
;; desktop installs that it wants hidden.

;;; Code:

(define-module (heks-linux mime)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux prelude)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (mime-default-applications
            mime-added-associations
            mime-removed-associations
            mimeapps-config-dir
            mimeapps-config-filename
            mimeapps-conf
            install-mime-config))

(define s
  (scriba-auto-logger))

;; XDG_CONFIG_HOME wins when it is set and not empty, the way the rest of the
;; tree resolves config directories.
(define %config-dir
  (let ((xdg (getenv "XDG_CONFIG_HOME")))
    (if (and xdg (not (string-null? xdg)))
      xdg
      (format #f "~a/.config"
              (or (getenv "HOME") "/tmp")))))

;; ====== What opens what ======
;;
;; Each section is an association list of @code{(MIME-TYPE ID ...)}: one
;; address, and the desktop ids that answer it in the order this file lists
;; them.  A value is written as a semicolon-separated list with a trailing
;; semicolon, which is what @command{xdg-mime} and GLib read.

;; The address and the double click: the browser the keys open, the file
;; manager the desktop's own key opens, the GNOME parts the application list
;; installs, and the media player that plays every format the session does.
;;
;; A document is Papers' - it is the viewer both targets package, and every
;; variant the file lists is one its own desktop entry claims.  An archive is
;; File Roller's: it opens the compressed formats a double click is aimed at,
;; while the file manager stays the answer for the directory they are in.  A
;; picture is the image viewer's, and GIMP keeps the one type it alone owns, its
;; own @code{.xcf}.  @code{text/plain} is Text Editor's now that the application
;; list installs an editor with a desktop file.
(define mime-default-applications
  (make-parameter
   (list (cons "x-scheme-handler/http" '("chromium.desktop"))
         (cons "x-scheme-handler/https" '("chromium.desktop"))
         (cons "text/html" '("chromium.desktop"))
         (cons "application/xhtml+xml" '("chromium.desktop"))
         (cons "application/pdf" '("org.gnome.Papers.desktop"))
         (cons "application/x-bzpdf" '("org.gnome.Papers.desktop"))
         (cons "application/x-gzpdf" '("org.gnome.Papers.desktop"))
         (cons "application/x-xzpdf" '("org.gnome.Papers.desktop"))
         (cons "image/vnd.djvu" '("org.gnome.Papers.desktop"))
         (cons "image/vnd.djvu+multipage" '("org.gnome.Papers.desktop"))
         (cons "application/vnd.comicbook+zip" '("org.gnome.Papers.desktop"))
         (cons "application/vnd.comicbook-rar" '("org.gnome.Papers.desktop"))
         (cons "application/illustrator" '("org.gnome.Papers.desktop"))
         (cons "inode/directory" '("org.gnome.Nautilus.desktop"))
         (cons "application/zip" '("org.gnome.FileRoller.desktop"))
         (cons "application/x-7z-compressed" '("org.gnome.FileRoller.desktop"))
         (cons "application/x-tar" '("org.gnome.FileRoller.desktop"))
         (cons "application/gzip" '("org.gnome.FileRoller.desktop"))
         (cons "application/x-bzip2" '("org.gnome.FileRoller.desktop"))
         (cons "application/x-xz" '("org.gnome.FileRoller.desktop"))
         (cons "application/x-rar-compressed" '("org.gnome.FileRoller.desktop"))
         (cons "application/vnd.rar" '("org.gnome.FileRoller.desktop"))
         (cons "image/png" '("org.gnome.eog.desktop"))
         (cons "image/jpeg" '("org.gnome.eog.desktop"))
         (cons "image/gif" '("org.gnome.eog.desktop"))
         (cons "image/webp" '("org.gnome.eog.desktop"))
         (cons "image/svg+xml" '("org.gnome.eog.desktop"))
         (cons "image/tiff" '("org.gnome.eog.desktop"))
         (cons "image/avif" '("org.gnome.eog.desktop"))
         (cons "image/bmp" '("org.gnome.eog.desktop"))
         (cons "image/x-xcf" '("gimp.desktop"))
         (cons "text/plain" '("org.gnome.TextEditor.desktop"))
         (cons "application/x-zerosize" '("org.gnome.TextEditor.desktop"))
         (cons "text/calendar" '("org.gnome.Calendar.desktop"))
         (cons "font/ttf" '("org.gnome.font-viewer.desktop"))
         (cons "font/otf" '("org.gnome.font-viewer.desktop"))
         (cons "font/woff" '("org.gnome.font-viewer.desktop"))
         (cons "application/x-font-ttf" '("org.gnome.font-viewer.desktop"))
         (cons "application/x-font-otf" '("org.gnome.font-viewer.desktop"))
         (cons "audio/mpeg" '("mpv.desktop"))
         (cons "audio/ogg" '("mpv.desktop"))
         (cons "audio/flac" '("mpv.desktop"))
         (cons "audio/wav" '("mpv.desktop"))
         (cons "audio/mp4" '("mpv.desktop"))
         (cons "audio/opus" '("mpv.desktop"))
         (cons "audio/webm" '("mpv.desktop"))
         (cons "video/mp4" '("mpv.desktop"))
         (cons "video/webm" '("mpv.desktop"))
         (cons "video/x-matroska" '("mpv.desktop"))
         (cons "video/quicktime" '("mpv.desktop"))
         (cons "video/x-msvideo" '("mpv.desktop"))
         (cons "video/mpeg" '("mpv.desktop"))
         (cons "video/ogg" '("mpv.desktop")))))

;; A second handler for a type.  Empty, and that is not an omission: the
;; "Open With" list is built from the applications' own @code{MimeType} lines, so
;; a row here is only for a program that does not declare the type itself.  The
;; one candidate - Firefox, the second browser - declares the web itself and is
;; spelled differently on the two targets (@code{firefox.desktop} on Void,
;; @code{firefox-esr.desktop} on Debian), which is exactly the drift one file
;; rendered for both should not carry.
(define mime-added-associations
  (make-parameter '()))

;; Inherited associations to drop.  Empty, and written empty: see the
;; commentary.
(define mime-removed-associations
  (make-parameter '()))

;; ====== Where it goes ======

;; The XDG config directory, which is what makes this file the one that wins.
(define mimeapps-config-dir
  (make-parameter %config-dir))

;; The database's own name; nothing but @command{xdg-open} and GLib read it.
(define mimeapps-config-filename
  (make-parameter "mimeapps.list"))

;; ====== Rendering ======

(define (mimeapps-section title entries)
  "Return the @var{title} section of the file, with its @var{entries}.

The entries are sorted by MIME type, so the file is the same document whatever
order the parameter was written in and a diff names the one association that
changed.  A value is a semicolon-separated list with a trailing semicolon, the
form @command{xdg-mime} writes and GLib reads."
  (let ((sorted (sort (map (lambda (entry)
                             (cons (car entry) (cdr entry)))
                           entries)
                      (lambda (a b)
                        (string<? (car a) (car b))))))
    (string-append (format #f "[~a]\n" title)
                   (mk-kv-conf-lines
                    (map (lambda (entry)
                           (cons (car entry)
                                 (string-join (cdr entry) ";" 'suffix)))
                         sorted)))))

(define (mimeapps-conf)
  "Return @file{mimeapps.list} as a string.

The three sections are always present, in the association specification's order,
so a section that is empty is a section somebody chose to leave empty rather
than one a renderer omitted."
  (string-append
   "# ====== Heks-Linux file type associations ======\n"
   "#\n"
   "# auto-generated file, DO NOT EDIT!\n"
   "# Source of truth: src/heks-linux/mime.scm\n"
   "# Rendered by: maak install-mime\n"
   "#\n"
   "# An entry here wins over the application's own MimeType and over\n"
   "# /etc/xdg/mimeapps.list: this is the highest place the association spec\n"
   "# reads, and `xdg-mime query default VIDEO/MP4' is how to read it back.\n"
   "\n"
   (mimeapps-section "Default Applications" (mime-default-applications))
   "\n"
   (mimeapps-section "Added Associations" (mime-added-associations))
   "\n"
   (mimeapps-section "Removed Associations" (mime-removed-associations))))

;; ====== Installation ======

(define (install-mime-config)
  "Write @file{mimeapps.list} to @code{mimeapps-config-dir}.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/mime-settings.scm} first, so a machine whose
editor owns a desktop file sets @code{text/plain} there instead of in the tree."
  (log-info s "Installing file type associations")
  (load-local-overrides '(heks-linux mime) 'mime-settings)
  (install-config-file! #:name (mimeapps-config-filename)
                        #:dir (mimeapps-config-dir)
                        #:contents (mimeapps-conf))
  (log-success s "Installed file type associations"))
