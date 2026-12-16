;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux mime).
;;
;; The file this module renders is a promise: a double click on a picture is
;; answered by gimp, and it says nothing when gimp is not installed.  So the
;; tests ask two things - that the document is the format the association spec
;; reads, and that every program it names is one of the packages this tree
;; installs on both targets.  The second question is the one that would have
;; caught a handler left behind by a package that was dropped.

;;; Code:

(define-module (veritas unit mime-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux mime)
  #:use-module (heks-linux packages xbps)
  #:use-module (heks-linux packages apt)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} is part of @var{haystack}."
  (and (string-contains haystack needle) #t))

;; The program behind each desktop id this file can name.  A desktop id is not
;; the program - `org.gnome.Nautilus.desktop' launches `nautilus' - so the two
;; are written down rather than derived, and the test below holds the program
;; against both package lists.
(define handler-programs
  '(("chromium.desktop" . "chromium")
    ("org.gnome.Nautilus.desktop" . "nautilus")
    ("gimp.desktop" . "gimp")
    ("mpv.desktop" . "mpv")
    ("org.gnome.Papers.desktop" . "papers")
    ("org.gnome.eog.desktop" . "eog")
    ("org.gnome.FileRoller.desktop" . "file-roller")
    ("org.gnome.TextEditor.desktop" . "gnome-text-editor")
    ("org.gnome.Calendar.desktop" . "gnome-calendar")
    ("org.gnome.font-viewer.desktop" . "gnome-font-viewer")))

(define (void-names)
  "Return the names the Void lists install, the applications included."
  (map xbps-package-name (append (heks-linux-xbps) (heks-linux-apps-xbps))))

(define (apt-names)
  "Return the names the Debian lists install, the applications included."
  (map apt-package-name (append (heks-linux-apt) (heks-linux-apps-apt))))

(define (section title)
  "Return @var{title}'s section of the rendered file, without the header."
  (let* ((document (mimeapps-conf))
         (start (string-contains document (string-append "[" title "]")))
         (rest (and start (substring document start (string-length document))))
         (end (and rest (string-contains rest "\n["))))
    (if end (substring rest 0 end) rest)))

(define (section-entries title)
  "Return @var{title}'s entries as @code{(MIME . VALUE)} pairs."
  (filter-map (lambda (line)
                (let ((equals (string-index line #\=)))
                  (and equals (not (string-prefix? "#" line))
                    (cons (substring line 0 equals)
                          (substring line (1+ equals) (string-length line))))))
              (string-split (or (section title) "") #\newline)))

(define (values-of entries)
  "Return the desktop ids @var{entries} name, one per row."
  (map cdr entries))

(define (ids-in value)
  "Return the desktop ids in one @var{value}, which is a semicolon list."
  (remove string-null? (string-split value #\;)))

(define (desktop-id? value)
  "Return @code{#t} when @var{value} is a list of desktop file ids."
  (let ((ids (ids-in value)))
    (and (pair? ids)
      (every (lambda (id) (string-suffix? ".desktop" id)) ids))))

(define (document-suite)
  (suite "The Association Database"
    (test "Three Sections, In The Order The Specification Gives Them"
      (let ((document (mimeapps-conf)))
        (assert-true (contains? document "[Default Applications]")
          #:name "The default section is there")
        (assert-true (contains? document "[Added Associations]")
          #:name "So is the added section")
        (assert-true (contains? document "[Removed Associations]")
          #:name "And the removed one")
        (assert-true (< (string-contains document "[Default Applications]")
                        (string-contains document "[Added Associations]"))
          #:name "The defaults come before the alternatives")))))

(define (handlers-suite)
  (suite "What Opens What"
    (test "The Web Opens In The Browser The Keys Open"
      (let ((defaults (section-entries "Default Applications")))
        (for-each (lambda (type)
                    (assert-equal #:expect "chromium.desktop;"
                      #:got (assoc-ref defaults type)
                      #:name (string-append type " is Chromium's")))
                  '("x-scheme-handler/http" "x-scheme-handler/https"
                    "text/html" "application/xhtml+xml")))
      (assert-equal #:expect '()
        #:got (filter (lambda (entry) (string-contains (cdr entry) "zen"))
                      (section-entries "Default Applications"))
        #:name "And nothing in the file names the browser that was removed"))
    (test "A Directory, An Archive And A Page Go To The Programs That Read Them"
      (let ((defaults (section-entries "Default Applications")))
        (assert-equal #:expect "org.gnome.Nautilus.desktop;"
          #:got (assoc-ref defaults "inode/directory")
          #:name "A directory is the file manager's")
        (for-each (lambda (type)
                    (assert-equal #:expect "org.gnome.FileRoller.desktop;"
                      #:got (assoc-ref defaults type)
                      #:name (string-append type " is the archive manager's")))
                  '("application/zip" "application/x-7z-compressed"
                    "application/x-tar" "application/gzip"
                    "application/x-bzip2" "application/x-xz"))
        (for-each (lambda (type)
                    (assert-equal #:expect "org.gnome.Papers.desktop;"
                      #:got (assoc-ref defaults type)
                      #:name (string-append type " is the document viewer's")))
                  '("application/pdf" "application/x-bzpdf"
                    "application/x-gzpdf" "application/x-xzpdf"
                    "image/vnd.djvu" "application/vnd.comicbook+zip"
                    "application/vnd.comicbook-rar"))))
    (test "A Picture, A Sound And A Video Reach Their Handler"
      (let ((defaults (section-entries "Default Applications")))
        (for-each (lambda (type)
                    (assert-equal #:expect "org.gnome.eog.desktop;"
                      #:got (assoc-ref defaults type)
                      #:name (string-append type " is the image viewer's")))
                  '("image/png" "image/jpeg" "image/gif" "image/webp"
                    "image/svg+xml" "image/tiff" "image/bmp" "image/avif"))
        (assert-equal #:expect "gimp.desktop;"
          #:got (assoc-ref defaults "image/x-xcf")
          #:name "The image editor keeps its own project format")
        (for-each (lambda (type)
                    (assert-equal #:expect "mpv.desktop;"
                      #:got (assoc-ref defaults type)
                      #:name (string-append type " is the player's")))
                  '("audio/mpeg" "audio/ogg" "audio/flac" "video/mp4"
                    "video/webm" "video/x-matroska"))))
    (test "A Text File, A Calendar And A Font Reach Their GNOME Parts"
      (let ((defaults (section-entries "Default Applications")))
        (for-each (lambda (type)
                    (assert-equal #:expect "org.gnome.TextEditor.desktop;"
                      #:got (assoc-ref defaults type)
                      #:name (string-append type " is the text editor's")))
                  '("text/plain" "application/x-zerosize"))
        (assert-equal #:expect "org.gnome.Calendar.desktop;"
          #:got (assoc-ref defaults "text/calendar")
          #:name "A calendar invitation is the calendar's")
        (for-each (lambda (type)
                    (assert-equal #:expect "org.gnome.font-viewer.desktop;"
                      #:got (assoc-ref defaults type)
                      #:name (string-append type " is the font viewer's")))
                  '("font/ttf" "font/otf" "font/woff"
                    "application/x-font-ttf" "application/x-font-otf"))))))

(define (format-suite)
  (suite "The File's Shape"
    (test "Every Value Is A Desktop File Id"
      (for-each (lambda (title)
                  (let ((rows (section-entries title)))
                    (assert-equal #:expect '()
                      #:got (remove desktop-id? (values-of rows))
                      #:name (string-append title " names desktop files"))))
                '("Default Applications" "Added Associations")))
    (test "Each Section Names A Type Once"
      (for-each (lambda (title)
                  (let ((types (map car (section-entries title))))
                    (assert-equal #:expect types
                      #:got (delete-duplicates types)
                      #:name (string-append title " has no duplicate type"))))
                '("Default Applications" "Added Associations")))
    (test "The Types Are Sorted, So A Diff Names The One That Changed"
      (let ((types (map car (section-entries "Default Applications"))))
        (assert-equal #:expect (sort types string<?)
          #:got types
          #:name "The default section is in type order")))
    (test "Nothing Is Both A Default And An Alternative"
      (let ((defaults (map car (section-entries "Default Applications")))
            (added (map car (section-entries "Added Associations"))))
        (assert-equal #:expect '()
          #:got (lset-intersection string=? defaults added)
          #:name "A type is answered once")))
    (test "The File Says It Is Generated, And By What"
      (let ((document (mimeapps-conf)))
        (assert-true (contains? document "auto-generated file, DO NOT EDIT!")
          #:name "The header says it is generated")
        (assert-true (contains? document "src/heks-linux/mime.scm")
          #:name "And names the module it comes from")
        (assert-true (contains? document "maak install-mime")
          #:name "And the task that writes it")))
    (test "A Render Is The Same Document Twice"
      (assert-equal #:expect (mimeapps-conf)
        #:got (mimeapps-conf)
        #:name "Nothing is read from the machine between two renders"))))

(define (installable-suite)
  (suite "Every Handler Is A Program This Desktop Installs"
    (test "Every Default Names A Package On Both Targets"
      ;; An association is a promise the desktop keeps silently: `xdg-open'
      ;; reports nothing when the program is absent, which is why this is a test
      ;; and not a comment.
      (let ((ids (append-map (compose ids-in cdr)
                             (section-entries "Default Applications"))))
        (for-each (lambda (id)
                    (let ((program (assoc-ref handler-programs id)))
                      (assert-true (and program (not (string-null? program)))
                        #:name (string-append id " has a program written down"))
                      (when program
                        (assert-true (and (member program (void-names)) #t)
                          #:name (string-append program " is on the Void list"))
                        (assert-true (and (member program (apt-names)) #t)
                          #:name (string-append program
                                                " is on the Debian list")))))
                  ids)))))

(define (spec)
  (veritas-run (document-suite) (handlers-suite) (format-suite)
    (installable-suite)))
