#lang racket/base
;; The fonts a deck asks for, and whether this machine can draw them.
;;
;; A deck names typefaces; a program that draws it needs them. racket/draw
;; substitutes silently when one is missing, and a substitute with different
;; metrics is not a cosmetic difference here: line spacing is a percentage of
;; the font size, so the leading does not move when the face does -- only the
;; ink height does, and a 116pt title's two lines overlap.
;;
;; So two things live here. A program can carry its fonts beside it, in which
;; case they are registered before anything is drawn; and it can say which
;; families it needs, in which case it refuses to run on substitutes rather
;; than draw a deck nobody would recognise.
(require racket/list racket/string racket/class racket/draw racket/file
         racket/path racket/promise racket/system racket/port ffi/unsafe
         setup/dirs racket/runtime-path (for-syntax racket/base))

(provide register-font-file! register-fonts! font-resolves? check-fonts!
         font-file-for family-substituted? resolved-family)

;; ---------------------------------------------------------------- registering

;; Adding a font to the process rather than to the machine: the file is used for
;; drawing from here on, and nothing outside this process sees it.
;;
;; fontconfig is how that is done. `FcConfigAppFontAddFile` against the current
;; configuration (#f) is the whole of it -- provided two things hold, and on
;; Windows neither holds by itself:
;;
;;  * It has to be *racket/draw's* fontconfig. A font added to some other copy
;;    of the library is added to nothing. On Windows the generic name finds
;;    whatever `libfontconfig-1.dll` is first on PATH (QEMU's, on the machine
;;    this was found on), while Racket's own is `fontconfig-1.dll` in its lib
;;    folder -- so there it is looked for in Racket's library folders only.
;;
;;  * Pango has to be drawing through fontconfig. On Linux it always is. On
;;    Windows Racket's pango is built with two backends, the native one and
;;    fontconfig, and uses the native one unless `PANGOCAIRO_BACKEND=fc` -- so
;;    `use-fontconfig-backend!` sets that before the first font is asked for.
;;
;; Where there is no fontconfig this says so by answering #f, and the caller's
;; own check is what then reports the missing font -- silently drawing with a
;; substitute is the one thing this module exists to prevent.
(define windows? (eq? 'windows (system-type)))

(define fontconfig
  (delay/sync
   (with-handlers ([exn:fail? (lambda (_) #f)])
     (cond
       [windows?
        (for*/or ([dir (in-list (get-lib-search-dirs))]
                  [name (in-list '("fontconfig-1.dll" "libfontconfig-1.dll"))])
          (define p (build-path dir name))
          (and (file-exists? p) (ffi-lib p)))]
       [else (ffi-lib "libfontconfig" '("1" ""))]))))

(define add-file
  (delay/sync
   (let ([lib (force fontconfig)])
     (and lib
          (get-ffi-obj "FcConfigAppFontAddFile" lib (_fun _pointer _string -> _bool)
                       (lambda () #f))))))

;; Pango reads `PANGOCAIRO_BACKEND` each time it makes a font map, with the C
;; runtime's `getenv` -- which Racket's `putenv` does not reach on Windows, so
;; the variable is set in that runtime directly. It has to happen before the
;; first text is measured or drawn: racket/draw keeps the font maps it has made.
;; A value that is already set is somebody's choice, and is left alone.
;;
;; "Before the first text" is earlier than `register-fonts!`: slideshow measures
;; text as it is loaded, and a deck imports it long before it registers a font.
;; So the switch is made when *this module* is loaded, at the bottom of this
;; section. That is early enough for the same reason `skip.rhm` is: the runtime
;; is the first thing a deck imports, and it does not import slideshow.
;;
;; The whole deck is then drawn through fontconfig and FreeType, installed
;; fonts included, so that the faces a deck carries and the ones a machine has
;; are found the same way.
;; Setting a variable where the C libraries will read it. #t if it was set.
(define (c-putenv! name value)
  (define set?
    (for/or ([crt (in-list '("ucrtbase" "msvcrt"))])
      (with-handlers ([exn:fail? (lambda (_) #f)])
        (define _putenv (get-ffi-obj "_putenv" (ffi-lib crt) (_fun _string -> _int)))
        (zero? (_putenv (string-append name "=" value))))))
  (when set? (putenv name value))
  set?)

;; Racket's fontconfig comes with no configuration file, and says
;; "Fontconfig error: Cannot load default config file" on every run. The one
;; beside this module names the font folders and cache it would use anyway.
(define-runtime-path fonts.conf "fonts.conf")

(define fontconfig-backend
  (delay/sync
   (cond
     [(not windows?) #t]
     [(getenv "PANGOCAIRO_BACKEND") #t]
     [else
      (unless (or (getenv "FONTCONFIG_FILE") (not (file-exists? fonts.conf)))
        (c-putenv! "FONTCONFIG_FILE" (path->string fonts.conf)))
      (c-putenv! "PANGOCAIRO_BACKEND" "fc")])))

(define (use-fontconfig-backend!) (force fontconfig-backend))

;; only where there is a fontconfig of Racket's own to draw through
(when (and windows? (force fontconfig))
  (void (use-fontconfig-backend!)))

;; On the Mac pango draws through Core Text, not fontconfig, so a font added to
;; fontconfig is added to nothing. Core Text takes a file for this process alone
;; with `CTFontManagerRegisterFontsForURL` at process scope, and a pango font
;; map finds what is registered when it is made -- so, as on Windows, this has
;; to happen before slideshow is loaded, which registering at the bottom of
;; this section sees to. (This is what `add-font-file!` in racket/draw will do,
;; once there is one; it passed on a Mac in CI there, but this copy has not
;; been run on one.)
(define mac? (eq? 'macosx (system-type)))

(define core-text-register
  (delay/sync
   (with-handlers ([exn:fail? (lambda (_) #f)])
     (define cf (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"))
     (define ct (ffi-lib "/System/Library/Frameworks/CoreText.framework/CoreText"))
     (define CFURLCreateFromFileSystemRepresentation
       (get-ffi-obj "CFURLCreateFromFileSystemRepresentation" cf
                    (_fun _pointer _bytes _long _bool -> _pointer)))
     (define CFRelease (get-ffi-obj "CFRelease" cf (_fun _pointer -> _void)))
     (define CFArrayGetCount (get-ffi-obj "CFArrayGetCount" cf (_fun _pointer -> _long)))
     (define CTFontManagerCreateFontDescriptorsFromURL
       (get-ffi-obj "CTFontManagerCreateFontDescriptorsFromURL" ct (_fun _pointer -> _pointer)))
     (define CTFontManagerRegisterFontsForURL
       (get-ffi-obj "CTFontManagerRegisterFontsForURL" ct (_fun _pointer _int _pointer -> _bool)))
     (define process-scope 1)
     (lambda (path)
       (define bstr (path->bytes path))
       (define url (CFURLCreateFromFileSystemRepresentation #f bstr (bytes-length bstr) #f))
       (and url
            ;; Registering answers false for a file that is registered already,
            ;; so whether this is a font is asked separately.
            (let* ([descs (CTFontManagerCreateFontDescriptorsFromURL url)]
                   [font? (and descs (positive? (CFArrayGetCount descs)))])
              (when descs (CFRelease descs))
              (when font? (void (CTFontManagerRegisterFontsForURL url process-scope #f)))
              (CFRelease url)
              font?))))))

;; #t when the file was added, #f when it could not be.
(define (register-font-file! path)
  (cond
    [(not (file-exists? path)) #f]
    [mac?
     (define f (force core-text-register))
     (and f (f (path->complete-path path)))]
    [else
     (define f (force add-file))
     (and f
          (use-fontconfig-backend!)
          (f #f (path->string (path->complete-path path))))]))

;; Every font file in `dir`, if there is one. Answers the number registered,
;; or #f where fonts cannot be registered at all.
;;
;; A relative folder is beside the program that asked for it, not beside
;; whatever directory it was run from -- the same rule the images follow, and
;; for the same reason: a program travels as a folder.
(define (register-fonts! dir0)
  (define dir
    (and dir0
         (let ([p (if (string? dir0) (string->path dir0) dir0)])
           (if (absolute-path? p)
               p
               (build-path (or (current-load-relative-directory) (current-directory)) p)))))
  (cond
    [(not (if mac? (force core-text-register) (force add-file))) #f]
    [(not (and dir (directory-exists? dir))) 0]
    [else
     (for/sum ([f (in-list (directory-list dir #:build? #t))]
               #:when (regexp-match? #rx"(?i:[.](ttf|otf|ttc|otc|pfb))$" (path->string f)))
       (if (register-font-file! f) 1 0))]))

;; The fonts the slide helpers carry, in `fonts` beside this folder, are
;; registered here and now, as this module is loaded, as well as when a deck
;; asks. On Windows and the Mac it is the only time that works: a font map sees the fonts
;; that had been added when it was made, slideshow makes the first one as it is
;; loaded, and a deck's own `register_fonts` runs after that. (So a deck that
;; carries fonts in some other folder has to register them before it imports
;; slideshow, or have them installed.) Registering a file twice does no harm.
(define-runtime-path bundled-fonts "../fonts")
(void (register-fonts! bundled-fonts))

;; ------------------------------------------------------------------ resolving

;; A name no font has, whose metrics are therefore the machine's default
;; substitute. Any family that measures the same as this one is not installed:
;; it is being substituted, which is the case this module exists to catch.
(define MISSING-NAME "glide-pptx no such family 8f3a")

;; Long enough that two faces of different widths cannot agree by accident.
(define PROBE "Efficient Extraction from Effectful E-Graphs 0123456789")

(define probe-dc
  (delay/sync (new bitmap-dc% [bitmap (make-bitmap 1 1)])))

(define (probe-width family)
  (define dc (force probe-dc))
  (define f (make-font #:face family #:family 'default #:size 64.0 #:size-in-pixels? #t))
  (define-values (w h d a) (send dc get-text-extent PROBE f #t))
  w)

;; Whether asking for `family` gets a face of its own rather than the substitute
;; every missing name gets. Measured rather than looked up in `get-face-list`,
;; because a font registered from a file draws but does not appear in that list.
(define (font-resolves? family)
  (or (and (member family (get-face-list)) #t)
      (not (= (probe-width family) (probe-width MISSING-NAME)))))

;; Whether `family` resolves to something other than `stand-in` -- which is what
;; a declared stand-in has to be checked for: a `font%` reports the face that was
;; asked for, not the one that was drawn, so the only way to know is to measure.
(define (family-substituted? family stand-in)
  (not (< (abs (- (probe-width family) (probe-width stand-in))) 0.5)))

;; `family` where it draws as itself, else `stand-in`. Where there is no
;; fontconfig to alias a missing family to its stand-in -- Windows -- a program
;; has to ask for the stand-in by name, and this is how it decides to.
(define (resolved-family family stand-in)
  (if (font-resolves? family) family stand-in))

;; -------------------------------------------------------------------- the check

;; `spec` is a list of (family) or (family stand-in): a family with no stand-in
;; must itself be installed, and one with a stand-in may resolve to that instead
;; -- which is how a deck set in a typeface nobody can license is drawn at all.
;; Raises with what is missing and what to do about it.
(define (check-fonts! spec #:who [who 'glide])
  (for ([entry (in-list spec)])
    (define family (if (pair? entry) (first entry) entry))
    (define stand-in (and (pair? entry) (> (length entry) 1) (second entry)))
    (unless (font-resolves? family)
      (cond
        [(not stand-in)
         (error who (string-append
                     "required font is not installed\n"
                     "  font: ~a\n"
                     "  Install it, or put the file in the `fonts` folder beside\n"
                     "  this program, where it is loaded without being installed.")
                family)]
        [(not (font-resolves? stand-in))
         (error who (string-append
                     "required font is not installed, and neither is its stand-in\n"
                     "  font: ~a\n"
                     "  stand-in: ~a")
                family stand-in)]
        [(family-substituted? family stand-in)
         (error who (string-append
                     "font resolves to something other than the stand-in it declares\n"
                     "  font: ~a\n"
                     "  stand-in: ~a\n"
                     "  Alias it, e.g. in ~~/.config/fontconfig/conf.d/60-~a.conf,\n"
                     "  or put the real font in the `fonts` folder beside this program.")
                family stand-in
                (string-downcase (string-replace family " " "-")))]
        [else (void)]))))

;; ------------------------------------------------------------------- bundling

;; The file fontconfig would draw `family` from, so a program can be given a
;; copy of the fonts it names. #f when there is no fontconfig to ask, or when
;; the answer is a substitute rather than the family itself.
(define (font-file-for family)
  (define fc-match (find-executable-path "fc-match"))
  (and fc-match
       (let ([out (open-output-string)])
         (parameterize ([current-output-port out]
                        [current-error-port (open-output-nowhere)])
           (system*/exit-code fc-match "--format=%{file}\t%{family}" family))
         (define line (string-trim (get-output-string out)))
         (define parts (string-split line "\t"))
         (and (= 2 (length parts))
              ;; fc-match always answers something, so the answer only counts
              ;; when the family it names is the one that was asked for.
              (member (string-downcase family)
                      (map string-downcase (string-split (second parts) ",")))
              (file-exists? (first parts))
              (first parts)))))
