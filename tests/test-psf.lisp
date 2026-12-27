;;;; tests/test-psf.lisp --- Loading console fonts off the disk.
;;;;
;;;; PSF is the one font format every Linux distribution already ships, and
;;;; LOAD-PSF is what turns one of those files into a font the policy layer can
;;;; choose.  It had no test at all, which is the same gap the font table had
;;;; before it was split out of a Python string: both PSF1 and PSF2 exist, the
;;;; geometry is read straight off the bytes, and a malformed header is
;;;; supposed to be refused rather than turned into a multi-gigabyte array.
;;;;
;;;; These are written against synthetic files in a private temporary
;;;; directory, so the suite needs no console font installed and never touches
;;;; the developer's /usr/share.

(in-package #:latticewm/tests)
(in-suite psf)

(defun write-bytes (path bytes)
  "Write BYTES to PATH as an octet file and return PATH."
  (with-open-file (out path :direction :output
                            :element-type '(unsigned-byte 8)
                            :if-exists :supersede
                            :if-does-not-exist :create)
    (write-sequence bytes out))
  path)

(defun psf1-bytes (mode height &optional (count 256))
  "A zero-filled PSF1 font of COUNT glyphs, HEIGHT rows each, in MODE."
  (let ((bytes (make-array (+ 4 (* height count))
                           :element-type '(unsigned-byte 8)
                           :initial-element 0)))
    (setf (aref bytes 0) #x36
          (aref bytes 1) #x04
          (aref bytes 2) mode
          (aref bytes 3) height)
    bytes))

(defun put-u32 (bytes offset value)
  "Store VALUE as a little-endian 32-bit word at OFFSET of BYTES."
  (loop for i from 0 below 4
        do (setf (aref bytes (+ offset i))
                 (ldb (byte 8 (* 8 i)) value)))
  bytes)

(defun psf2-bytes (width height count)
  "A zero-filled PSF2 font of COUNT glyphs, WIDTH by HEIGHT, header size 32."
  (let* ((stride (ceiling width 8))
         (charsize (* height stride))
         (header 32)
         (bytes (make-array (+ header (* count charsize))
                            :element-type '(unsigned-byte 8)
                            :initial-element 0)))
    (setf (aref bytes 0) #x72
          (aref bytes 1) #xB5
          (aref bytes 2) #x4A
          (aref bytes 3) #x86)
    (put-u32 bytes 4 0)          ; version
    (put-u32 bytes 8 header)     ; header size
    (put-u32 bytes 12 0)         ; flags
    (put-u32 bytes 16 count)     ; glyph count
    (put-u32 bytes 20 charsize)  ; bytes per glyph as the file records it
    (put-u32 bytes 24 height)
    (put-u32 bytes 28 width)
    bytes))

(defun put-glyph-rows (bytes offset &rest rows)
  "Store ROWS one after another starting at OFFSET of BYTES."
  (loop for row in rows
        for i from 0
        do (setf (aref bytes (+ offset i)) row))
  bytes)

;;; --------------------------------------------------------------- PSF1

(test a-psf1-font-keeps-its-geometry-and-its-glyphs
  "PSF1 fixes the width at eight, reads height from the fourth header byte,
and starts its glyph table at code zero -- while the font this program keeps
starts at the first printable character, so the copy must skip the thirty-two
control glyphs rather than lose every character by that offset."
  (let* ((directory (fresh-temporary-directory))
         (path (merge-pathnames "tiny.psf" directory))
         (bytes (psf1-bytes 0 4)))
    (put-glyph-rows bytes (+ 4 (* 65 4)) #x80 #x40 #x20 #x10)
    (write-bytes path bytes)
    (let ((font (r:load-psf path)))
      (is-true (p:font-p font))
      (is (string= "tiny" (p:font-name font))
          "the default name is the file's, suffixes removed")
      (is (= 8 (p:font-width font)))
      (is (= 4 (p:font-height font)))
      (is (= 32 (p:font-first-code font)))
      (is (= #x80 (p:glyph-row font #\A 0)))
      (is (= #x40 (p:glyph-row font #\A 1)))
      (is (= #x20 (p:glyph-row font #\A 2)))
      (is (= #x10 (p:glyph-row font #\A 3)))
      (is (zerop (p:glyph-row font #\Space 0))
          "the blank glyph is still blank")
      (is (zerop (p:glyph-row font (code-char 127) 0))
          "and a code past the copied range is blank rather than the wrong glyph"))))

(test the-name-can-be-given-rather-than-taken-from-the-path
  (let* ((directory (fresh-temporary-directory))
         (path (merge-pathnames "on-disk.psf" directory)))
    (write-bytes path (psf1-bytes 0 2))
    (is (string= "named-explicitly"
                 (p:font-name (r:load-psf path "named-explicitly"))))))

(test reading-a-font-file-gives-the-exact-bytes-back
  (let* ((directory (fresh-temporary-directory))
         (path (merge-pathnames "raw.bin" directory))
         (bytes (psf1-bytes 0 2)))
    (write-bytes path bytes)
    (is (equalp bytes (r:read-file-bytes path)))))

;;; --------------------------------------------------------------- PSF2

(test a-psf2-font-describes-its-own-width
  "PSF2 says how wide a cell is, and that is the case the representation was
built for: eleven- and fourteen-pixel console fonts are two bytes per row."
  (let* ((directory (fresh-temporary-directory))
         (path (merge-pathnames "wide.psf" directory))
         (bytes (psf2-bytes 12 2 127)))
    ;; charsize is 2 bytes per row * 2 rows = 4, header 32, code 65.
    (put-glyph-rows bytes (+ 32 (* 65 4)) #x80 #x01 #x40 #x02)
    (write-bytes path bytes)
    (let ((font (r:load-psf path)))
      (is (string= "wide" (p:font-name font)))
      (is (= 12 (p:font-width font)))
      (is (= 2 (p:font-height font)))
      (is (= 2 (p:font-stride font)))
      (is (= #x8001 (p:glyph-row font #\A 0))
          "two bytes per row are joined high byte first")
      (is (= #x4002 (p:glyph-row font #\A 1))))))

;;; ------------------------------------------------------------- refusals

(test a-file-that-is-not-a-psf-font-is-refused
  (let* ((directory (fresh-temporary-directory))
         (path (merge-pathnames "not-a-font.psf" directory)))
    (write-bytes path (make-array 64 :element-type '(unsigned-byte 8)
                                     :initial-element 0))
    (signals error (r:load-psf path))))

(test an-implausible-geometry-is-refused-before-it-is-allocated
  "A hostile or corrupt header must not make LOAD-PSF try to allocate
gigabytes for glyphs that are not there."
  (let ((directory (fresh-temporary-directory)))
    (let ((path (merge-pathnames "too-wide.psf" directory)))
      (write-bytes path (psf2-bytes 300 2 2))
      (signals error (r:load-psf path)))
    (let ((path (merge-pathnames "too-tall.psf" directory)))
      (write-bytes path (psf2-bytes 8 300 2))
      (signals error (r:load-psf path)))))

(test a-missing-font-file-is-an-error
  (let ((path (merge-pathnames "no-such-font.psf"
                               (fresh-temporary-directory))))
    (signals error (r:load-psf path))))
