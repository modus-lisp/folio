;;;; test/smoke.lisp — every fixture in test/ parsed and rendered, offline, in the image.
;;;;
;;;; Not a fidelity check: that is test/conformance.py, which scores folio against pdfium
;;;; and needs Python.  This one catches the breakage that needs no oracle -- a fixture
;;;; that no longer parses, loses pages, renders blank, or leaves an image codec
;;;; undecoded.  RENDER-PAGE swallows errors in the content stream, so "renders blank"
;;;; is how most interpreter breakage shows up here.

(defpackage #:folio.test (:use #:cl) (:export #:run))
(in-package #:folio.test)

;;; Each fixture: (name pages &key acroform).  Named explicitly, so a deleted fixture fails
;;; rather than silently dropping out of the suite.
(defparameter *fixtures*
  '(("a-rect" 1) ("annot-stamp" 1) ("b-flate" 1) ("blend-modes" 1) ("c-xrefstm" 1)
    ("ccitt-micro" 1) ("cjk-cmap-gb" 1) ("cjk-cmap-rksj" 1) ("cjk-noembed" 1) ("d-array" 1)
    ("gov-w9" 6 :acroform t) ("group-iso" 1) ("group-knockout" 1) ("img-flate" 1)
    ("img-indexed" 1) ("img-inline" 1) ("img-jpeg" 1) ("img-mask" 1) ("img-smask" 1)
    ("jbig2-generic" 1) ("jbig2-globals" 1) ("jbig2-symbol" 1) ("nonsep-blend" 1)
    ("scan-ccitt" 1) ("shade-axial" 1) ("shade-pattern" 1) ("shade-ps" 1) ("shade-radial" 1)
    ("shade-sampled" 1) ("shade-smask" 1) ("shade-stencil" 1) ("shade-stitch" 1)
    ("smask-fade" 1) ("smask-image" 1) ("symdingbats" 1) ("text-test" 1) ("tile-colored" 1)
    ("tile-matrix" 1) ("tile-uncolored" 1) ("type1-embed" 1) ("type3-vector" 1)
    ("type3-wordspacing" 1)))

(defun fixture (name) (asdf:system-relative-pathname "folio" (format nil "test/~a.pdf" name)))

(defun read-octets (path)
  (with-open-file (f path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length f) :element-type '(unsigned-byte 8))))
      (read-sequence v f) v)))

(defun ink (img)
  "How many channel values in IMG are darker than near-white."
  (count-if (lambda (x) (< x 250)) (pigment:img-rgba img)))

(defun run ()
  (let ((fails 0))
    (flet ((check (name ok) (unless ok (format t "  FAIL  ~a~%" name) (incf fails)) ok))
      (format t "~&=== folio fixtures ===~%")
      (dolist (f *fixtures*)
        (destructuring-bind (name pages &key acroform) f
          (handler-case
              (let ((doc (folio:parse-pdf (read-octets (fixture name))))
                    (folio::*deferred-image-filters* nil))
                (check (format nil "~a: ~d page~:p" name pages) (= pages (folio:page-count doc)))
                (check (format nil "~a: not encrypted" name) (eq :none (folio:encryption-status doc)))
                (check (format nil "~a: AcroForm ~:[absent~;present~]" name acroform)
                       (eq acroform (and (folio:has-acroform-p doc) t)))
                (let ((img (folio:render-page doc 0)))
                  (check (format nil "~a: page 1 has ink" name) (plusp (ink img))))
                (check (format nil "~a: every image filter decoded" name)
                       (null folio::*deferred-image-filters*)))
            (error (e) (check (format nil "~a: ~a" name e) nil)))))
      (format t "  ~d fixtures~%" (length *fixtures*))
      ;; the PNG path, which bin/folio and loom's callers use
      (let ((png (uiop:with-temporary-file (:pathname p :type "png" :keep t) p)))
        (unwind-protect
             (let ((doc (folio:parse-pdf (read-octets (fixture "text-test")))))
               (folio:render-page-to-png doc 0 png :scale 2.0)
               (let ((head (subseq (read-octets png) 0 8)))
                 (check "render-page-to-png writes a PNG"
                        (equalp head #(137 80 78 71 13 10 26 10)))))
          (ignore-errors (delete-file png)))))
    (when (plusp fails) (error "folio fixtures: ~d failures" fails))
    (format t "  ok~%")
    t))
