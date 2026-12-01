;;;; src/cli.lisp — the `folio' command: describe a PDF, or render one of its pages to PNG.
;;;;
;;;; MAIN takes the argument list and RETURNS an exit code; it never quits.  bin/folio
;;;; quits with what it returns, and the tests call it in the image -- which is also how a
;;;; Lisp machine with no shell runs it: (folio.cli:main '("--help")).

(defpackage #:folio.cli
  (:use #:cl)
  (:export #:main #:usage))

(in-package #:folio.cli)

(defun usage (stream)
  (format stream "usage: folio [-p PAGE] [-s SCALE] FILE.pdf [OUT.png]

Render page PAGE of FILE.pdf to OUT.png.  Without OUT.png, describe the document
instead: its version, page count, encryption and each page's size.

options:
  -p, --page PAGE    the page to render, counting from 1 (default: 1)
  -s, --scale SCALE  pixels per PDF point (default: 2)
  -h, --help         this text

environment:
  LISP               the Lisp bin/folio runs on (default: sbcl)
"))

(define-condition bad-arguments (error)
  ((message :initarg :message :reader bad-arguments-message))
  (:report (lambda (c s) (write-string (bad-arguments-message c) s))))

(defun bad (fmt &rest args)
  (error 'bad-arguments :message (apply #'format nil fmt args)))

(defun parse-number (string what)
  (let ((n (ignore-errors (let ((*read-eval* nil)) (read-from-string string)))))
    (unless (and (realp n) (plusp n)) (bad "~a must be a positive number, not ~s" what string))
    n))

(defun parse-args (args)
  "=> (values file out page scale), PAGE counting from 1.  Signals BAD-ARGUMENTS."
  (let ((page 1) (scale 2) (positional '()))
    (loop while args
          do (let ((a (pop args)))
               (flet ((value () (or (pop args) (bad "~a needs a value" a))))
                 (cond ((member a '("-p" "--page") :test #'string=)
                        (let ((n (parse-number (value) "the page")))
                          (unless (integerp n) (bad "the page must be a whole number, not ~s" n))
                          (setf page n)))
                       ((member a '("-s" "--scale") :test #'string=)
                        (setf scale (parse-number (value) "the scale")))
                       ((and (> (length a) 1) (char= (char a 0) #\-))
                        (bad "unknown option ~s" a))
                       (t (push a positional))))))
    (setf positional (nreverse positional))
    (unless (<= 1 (length positional) 2)
      (bad "expected FILE.pdf and an optional OUT.png, got ~d argument~:p" (length positional)))
    (values (first positional) (second positional) page scale)))

(defun read-file-octets (path)
  (with-open-file (f path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length f) :element-type '(unsigned-byte 8))))
      (read-sequence v f)
      v)))

(defun describe-document (doc file)
  (format t "~a: PDF ~a, ~d page~:p, encryption ~(~a~)~%"
          file (folio:document-version doc) (folio:page-count doc) (folio:encryption-status doc))
  (dotimes (i (folio:page-count doc))
    (let ((pg (folio:get-page doc i)))
      (format t "  page ~d: mediabox ~{~a~^ ~}~@[, rotated ~a~]~%"
              (1+ i) (mapcar (lambda (x) (float x 1.0)) (folio:page-mediabox pg))
              (let ((r (folio:page-rotate pg))) (and r (/= r 0) r))))))

(defun run (file out page scale)
  (unless (probe-file file) (error "no such file: ~a" file))
  (let ((doc (folio:parse-pdf (read-file-octets file))))
    (cond ((null out) (describe-document doc file))
          ((> page (folio:page-count doc))
           (error "~a has ~d page~:p; there is no page ~d" file (folio:page-count doc) page))
          (t (setf folio::*deferred-image-filters* nil)
             (folio:render-page-to-png doc (1- page) out :scale (float scale 1.0))
             (format t "wrote ~a (page ~d of ~d, scale ~a)~%" out page (folio:page-count doc) scale)
             (when folio::*deferred-image-filters*
               (format t "not decoded: ~{~a~^, ~}~%" folio::*deferred-image-filters*))))))

(defun main (args)
  (handler-case
      (cond ((intersection args '("-h" "--help") :test #'string=)
             (usage *standard-output*) 0)
            (t (multiple-value-call #'run (parse-args args)) 0))
    (bad-arguments (e)
      (format *error-output* "folio: ~a~%~%" e)
      (usage *error-output*) 2)
    (error (e)
      (format *error-output* "folio: ~a~%" e) 1)))
