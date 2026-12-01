;;;; test/cli-test.lisp — the folio command's argument handling, in the image.
;;;;
;;;; Calls FOLIO.CLI:MAIN the way bin/folio does, minus the process.

(defpackage #:folio.cli-test (:use #:cl) (:export #:run))
(in-package #:folio.cli-test)

(defun call (&rest args)
  "MAIN on ARGS => (values exit-code stdout stderr)."
  (let* ((err (make-string-output-stream))
         (code nil)
         (out (with-output-to-string (*standard-output*)
                (let ((*error-output* err)) (setf code (folio.cli:main args))))))
    (values code out (get-output-stream-string err))))

(defun run ()
  (let ((fails 0)
        (pdf (namestring (asdf:system-relative-pathname "folio" "test/gov-w9.pdf"))))
    (flet ((check (name ok) (format t "  ~:[FAIL~;ok  ~]  ~a~%" ok name) (unless ok (incf fails))))
      (format t "~&=== folio command ===~%")
      (dolist (flag '("--help" "-h"))
        (multiple-value-bind (code out) (call flag)
          (check (format nil "~a: usage on stdout, exit 0" flag)
                 (and (eql code 0) (search "usage: folio" out)))))
      (multiple-value-bind (code out err) (call "--frobnicate" pdf)
        (check "an unknown option: usage on stderr, exit 2"
               (and (eql code 2) (string= out "") (search "usage: folio" err))))
      (multiple-value-bind (code) (call)
        (check "no file: exit 2" (eql code 2)))
      (multiple-value-bind (code) (call "-p" "zero" pdf)
        (check "a page that is not a number: exit 2" (eql code 2)))
      (multiple-value-bind (code out err) (call "/nonexistent/x.pdf")
        (check "a missing file: a message, exit 1"
               (and (eql code 1) (string= out "") (search "no such file" err))))
      (multiple-value-bind (code out) (call pdf)
        (check "a file alone: described, exit 0"
               (and (eql code 0) (search "6 pages" out) (search "page 6:" out))))
      (multiple-value-bind (code) (call "-p" "7" pdf "/nonexistent/out.png")
        (check "a page past the end: exit 1" (eql code 1))))
    (when (plusp fails) (error "folio command: ~d failures" fails))
    t))
