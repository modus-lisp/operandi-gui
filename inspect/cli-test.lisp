;;;; inspect/cli-test.lisp — the operandi-gui command's argument handling, in the image.
;;;;
;;;; Calls OPERANDI-GUI::MAIN the way bin/operandi-gui does, minus the process: no port is
;;;; bound and no model is called, because every case here returns before serving.

(defpackage #:operandi-gui.cli-test (:use #:cl) (:export #:run))
(in-package #:operandi-gui.cli-test)

(defun call (&rest args)
  "MAIN on ARGS => (values exit-code stdout stderr)."
  (let* ((err (make-string-output-stream))
         (code nil)
         (out (with-output-to-string (*standard-output*)
                (let ((*error-output* err)) (setf code (operandi-gui::main args))))))
    (values code out (get-output-stream-string err))))

(defun run ()
  (let ((fails 0))
    (flet ((check (name ok) (format t "  ~:[FAIL~;ok  ~]  ~a~%" ok name) (unless ok (incf fails))))
      (format t "~&=== operandi-gui command ===~%")
      (dolist (flag '("--help" "-h"))
        (multiple-value-bind (code out) (call flag)
          (check (format nil "~a: usage on stdout, exit 0" flag)
                 (and (eql code 0) (search "usage: operandi-gui" out)))))
      (multiple-value-bind (code out err) (call "--frobnicate")
        (check "an unknown flag: usage on stderr, exit 2"
               (and (eql code 2) (string= out "") (search "usage: operandi-gui" err))))
      (multiple-value-bind (code) (call "--port" "eighty")
        (check "a port that is not a number: exit 2" (eql code 2)))
      (multiple-value-bind (code) (call "--port")
        (check "a flag missing its value: exit 2" (eql code 2)))
      (let ((model operandi-gui:*model*))
        (multiple-value-bind (code) (call "--model" "changed/model" "--effort" "sideways")
          (check "a bad flag changes nothing it read before it"
                 (and (eql code 2) (equal operandi-gui:*model* model))))))
    (when (plusp fails) (error "operandi-gui command: ~d failures" fails))
    t))
