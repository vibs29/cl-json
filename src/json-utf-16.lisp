;;;; Copyright (c) 2026 Vibhu Mohindra.
;;;; SPDX-License-Identifier: MIT
;;;; Ref: RFC 2781 - UTF-16; RFC 8259 - JSON, for \uXXXX\uXXXX in strings
;;;; Exports: PARSE-JSON-UTF-16BE
;;;;          JSON-UTF-16BE-ERROR

(in-package "CL-JSON")

(defconstant +low-ten+  (byte 10 0))
(defconstant +high-ten+ (byte 10 10))

(declaim (inline utf-16-decode-unicode-extended))

(defun utf-16-decode-unicode-extended (high low)
  (+ #x10000
     (dpb (ldb +low-ten+ high)
          +high-ten+
          (ldb +low-ten+ low))))

(defun test-utf-16 ()
  (assert (= #x1f601
             (utf-16-decode-unicode-extended #xD83D #xDE01))))

(define-condition json-utf-16be-error (error)
  ((code-unit :reader json-utf-16be-error-code-unit
              :initarg :code-unit
              :initform nil)
   (string :reader json-utf-16be-error-string
           :initarg :string
           :initform nil))
  (:report (lambda (e stream)
             (format stream "JSON-UTF-16-ERROR code-unit #x~X string ~A"
                            (json-utf-16be-error-code-unit e)
                            (json-utf-16be-error-string e)))))

(defconstant +byte-6-10+ (byte 6 10))

(defun parse-json-utf-16be (stream)
  "STREAM is to be positioned after a \\u. This decodes the following HHHH
   or if that indicates more is needed then HHHH\\uHHHH into a single
   Unicode code point. May raise an END-OF-FILE or JSON-UTF-16BE-ERROR error."
  (let ((s (make-string 6)))
    (flet ((read-stream (n)
             (unless (= (read-sequence s stream :end n) n)
               (error 'end-of-file :stream stream))))
      (read-stream 4)
      (let ((code (handler-case (parse-integer s :end 4 :radix 16)
                    (parse-error ()
                      (error 'json-utf-16be-error :string (subseq s 0 4))))))
        (case (ldb +byte-6-10+ code)
          (#b110111 (error 'json-utf-16be-error :code-unit code))
          (#b110110
           (read-stream 6)
           (handler-case
               (progn
                 (unless (string= s "\\u" :end1 2) (error 'parse-error))
                 (let ((low (parse-integer s :start 2 :radix 16)))
                   (unless (= (ldb +byte-6-10+ low) #b110111)
                     (error 'parse-error))
                   (utf-16-decode-unicode-extended code low)))
             (parse-error ()
               (error 'json-utf-16be-error :code-unit code :string s))))
          (otherwise code))))))
