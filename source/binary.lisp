(in-package #:voicelith)

;;; Little-endian integer operations keep the voice format portable across
;;; Common Lisp implementations.

(defun read-u8 (stream)
  "Read one unsigned octet from STREAM."
  (let ((value (read-byte stream nil nil)))
    (unless value
      (error 'voice-format-error :path stream :message "Unexpected end of file."))
    value))

(defun read-u16 (stream)
  "Read one unsigned little-endian 16-bit integer from STREAM."
  (logior (read-u8 stream)
          (ash (read-u8 stream) 8)))

(defun read-u32 (stream)
  "Read one unsigned little-endian 32-bit integer from STREAM."
  (logior (read-u16 stream)
          (ash (read-u16 stream) 16)))

(defun read-i32 (stream)
  "Read one signed little-endian 32-bit integer from STREAM."
  (let ((value (read-u32 stream)))
    (if (logbitp 31 value)
        (- value #x100000000)
        value)))

(defun write-u8 (value stream)
  "Write VALUE as one unsigned octet to STREAM."
  (write-byte (logand value #xff) stream))

(defun write-u16 (value stream)
  "Write VALUE as an unsigned little-endian 16-bit integer to STREAM."
  (write-u8 value stream)
  (write-u8 (ash value -8) stream))

(defun write-u32 (value stream)
  "Write VALUE as an unsigned little-endian 32-bit integer to STREAM."
  (write-u16 value stream)
  (write-u16 (ash value -16) stream))

(defun write-i32 (value stream)
  "Write VALUE as a signed little-endian 32-bit integer to STREAM."
  (write-u32 (logand value #xffffffff) stream))

(defun read-ascii (stream length)
  "Read LENGTH ASCII octets from STREAM and return a string."
  (let ((bytes (make-array length :element-type '(unsigned-byte 8))))
    (read-sequence bytes stream)
    (map 'string #'code-char bytes)))

(defun write-ascii (string stream length)
  "Write STRING as LENGTH ASCII octets to STREAM."
  (when (> (length string) length)
    (error 'voice-format-error :path string :message "Name is too long."))
  (loop for index below length
        for char = (if (< index (length string))
                       (char string index)
                       #\Nul)
        do (write-u8 (char-code char) stream)))

(defun quantize (value scale)
  "Convert VALUE to an integer using SCALE."
  (round (* value scale)))

(defun dequantize (value scale)
  "Convert integer VALUE to a single float using SCALE."
  (coerce (/ value scale) 'single-float))
