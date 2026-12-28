(in-package #:voicelith)

(defvar *phoneme-order*)
(defvar *vowel-order*)

(defparameter *detail-vowel-layout*
  '(:hz :hz :hz :hz :hz :hz :ms :ms :ms :db :db :db :ms :ms :hz :hz :db))
(defparameter *detail-noise-layout*
  (append '(:ms :ms :db) (loop repeat 6 append (list :hz :hz :db))))

(defun validate-detail-bank (bank path)
  "Check profile types, ranges, and renderer invariants before use or output."
  (labels ((bad () (error 'voice-format-error :path path :message "Invalid detail profile."))
           (valid-rows (rows layout allowed vowelp)
             (unless (listp rows) (bad))
             (let ((seen (make-hash-table :test #'equal)))
               (dolist (row rows)
                 (unless (and (listp row) (= (length row) (1+ (length layout)))
                              (member (first row) allowed :test #'equal)
                              (not (gethash (first row) seen)))
                   (bad))
                 (setf (gethash (first row) seen) t)
                 (loop for value in (rest row) for tag in layout
                       unless (and (integerp value)
                                   (ecase tag
                                     (:hz (<= 1 value 65535))
                                     (:ms (<= 0 value 255))
                                     (:db (<= -128 value 127))))
                         do (bad))
                 (if vowelp
                     (unless (and (every #'plusp (subseq row 7 10))
                                  (< 0 (nth 13 row) (nth 14 row) 100))
                       (bad))
                     (unless (and (plusp (second row)) (plusp (third row)))
                       (bad)))))))
    (unless (and (listp bank) (= (length bank) 2)) (bad))
    (valid-rows (first bank) *detail-vowel-layout* *vowel-order* t)
    (valid-rows (second bank) *detail-noise-layout*
                '("F" "V" "TH" "DH" "S" "Z" "SH" "ZH" "CH" "JH"
                  "P" "B" "T" "D" "K" "G") nil)
    bank))
(defun read-detail-rows (stream count layout)
  (loop repeat count
        for index = (read-u8 stream)
        for name = (nth index *phoneme-order*)
        do (unless name
             (error 'voice-format-error :path stream :message "Invalid detail phoneme index."))
        collect (cons name
                      (loop for tag in layout
                            collect (ecase tag
                                      (:hz (read-u16 stream))
                                      (:ms (read-u8 stream))
                                      (:db (let ((x (read-u8 stream)))
                                             (if (> x 127) (- x 256) x))))))))

(defun load-detail-bank (path)
  "Read VLD1 profile rows from PATH."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (when (< (file-length stream) 8)
      (error 'voice-format-error :path path :message "Truncated detail bank."))
    (unless (string= (read-ascii stream 4) "VLD1")
      (error 'voice-format-error :path path :message "Bad detail bank magic."))
    (let* ((nv (read-u16 stream))
           (nc (read-u16 stream)))
      (unless (= (file-length stream) (+ 8 (* nv 26) (* nc 34)))
        (error 'voice-format-error :path path :message "Invalid detail bank length."))
      (validate-detail-bank
       (list (read-detail-rows stream nv *detail-vowel-layout*)
             (read-detail-rows stream nc *detail-noise-layout*)) path))))

(defun write-detail-rows (stream rows layout)
  (dolist (row rows)
    (let ((index (position (first row) *phoneme-order* :test #'equal)))
      (unless (and index (= (length (rest row)) (length layout)))
        (error 'voice-format-error :path stream :message "Invalid detail profile."))
      (write-u8 index stream)
      (loop for value in (rest row) for tag in layout
            do (ecase tag
                 (:hz (check-type value (unsigned-byte 16)) (write-u16 value stream))
                 (:ms (check-type value (unsigned-byte 8)) (write-u8 value stream))
                 (:db (check-type value (signed-byte 8)) (write-u8 (logand value 255) stream)))))))

(defun write-detail-bank (bank stream)
  (destructuring-bind (vowels consonants) bank
    (write-ascii "VLD1" stream 4)
    (write-u16 (length vowels) stream)
    (write-u16 (length consonants) stream)
    (write-detail-rows stream vowels *detail-vowel-layout*)
    (write-detail-rows stream consonants *detail-noise-layout*)))
(defun save-detail-bank (bank path &key (if-exists :supersede))
  "Write the two lists of VLD1 profile rows in BANK to PATH."
  (validate-detail-bank bank path)
  (with-open-file (stream path :direction :output :if-exists if-exists
                          :if-does-not-exist :create :element-type '(unsigned-byte 8))
    (write-detail-bank bank stream))
  (truename path))
