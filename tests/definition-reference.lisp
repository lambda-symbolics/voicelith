(in-package #:voicelith/tests)

(defun test-definition-reference ()
  "Compare the accepted 24 kHz voice with four reference signals."
  (let ((voice (load-voice (asdf:system-relative-pathname "voicelith" "voice/robot.vlv"))))
    (loop for text in '("HH AH0 L OW1, F AA1 L OW0 M IY1."
                        "F IY1 T, HH IY1 T. TH IH1 N, F IH1 N."
                        "P IH1 K DH AH0 B IH1 G R EH1 D HH AE1 T."
                        "DH IH0 S IH1 Z AX0 T AY1 N IY0 V OY1 S.")
          for index from 1
          for audio = (synthesize-phonemes text :voice voice)
          for fixture = (asdf:system-relative-pathname
                         "voicelith" (format nil "tests/fixtures/definition-b-~2,'0D.wav" index))
          do (with-open-file (stream fixture :element-type '(unsigned-byte 8))
               (check (= (file-length stream) (+ 44 (* 2 (length audio))))
                      "Definition reference ~D has the wrong duration." index)
               (when (= (file-length stream) (+ 44 (* 2 (length audio))))
                 (file-position stream 44)
                 (let ((square-error 0.0d0) (max-error 0.0d0))
                   (loop for sample across audio
                         for word = (voicelith::read-u16 stream)
                         for expected = (/ (if (> word 32767) (- word 65536) word) 32767.0d0)
                         for error = (abs (- sample expected))
                         do (incf square-error (* error error))
                            (setf max-error (max max-error error)))
                   (check (and (< max-error 0.005d0)
                               (< (sqrt (/ square-error (length audio))) 0.0005d0))
                          "Definition reference ~D differs: peak ~F, RMS ~F."
                          index max-error (sqrt (/ square-error (length audio))))))))))

(defun test-muted-definition-vowel ()
  (let* ((voice (load-voice (asdf:system-relative-pathname "voicelith" "voice/robot.vlv")))
         (phone (voice-phoneme voice "IY")))
    (setf (voicelith::phoneme-voice-db phone) -60
          (voicelith::phoneme-noise-db phone) -60)
    (let ((audio (synthesize-phonemes "IY1" :voice voice)))
      (check (every #'zerop audio) "A muted vowel produced sound."))))

(defun test-invalid-definition-categories ()
  (let* ((voice (load-voice (asdf:system-relative-pathname "voicelith" "voice/robot.vlv")))
         (bank (voicelith::voice-detail-bank voice))
         (path (merge-pathnames "voicelith-invalid-categories.vld" (uiop:temporary-directory))))
    (unwind-protect
         (dolist (case '(:duplicate :category))
           (let ((bad (copy-tree bank)))
             (ecase case
               (:duplicate (setf (first (second (first bad))) (first (first (first bad)))))
               (:category (setf (first (first (first bad))) "F")))
             (check (handler-case (progn (voicelith::save-detail-bank bad path) nil)
                      (voice-format-error () t))
                    "Invalid ~A profile was accepted on save." case))
           (voicelith::save-detail-bank bank path)
           (with-open-file (stream path :direction :io :if-exists :overwrite :element-type '(unsigned-byte 8))
             (file-position stream (if (eq case :duplicate) (+ 8 26) 8))
             (write-byte (position (if (eq case :duplicate) "IY" "F")
                                   voicelith::*phoneme-order* :test #'equal) stream))
           (check (handler-case (progn (voicelith::load-detail-bank path) nil)
                    (voice-format-error () t))
                  "Invalid ~A profile was accepted on load." case))
      (when (probe-file path) (delete-file path)))))
