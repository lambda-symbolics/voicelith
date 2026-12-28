(in-package #:voicelith/tests)

(defun test-definition-reference ()
  "Compare the accepted 24 kHz voice with four reference signals."
  (test-intonation-reference)
  (test-intonation-boundary)
  (test-multiple-phrase-intonation)
  (let ((voice (load-voice (asdf:system-relative-pathname "voicelith" "voice/robot.vlv")))
        (voicelith::*art-model* nil)
        (prosody (symbol-function 'voicelith::phrase-prosody)))
    (setf (voicelith::voice-articulation-bank voice) nil)
    (unwind-protect
         (progn
           (setf (symbol-function 'voicelith::phrase-prosody) (lambda (&rest args) (declare (ignore args))))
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
                           index max-error (sqrt (/ square-error (length audio)))))))))
      (setf (symbol-function 'voicelith::phrase-prosody) prosody))))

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


(defun test-intonation-reference ()
  "Compare the selected statement and question with isolated C references."
  (let ((voice (load-voice (asdf:system-relative-pathname "voicelith" "voice/robot.vlv")))
        (voicelith::*art-model* nil))
    (setf (voicelith::voice-articulation-bank voice) nil)
    (loop for text in '("G UH1 D | M AO1 R N IH0 NG."
                        "SH UH1 D | AY1 | S EY1 V | DH AX0 | F AY1 L?")
          for index from 1
          for audio = (synthesize-phonemes text :voice voice)
          for fixture = (asdf:system-relative-pathname
                         "voicelith" (format nil "tests/fixtures/intonation-c-~2,'0D.wav" index))
          do (with-open-file (stream fixture :element-type '(unsigned-byte 8))
               (check (= (file-length stream) (+ 44 (* 2 (length audio))))
                      "C reference ~D has the wrong duration." index)
               (when (= (file-length stream) (+ 44 (* 2 (length audio))))
                 (file-position stream 44)
                 (let ((max-error 0.0d0) (square-error 0.0d0))
                   (loop for sample across audio
                         for word = (voicelith::read-u16 stream)
                         for expected = (/ (if (> word 32767) (- word 65536) word) 32767.0d0)
                         for error = (abs (- sample expected))
                         do (incf square-error (* error error))
                            (setf max-error (max max-error error)))
                   (check (and (< max-error 0.005d0)
                               (< (sqrt (/ square-error (length audio))) 0.0005d0))
                          "C reference ~D differs: peak ~F, RMS ~F."
                          index max-error (sqrt (/ square-error (length audio))))))))))

(defun test-intonation-boundary ()
  "A question rises on the voiced interval, even with its trailing pause."
  (let ((voice (load-voice (asdf:system-relative-pathname "voicelith" "voice/robot.vlv"))))
    (flet ((endpoint (text)
             (let* ((tokens (coerce (parse-phonemes text :voice voice) 'vector))
                    (frames (coerce (voicelith::build-syn-frames (coerce tokens 'list) voice) 'vector))
                    (spans (voicelith::definition-spans tokens frames voice))
                    (last (position-if #'plusp frames :key #'voicelith::syn-frame-voicing :from-end t)))
               (voicelith::definition-jobs tokens frames spans (voicelith::voice-detail-bank voice) voice 120)
               (voicelith::phrase-prosody tokens frames spans voice)
               (values (voicelith::syn-frame-f0 (aref frames last))
                       (- (length frames) last 1)))))
      (multiple-value-bind (statement pause) (endpoint "IY1.")
        (multiple-value-bind (question question-pause) (endpoint "IY1?")
          (check (and (plusp pause) (= pause question-pause) (> question statement))
                 "Question contour did not rise over the trailing pause."))))))

(defun test-multiple-phrase-intonation ()
  "Check that each sentence receives its own contour."
  (let ((voice (load-voice (asdf:system-relative-pathname "voicelith" "voice/robot.vlv"))))
    (flet ((contours (text)
             (let* ((tokens (coerce (parse-phonemes text :voice voice) 'vector))
                    (frames (coerce (voicelith::build-syn-frames (coerce tokens 'list) voice) 'vector))
                    (spans (voicelith::definition-spans tokens frames voice)))
               (voicelith::phrase-prosody tokens frames spans voice)
               (loop for (nil nil start end) in spans
                     collect (loop for i from start below end
                                   collect (voicelith::syn-frame-f0 (aref frames i)))))))
      (let ((combined (contours "IY1. IY1?")))
        (check (equal (first combined) (first (contours "IY1. IY1.")))
               "The first sentence contour depends on the next sentence.")
        (check (equal (second combined) (second (contours "IY1? IY1?")))
               "The question contour depends on the preceding sentence.")))))
