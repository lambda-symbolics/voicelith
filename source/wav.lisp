(in-package #:voicelith)

(defun write-wav (path samples &key (sample-rate *default-sample-rate*))
  "Write SAMPLES as a mono 16-bit PCM WAV file at SAMPLE-RATE.

The returned pathname identifies the completed file.  Samples are clipped to
the interval from -1.0 to 1.0 before quantization."
  (unless (and (integerp sample-rate) (plusp sample-rate))
    (error 'voicelith-error))
  (let* ((sample-count (length samples))
         (data-size (* sample-count 2))
         (riff-size (+ 36 data-size)))
    (when (> riff-size #xffffffff)
      (error 'voice-format-error :path path :message "WAV file is too large."))
    (with-open-file (stream path :direction :output
                            :if-exists :supersede :if-does-not-exist :create
                            :element-type '(unsigned-byte 8))
      (write-ascii "RIFF" stream 4)
      (write-u32 riff-size stream)
      (write-ascii "WAVE" stream 4)
      (write-ascii "fmt " stream 4)
      (write-u32 16 stream)
      (write-u16 1 stream)
      (write-u16 1 stream)
      (write-u32 sample-rate stream)
      (write-u32 (* sample-rate 2) stream)
      (write-u16 2 stream)
      (write-u16 16 stream)
      (write-ascii "data" stream 4)
      (write-u32 data-size stream)
      (loop for sample across samples
            for value = (max -1.0f0 (min 1.0f0 (coerce sample 'single-float)))
            for quantized = (round (* value 32767.0f0))
            do (write-u16 (logand quantized #xffff) stream)))
    (truename path)))

(defparameter *listening-phrases*
  '(("01-hello-world" "Hello world.")
    ("02-tiny-voice" "This is a tiny voice.")
    ("03-good-morning" "Good morning.")
    ("04-numbers" "One two three four five.")
    ("05-question" "Can you hear me?")
    ("06-minimal-pairs" "Beat bit bet bat. Full fool. Cot caught.")
    ("07-consonants" "Pea tea key. Pie buy. Tie die. Coat goat.")
    ("08-fricatives" "Fan van than. Thin fin. Sum sun sung.")
    ("09-liquids" "Right light. Shirt church turn dirt.")))

(defun run-listening-test (&key (directory #p"examples/")
                                (voice (default-voice))
                                (sample-rate (voice-sample-rate voice)))
  "Synthesize the listening phrases into DIRECTORY and return their pathnames.

An answer key is written separately as answers.txt.  The WAV files contain no
spoken labels or transcripts."
  (let ((directory (uiop:ensure-directory-pathname directory))
        (paths '()))
    (ensure-directories-exist directory)
    (dolist (entry *listening-phrases*)
      (let ((name (first entry))
            (text (second entry)))
        (multiple-value-bind (samples rate)
            (synthesize-text text :voice voice :sample-rate sample-rate)
          (let ((path (merge-pathnames (format nil "~A.wav" name) directory)))
            (write-wav path samples :sample-rate rate)
            (push path paths)))))
    (with-open-file (stream (merge-pathnames "answers.txt" directory)
                            :direction :output :if-exists :supersede
                            :if-does-not-exist :create)
      (dolist (entry *listening-phrases*)
        (format stream "~A.wav~C~A~%" (first entry) #\Tab (second entry))))
    (nreverse paths)))
