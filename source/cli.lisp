(in-package #:voicelith)

(defparameter *cli-usage*
  "Usage: voicelith [OPTIONS]

Options:
  --text TEXT          Synthesize English text.
  --phonemes TEXT      Synthesize whitespace-separated ARPAbet phonemes.
  --output PATH        Write the WAV file to PATH (default: voicelith.wav).
  --voice PATH         Load a VLV1 voice bank from PATH.
  --sample-rate HZ     Set the output sample rate (default: 24000).
  --listening-test DIR Write the listening phrases and answer key to DIR.
  --list-phonemes      Print the phoneme inventory and exit.
  --help               Show this help text.

If neither --text nor --phonemes is given, Voicelith synthesizes Hello world.")

(defun cli-value (args option)
  "Return the argument following OPTION in ARGS, or NIL if it is absent."
  (let ((position (position option args :test #'string=)))
    (when position
      (let ((value (nth (1+ position) args)))
        (unless value
          (error 'frontend-error
                 :message (format nil "~A requires a value." option)))
        value))))

(defun cli-present-p (args option)
  "Return true when OPTION occurs in ARGS."
  (and (position option args :test #'string=) t))

(defun validate-cli-arguments (args)
  "Reject unknown options and options without values."
  (loop while args
        for option = (pop args)
        do (cond
             ((member option '("--help" "-h" "--list-phonemes") :test #'string=))
             ((member option '("--text" "--phonemes" "--output" "--voice"
                               "--sample-rate" "--listening-test") :test #'string=)
              (unless (and args
                           (not (member (first args)
                                        '("--help" "-h" "--list-phonemes" "--text"
                                          "--phonemes" "--output" "--voice"
                                          "--sample-rate" "--listening-test")
                                        :test #'string=)))
                (error 'frontend-error :message (format nil "~A requires a value." option)))
              (pop args))
             (t (error 'frontend-error :message (format nil "Unknown option ~A." option))))))

(defun print-phoneme-inventory (voice)
  "Print the names in VOICE in their stored order."
  (format t "~{~A~^ ~}~%" (phoneme-names voice)))

(defun main (&optional (args uiop:*command-line-arguments*))
  "Run the Voicelith command-line interface with ARGS and return an exit code."
  (handler-case
      (progn
        (validate-cli-arguments args)
      (cond
        ((or (cli-present-p args "--help")
             (cli-present-p args "-h"))
         (write-string *cli-usage*)
         0)
        (t
         (let* ((voice-path (cli-value args "--voice"))
                (voice (if voice-path (load-voice voice-path) (default-voice)))
                (rate-text (cli-value args "--sample-rate"))
                (sample-rate (if rate-text
                                 (parse-integer rate-text :junk-allowed nil)
                                 (voice-sample-rate voice)))
                (output (or (cli-value args "--output") #p"voicelith.wav"))
                (listening-directory (cli-value args "--listening-test")))
           (cond
             ((cli-present-p args "--list-phonemes")
              (print-phoneme-inventory voice)
              0)
             (listening-directory
              (let ((paths (run-listening-test :directory listening-directory
                                               :voice voice
                                               :sample-rate sample-rate)))
                (dolist (path paths)
                  (format t "~A~%" (namestring path)))
                0))
             (t
              (let ((phonemes (cli-value args "--phonemes"))
                    (text (cli-value args "--text")))
                (when (and phonemes text)
                  (error 'frontend-error
                         :message "Choose either --text or --phonemes."))
                (multiple-value-bind (samples rate)
                    (if phonemes
                        (synthesize-phonemes phonemes :voice voice
                                             :sample-rate sample-rate)
                        (synthesize-text (or text "Hello world.")
                                         :voice voice :sample-rate sample-rate))
                  (write-wav output samples :sample-rate rate)
                  (format t "~A~%" (namestring (truename output)))
                   0))))))))
    (error (condition)
      (format *error-output* "voicelith: ~A~%" condition)
      1)))
