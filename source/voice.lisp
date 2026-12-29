(in-package #:voicelith)

(defparameter *voice-magic* "VLV1")
(defparameter *voice-version* 1)
(defparameter *voice-header-bytes* 128)
(defparameter *phoneme-record-bytes* 32)
(defparameter *edge-record-bytes* 7)
(defparameter *formant-count* 3)
(defparameter *default-sample-rate* 24000)

(defvar *phoneme-order* '())
(defvar *vowel-order* '())
(defvar *consonant-order* '())
(defvar *default-voice* nil)

(defstruct (phoneme
             (:constructor make-phoneme
                 (&key name kind duration formants end-formants bandwidths gains
                       voice-db noise-db noise-low noise-high closure burst vot
                       notch)))
  "Acoustic parameters for one phoneme."
  (name "" :type string)
  (kind :vowel :type keyword)
  (duration 100 :type integer)
  (formants (vector 500 1500 2500) :type vector)
  (end-formants nil :type (or null vector))
  (bandwidths (vector 80 100 150) :type vector)
  (gains (vector 0 -5 -10) :type vector)
  (voice-db 0 :type integer)
  (noise-db -60 :type integer)
  (noise-low 0 :type integer)
  (noise-high 0 :type integer)
  (closure 0 :type integer)
  (burst 0 :type integer)
  (vot 0 :type integer)
  (notch 0 :type integer))

(defstruct edge
  "A consonant-induced offset from an adjacent vowel endpoint."
  (offsets (vector 0 0 0) :type vector)
  (time 35 :type integer)
  (noise-trim 0 :type integer)
  (voice-trim 0 :type integer)
  (duration-trim 0 :type integer))

(defstruct (voice
             (:constructor make-voice
                 (&key name sample-rate base-pitch pitch-declination stress-peak
                       final-statement final-question comma-pause sentence-pause
                        frame-ms phonemes edges detail-bank articulation-bank facet-bank)))
  "A complete quantized voice bank."
  (name "robot" :type string)
  (sample-rate *default-sample-rate* :type integer)
  (base-pitch 122 :type integer)
  (pitch-declination -10 :type integer)
  (stress-peak 9 :type integer)
  (final-statement -8 :type integer)
  (final-question 15 :type integer)
  (comma-pause 120 :type integer)
  (sentence-pause 260 :type integer)
  (frame-ms 5 :type integer)
  (phonemes (make-hash-table :test #'equal) :type hash-table)
  (edges (make-hash-table :test #'equal) :type hash-table)
  (detail-bank nil :type list)
  (articulation-bank nil :type list)
  (facet-bank nil :type list))

(defstruct (token
             (:constructor make-token (&key name stress boundary)))
  "One phoneme and its prosodic context."
  (name "" :type string)
  (stress 0 :type integer)
  (boundary :none :type keyword))

(defun voice-phoneme (voice name)
  "Return the phoneme named NAME from VOICE, or NIL if it is absent."
  (gethash (string-upcase name) (voice-phonemes voice)))

(defun phoneme-names (voice)
  "Return the phoneme names in VOICE in their stored order."
  (declare (ignore voice))
  (copy-list *phoneme-order*))

(defun edge-key (direction vowel-index consonant-index)
  "Return the hash key for an edge table entry."
  (list direction vowel-index consonant-index))

(defun voice-edge (voice direction vowel-name consonant-name)
  "Return the edge parameters for a vowel and consonant in VOICE."
  (let ((vowel-index (position (string-upcase vowel-name) *vowel-order*
                               :test #'string=))
        (consonant-index (position (string-upcase consonant-name)
                                   *consonant-order* :test #'string=)))
    (when (and vowel-index consonant-index)
      (gethash (edge-key direction vowel-index consonant-index)
               (voice-edges voice)))))

(defun phoneme-kind-code (kind)
  "Convert a phoneme KIND to its binary representation."
  (case kind
    (:vowel 0)
    (:stop 1)
    (:fricative 2)
    (:affricate 3)
    (:nasal 4)
    (:glide 5)
    (:silence 6)
    (otherwise (error 'voice-format-error
                      :path kind :message "Unknown phoneme class."))))

(defun code-phoneme-kind (code)
  "Convert a binary phoneme class CODE to a keyword."
  (case code
    (0 :vowel)
    (1 :stop)
    (2 :fricative)
    (3 :affricate)
    (4 :nasal)
    (5 :glide)
    (6 :silence)
    (otherwise (error 'voice-format-error
                      :path code :message "Unknown phoneme class code."))))

(defun write-phoneme-record (phoneme stream)
  "Write PHONEME as one 32-octet record to STREAM."
  (let ((end-formants (or (phoneme-end-formants phoneme)
                          (phoneme-formants phoneme))))
    (loop for index below 3
          do (write-u16 (round (aref (phoneme-formants phoneme) index)) stream))
    (loop for index below 3
          do (write-u16 (round (aref end-formants index)) stream))
    (loop for index below 3
          do (write-u8 (round (aref (phoneme-bandwidths phoneme) index)) stream))
    (loop for index below 3
          do (write-u8 (logand (round (aref (phoneme-gains phoneme) index)) #xff)
                       stream))
    (write-u8 (phoneme-duration phoneme) stream)
    (write-u8 (logand (phoneme-voice-db phoneme) #xff) stream)
    (write-u8 (logand (phoneme-noise-db phoneme) #xff) stream)
    (write-u8 (phoneme-kind-code (phoneme-kind phoneme)) stream)
    (write-u8 0 stream)
    (write-u16 (phoneme-noise-low phoneme) stream)
    (write-u16 (phoneme-noise-high phoneme) stream)
    (write-u8 (phoneme-closure phoneme) stream)
    (write-u8 (phoneme-burst phoneme) stream)
    (write-u8 (phoneme-vot phoneme) stream)
    (write-u16 (phoneme-notch phoneme) stream)))

(defun read-phoneme-record (name stream)
  "Read one phoneme record named NAME from STREAM."
  (let ((formants (make-array 3))
        (end-formants (make-array 3))
        (bandwidths (make-array 3))
        (gains (make-array 3)))
    (loop for index below 3
          do (setf (aref formants index) (read-u16 stream)))
    (loop for index below 3
          do (setf (aref end-formants index) (read-u16 stream)))
    (loop for index below 3
          do (setf (aref bandwidths index) (read-u8 stream)))
    (loop for index below 3
          do (setf (aref gains index)
                   (let ((value (read-u8 stream)))
                     (if (logbitp 7 value) (- value 256) value))))
    (let ((duration (read-u8 stream))
          (voice-db (read-u8 stream))
          (noise-db (read-u8 stream))
          (kind (code-phoneme-kind (read-u8 stream))))
      (read-u8 stream)
      (let ((noise-low (read-u16 stream))
            (noise-high (read-u16 stream))
            (closure (read-u8 stream))
            (burst (read-u8 stream))
            (vot (read-u8 stream))
            (notch (read-u16 stream)))
        (make-phoneme
         :name name :kind kind :duration duration
         :formants formants :end-formants end-formants
         :bandwidths bandwidths :gains gains
         :voice-db (if (logbitp 7 voice-db) (- voice-db 256) voice-db)
         :noise-db (if (logbitp 7 noise-db) (- noise-db 256) noise-db)
         :noise-low noise-low :noise-high noise-high
         :closure closure :burst burst :vot vot :notch notch)))))

(defun write-edge-record (edge stream)
  "Write EDGE as one seven-octet record to STREAM."
  (loop for index below 3
        do (write-u8 (logand (round (aref (edge-offsets edge) index)) #xff)
                     stream))
  (write-u8 (edge-time edge) stream)
  (write-u8 (logand (edge-noise-trim edge) #xff) stream)
  (write-u8 (logand (edge-voice-trim edge) #xff) stream)
  (write-u8 (logand (edge-duration-trim edge) #xff) stream))

(defun read-edge-record (stream)
  "Read one edge record from STREAM."
  (let ((offsets (make-array 3)))
    (loop for index below 3
          do (setf (aref offsets index)
                   (let ((value (read-u8 stream)))
                     (if (logbitp 7 value) (- value 256) value))))
    (let ((time (read-u8 stream))
          (noise-trim (read-u8 stream))
          (voice-trim (read-u8 stream))
          (duration-trim (read-u8 stream)))
      (make-edge :offsets offsets :time time
                 :noise-trim (if (logbitp 7 noise-trim)
                                 (- noise-trim 256) noise-trim)
                 :voice-trim (if (logbitp 7 voice-trim)
                                 (- voice-trim 256) voice-trim)
                 :duration-trim (if (logbitp 7 duration-trim)
                                    (- duration-trim 256) duration-trim)))))

(defun write-voice-header (voice stream)
  "Write the 128-octet header for VOICE to STREAM."
  (write-ascii *voice-magic* stream 4)
  (write-u16 *voice-version* stream)
  (write-u16 *voice-header-bytes* stream)
  (write-u16 (length *phoneme-order*) stream)
  (write-u16 (length *vowel-order*) stream)
  (write-u16 (length *consonant-order*) stream)
  (write-u16 2 stream)
  (write-u32 (voice-sample-rate voice) stream)
  (write-u16 (voice-base-pitch voice) stream)
  (write-u8 (logand (voice-pitch-declination voice) #xff) stream)
  (write-u8 (voice-stress-peak voice) stream)
  (write-u8 (logand (voice-final-statement voice) #xff) stream)
  (write-u8 (logand (voice-final-question voice) #xff) stream)
  (write-u16 (voice-comma-pause voice) stream)
  (write-u16 (voice-sentence-pause voice) stream)
  (write-u16 (voice-frame-ms voice) stream)
  (write-u16 1000 stream)
  (loop repeat (- *voice-header-bytes* 34)
        do (write-u8 0 stream)))

(defun read-voice-header (stream)
  "Read a voice header from STREAM and return its properties as a plist."
  (let ((magic (read-ascii stream 4)))
    (unless (string= magic *voice-magic*)
      (error 'voice-format-error :path stream :message "Bad magic."))
    (let ((version (read-u16 stream))
          (header-bytes (read-u16 stream)))
      (unless (and (= version *voice-version*)
                   (= header-bytes *voice-header-bytes*))
        (error 'voice-format-error :path stream :message "Unsupported version."))
      (let ((phoneme-count (read-u16 stream))
            (vowel-count (read-u16 stream))
            (consonant-count (read-u16 stream))
            (direction-count (read-u16 stream)))
        (unless (and (= phoneme-count (length *phoneme-order*))
                     (= vowel-count (length *vowel-order*))
                     (= consonant-count (length *consonant-order*))
                     (= direction-count 2))
          (error 'voice-format-error :path stream
                 :message "The phoneme inventory does not match."))
        (let ((sample-rate (read-u32 stream))
              (base-pitch (read-u16 stream))
              (pitch-declination (read-u8 stream))
              (stress-peak (read-u8 stream))
              (final-statement (read-u8 stream))
              (final-question (read-u8 stream))
              (comma-pause (read-u16 stream))
              (sentence-pause (read-u16 stream))
              (frame-ms (read-u16 stream)))
          (read-u16 stream)
          (loop repeat (- header-bytes 34) do (read-u8 stream))
          (list :sample-rate sample-rate :base-pitch base-pitch
                :pitch-declination (if (logbitp 7 pitch-declination)
                                       (- pitch-declination 256) pitch-declination)
                :stress-peak stress-peak
                :final-statement (if (logbitp 7 final-statement)
                                     (- final-statement 256) final-statement)
                :final-question (if (logbitp 7 final-question)
                                    (- final-question 256) final-question)
                :comma-pause comma-pause :sentence-pause sentence-pause
                :frame-ms frame-ms))))))

(defun save-voice (voice path)
  "Write VOICE and its optional same-basename sidecars without replacing unrelated profiles."
  (let* ((target (merge-pathnames path))
         (sidecar (make-pathname :type "vld" :defaults target))
         (art-path (make-pathname :type "vla" :defaults target))
         (facet-path (make-pathname :type "vlf" :defaults target))
         (bank (voice-detail-bank voice))
         (art (voice-articulation-bank voice))
         (facet (voice-facet-bank voice))
         (existing (probe-file sidecar))
         (art-existing (probe-file art-path))
         (facet-existing (probe-file facet-path))
         (created nil) (art-created nil) (facet-created nil)
         (committed nil))
    (when bank (validate-detail-bank bank sidecar))
    (when (and existing (or (null bank) (not (equal bank (load-detail-bank sidecar)))))
      (error 'voice-format-error :path sidecar :message "Existing sidecar does not match voice."))
    (when (and art-existing (or (null art) (not (equalp art (load-articulation art-path)))))
      (error 'voice-format-error :path art-path :message "Existing articulation sidecar does not match voice."))
    (when (and facet-existing (or (null facet) (not (equalp facet (load-facet facet-path)))))
      (error 'voice-format-error :path facet-path :message "Existing facet sidecar does not match voice."))
    (uiop:with-temporary-file (:stream stream :pathname staged
                               :directory (uiop:pathname-directory-pathname target)
                               :element-type '(unsigned-byte 8))
      (write-voice-header voice stream)
      (dolist (name *phoneme-order*)
        (write-phoneme-record (voice-phoneme voice name) stream))
      (dolist (direction '(:onset :coda))
        (loop for vowel-index below (length *vowel-order*)
              do (loop for consonant-index below (length *consonant-order*)
                       do (write-edge-record
                           (gethash (edge-key direction vowel-index consonant-index)
                                    (voice-edges voice)) stream))))
      :close-stream
      (unwind-protect
           (progn
             (when (and bank (not existing))
               (with-open-file (detail-stream sidecar :direction :output
                                              :if-exists :error :if-does-not-exist :create
                                              :element-type '(unsigned-byte 8))
                 (setf created t)
                 (write-detail-bank bank detail-stream)))
            (when (and art (not art-existing))
              (with-open-file (art-stream art-path :direction :output :if-exists :error
                                                  :if-does-not-exist :create :element-type '(unsigned-byte 8))
                (setf art-created t)
                (write-articulation art art-stream)))
            (when (and art-created (not (equalp art (load-articulation art-path))))
              (error 'voice-format-error :path art-path :message "Invalid articulation bank."))
             (when (and facet (not facet-existing))
               (with-open-file (facet-stream facet-path :direction :output :if-exists :error
                                                     :if-does-not-exist :create :element-type '(unsigned-byte 8))
                 (setf facet-created t)
                 (write-facet facet facet-stream)))
             (when (and facet-created (not (equalp facet (load-facet facet-path))))
               (error 'voice-format-error :path facet-path :message "Invalid facet bank."))
             (uiop:rename-file-overwriting-target staged target)
             (setf committed t))
        (when (and created (not committed)) (delete-file sidecar))
        (when (and art-created (not committed)) (delete-file art-path))
        (when (and facet-created (not committed)) (delete-file facet-path))))
    (truename target)))

(defun load-voice (path)
  "Read a VLV1 voice and its optional same-basename sidecars."
  (with-open-file (stream path :direction :input
                          :element-type '(unsigned-byte 8))
    (let ((properties (read-voice-header stream))
          (phonemes (make-hash-table :test #'equal))
          (edges (make-hash-table :test #'equal)))
      (dolist (name *phoneme-order*)
        (setf (gethash name phonemes) (read-phoneme-record name stream)))
      (dolist (direction '(:onset :coda))
        (loop for vowel-index below (length *vowel-order*)
              do (loop for consonant-index below (length *consonant-order*)
                       do (setf (gethash (edge-key direction vowel-index
                                                       consonant-index)
                                         edges)
                                (read-edge-record stream)))))
      (unless (null (read-byte stream nil nil))
        (error 'voice-format-error :path path :message "Trailing data."))
      (let ((sidecar (make-pathname :type "vld" :defaults path))
            (art-path (make-pathname :type "vla" :defaults path))
            (facet-path (make-pathname :type "vlf" :defaults path)))
        (apply #'make-voice :phonemes phonemes :edges edges
               :detail-bank (when (probe-file sidecar) (load-detail-bank sidecar))
               :articulation-bank (when (probe-file art-path) (load-articulation art-path))
               :facet-bank (when (probe-file facet-path) (load-facet facet-path))
               properties)))))

(defun default-voice ()
  "Return the built-in voice, loading the bundled binary when available."
  (or *default-voice*
      (setf *default-voice*
            (let ((path (asdf:system-relative-pathname "voicelith"
                                                       "voice/robot.vlv")))
              (if (probe-file path)
                  (load-voice path)
                  (make-default-voice))))))
