(in-package #:voicelith)

(defvar *facet-model* nil)

;; VLF1 stores signed-byte matrices for vowels, consonant loci, noise trims and
;; harmonic corrections, in that order.

(defun load-facet (path)
  "Read a VLF1 facet bank."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (unless (and (= (file-length stream) 3190)
                 (string= (read-ascii stream 4) "VLF1"))
      (error 'voice-format-error :path path :message "Invalid facet bank."))
    (loop for count in '(16 25 14 11) for width in '(9 7 6 253)
          collect (coerce (loop repeat count collect
                           (coerce (loop repeat width for byte = (read-u8 stream)
                                         collect (if (< byte 128) byte (- byte 256)))
                                   'vector)) 'vector))))

(defun write-facet (model stream)
  "Write the facet MODEL to STREAM."
  (write-ascii "VLF1" stream 4)
  (dolist (section model)
    (loop for row across section do
      (loop for value across row do (write-u8 value stream)))))

(defun facet-correction (center width pitch)
  "Interpolate the stored correction for the normalized formant frequency and bandwidth."
  (when (<= pitch 0) (return-from facet-correction 0f0))
  (let* ((grid (fourth *facet-model*))
         (x (clamp (- (/ (* 12f0 center) pitch) 12f0) 0f0 252f0))
         (y (clamp (- (/ (* 8f0 width) pitch) 2f0) 0f0 10f0))
         (i (min 251 (floor x))) (j (min 9 (floor y))))
    (flet ((band (n)
             (let ((row (aref grid n)))
               (definition-mix (aref row i) (aref row (1+ i)) (- x i)))))
      (/ (definition-mix (band j) (band (1+ j)) (- y j)) 32f0))))

(defun facet-locus (tokens i)
  "Return the row for a neighboring consonant inside this word."
  (when (<= 0 i (1- (length tokens)))
    (let ((id (position (token-name (aref tokens i)) *phoneme-order* :test #'equal)))
      (when (and id (<= 16 id 40)) (aref (second *facet-model*) (- id 16))))))

(defun facet-draw (centers row distance side)
  "Pull a vowel edge toward the neighboring consonant."
  (when (and row (< distance (aref row (+ 3 side))))
    (let ((weight (* 0.01f0 (aref row (+ 5 side))
                     (definition-ramp (- 1f0 (/ distance (float (aref row (+ 3 side)))))))))
      (dotimes (k 3)
        (setf (aref centers k) (definition-mix (aref centers k) (* 10f0 (1+ k) (aref row k)) weight))))))

(defun facet-segment (&key frames tokens span frame-ms)
  "Shape the vowel trajectory and level the resonances of vowels, nasals and glides."
  (destructuring-bind (i name start end) span
    (let* ((id (position name *phoneme-order* :test #'equal))
           (row (when (< id 16) (aref (first *facet-model*) id)))
           (left (when (and row (plusp i) (eq :none (token-boundary (aref tokens (1- i)))))
                   (facet-locus tokens (1- i))))
           (right (when (and row (eq :none (token-boundary (aref tokens i))))
                    (facet-locus tokens (1+ i)))))
      (when (or row (<= 31 id 37) (= id 40))
        (loop for index from start below end for f = (aref frames index)
              for centers = (copy-seq (syn-frame-formants f))
              for gains = (copy-seq (syn-frame-gains f))
              for pitch = (syn-frame-f0 f)
              for u = (/ (- index start) (float (max 1 (- end start 1))))
              do (when row
                   (dotimes (k 3)
                     (incf (aref centers k) (* 5f0 (definition-mix (aref row k) (aref row (+ k 3)) u))))
                   (facet-draw centers left (* (- index start) frame-ms) 0)
                   (facet-draw centers right (* (- end index 1) frame-ms) 1)
                   (loop for k from 1 to 2 do
                     (setf (aref centers k) (max (+ 180f0 (aref centers (1- k))) (aref centers k)))))
                 (dotimes (k 3)
                   (let ((db (facet-correction (aref centers k) (aref (syn-frame-bandwidths f) k) pitch))
                         (trim (if row (* 0.25f0 (aref row (+ k 6))) 0f0)))
                     (setf (aref gains k) (* (aref gains k) (db->linear (+ trim db))))))
                 (setf (syn-frame-formants f) centers (syn-frame-gains f) gains))))))

(defun facet-noise (job)
  "Apply trims to the early and late noise bands of JOB."
  (let* ((profile (copy-list (fourth job)))
         (id (position (first profile) '("F" "V" "TH" "DH" "S" "Z" "ZH" "JH" "P" "B" "T" "D" "K" "G")
                       :test #'equal)))
    (when id
      (loop for k in '(6 9 12 15 18 21) for trim across (aref (third *facet-model*) id)
            do (incf (nth k profile) (* 0.25f0 trim)))
      (setf (fourth job) profile))))

(defun facet-shape (&key frames tokens spans jobs voice)
  "Apply facet profiles to FRAMES and JOBS."
  (loop for span in spans do
    (facet-segment :frames frames :tokens tokens :span span :frame-ms (voice-frame-ms voice)))
  (loop for job in jobs when (eq (first job) :noise) do (facet-noise job)))
