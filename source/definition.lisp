(in-package #:voicelith)

(defun definition-token-count (tokens i voice)
  "Return the number of frames emitted for token I, excluding pauses."
  (let* ((token (contextual-token tokens i))
         (previous (and (> i 0) (contextual-token tokens (1- i))))
         (next (and (< (1+ i) (length tokens)) (contextual-token tokens (1+ i))))
         (phone (token-phoneme token voice))
         (right (adjacent-vowel tokens i voice :next)))
    (length
     (ecase (phoneme-kind phone)
       (:vowel (emit-vowel nil token (contextual-phoneme tokens i voice) previous next
                           (null right) voice (vowel-context-row token next)
                           (and previous (eq (token-boundary previous) :none))))
       (:stop (emit-stop nil token phone previous next right voice))
       (:fricative (emit-fricative nil phone right voice))
       (:affricate (emit-affricate nil phone voice))
       ((:nasal :glide) (emit-nasal-or-glide nil phone
                                             (adjacent-vowel tokens i voice :previous)
                                             right voice))
       (:silence (make-list (round (/ (phoneme-duration phone) (voice-frame-ms voice)))))))))

(defun definition-spans (tokens frames voice)
  "Map each token onto its half-open interval of synthesis frames."
  (let ((cursor 0) (rows nil) (frame-ms (voice-frame-ms voice)))
    (loop for i below (length tokens)
          for token = (contextual-token tokens i)
          for stop = (+ cursor (definition-token-count tokens i voice))
          for pause = (case (token-boundary token)
                        (:comma (voice-comma-pause voice))
                        ((:sentence :question) (voice-sentence-pause voice))
                        (otherwise 0))
          do (push (list i (token-name token) cursor stop) rows)
             (setf cursor (+ stop (round (/ pause frame-ms)))))
    (unless (= cursor (length frames))
      (error 'frontend-error :message "Definition token spans do not match synthesis frames."))
    (nreverse rows)))

(defun definition-ramp (x)
  (smoothstep (clamp x 0.0f0 1.0f0)))

(defun definition-mix (a b weight)
  (+ a (* weight (- b a))))

(defun definition-vowel (frames tokens span row voice samples-per-frame)
  "Apply two timed vowel targets and return a fourth-resonance job."
  (destructuring-bind (i name start end) span
    (let* ((vowel (copy-phoneme (voice-phoneme voice name)))
           (early (float-vector (subseq row 1 4)))
           (late (float-vector (subseq row 4 7)))
           (width (float-vector (subseq row 7 10)))
           (levels (map 'vector #'db->linear (subseq row 10 13)))
           (a (nth 13 row)) (b (nth 14 row)))
      (setf (phoneme-formants vowel) early (phoneme-end-formants vowel) late)
      (flet ((edge (j direction base)
               (if (and (<= 0 j) (< j (length tokens))
                        (consonant-token-p (contextual-token tokens j) voice))
                   (float-vector (edge-targets vowel (token-phoneme (contextual-token tokens j) voice) direction))
                   base)))
        (let ((onset (edge (1- i) :onset early)) (coda (edge (1+ i) :coda late)))
          (loop for index from start below end
                for frame = (aref frames index)
                for x = (/ (* 100.0f0 (- index start)) (max 1 (- end start 1)))
                do (multiple-value-bind (u v weight)
                       (cond ((< x a) (values onset early (definition-ramp (/ x (min a 22)))))
                             ((< x b) (values early late (definition-ramp (/ (- x a) (- b a)))))
                             (t (values late coda (definition-ramp (/ (- x b) (- 100 b))))))
                     (setf (syn-frame-formants frame)
                           (map 'vector (lambda (p q) (definition-mix p q weight)) u v)
                           (syn-frame-bandwidths frame) width
                           (syn-frame-gains frame) levels)))))
      (list :tone (* samples-per-frame start) (* samples-per-frame end) (nthcdr 15 row)))))

(defun definition-consonant (frames span row voice samples-per-frame)
  "Replace burst or frication noise while retaining aspiration and pitch."
  (destructuring-bind (i name start end) span
    (declare (ignore i))
    (let* ((phone (voice-phoneme voice name))
           (frame-ms (voice-frame-ms voice))
           (attack (+ start (round (/ (phoneme-closure phone) frame-ms))))
           (stop (if (eq (phoneme-kind phone) :stop)
                     (+ attack (round (/ (phoneme-burst phone) frame-ms))) end))
           (scale (db->linear (fourth row))))
      (unless (<= start attack (1- stop) (1- end))
        (error 'frontend-error :message "Invalid consonant definition span."))
      (loop for j from start below stop for frame = (aref frames j)
            do (setf (syn-frame-voicing frame) (* scale (syn-frame-voicing frame)))
               (when (>= j attack) (setf (syn-frame-noise frame) 0.0f0)))
      (list :noise (* samples-per-frame attack) (* samples-per-frame stop) row))))

(defun definition-jobs (tokens frames spans bank voice samples-per-frame)
  "Apply profiles, preserving the selected vowel contexts and unstressed AH."
  (loop for span in spans for (i name) = span
        for token = (aref tokens i)
        for next = (when (< (1+ i) (length tokens)) (aref tokens (1+ i)))
        for vowel = (assoc name (first bank) :test #'equal)
        for consonant = (assoc name (second bank) :test #'equal)
        when (and vowel (not (vowel-context-row token next))
                  (not (and (equal name "AH") (eql (token-stress token) 0))))
          collect (definition-vowel frames tokens span vowel voice samples-per-frame)
        else when consonant
          collect (definition-consonant frames span consonant voice samples-per-frame)))

(defun definition-excitation (frames samples-per-frame sample-rate)
  "Recreate the renderer's phase-locked source and noise samples."
  (let* ((count (length frames)) (seed (syn-render-state-noise-state (make-render-state)))
         (tone (make-array (* count samples-per-frame) :element-type 'single-float))
         (white (make-array (* count samples-per-frame) :element-type 'single-float))
         (phase 0.0f0))
    (loop for i below count for left = (syn-frame-f0 (aref frames i))
          for right = (syn-frame-f0 (aref frames (min (1+ i) (1- count))))
          do (loop for j below samples-per-frame for k = (+ (* samples-per-frame i) j)
                   do (setf (aref tone k) (source-sample phase))
                      (setf (values (aref white k) seed) (next-noise seed))
                      (incf phase (/ (definition-mix left right (/ (coerce j 'single-float) samples-per-frame))
                                     (coerce sample-rate 'single-float)))
                      (when (>= phase 1.0f0) (decf phase 1.0f0))))
    (values tone white)))

(defun definition-tone-level (frames k samples-per-frame stop)
  "Interpolate a vowel's voicing and amplitude without crossing its end."
  (multiple-value-bind (index offset) (floor k samples-per-frame)
    (let* ((left (aref frames index))
           (right (aref frames (min (1+ index) (1- (ceiling stop samples-per-frame)))))
           (amount (/ (coerce offset 'single-float) samples-per-frame))
           (control (/ (coerce (- offset (mod offset 16)) 'single-float) samples-per-frame)))
      (* (definition-mix (syn-frame-amplitude left) (syn-frame-amplitude right) amount)
         (definition-mix (syn-frame-voicing left) (syn-frame-voicing right) control)))))

(defun definition-filter (output source job sample-rate frames samples-per-frame)
  "Add a fourth resonance or three-band consonant using SOURCE."
  (destructuring-bind (type start stop row) job
    (let* ((tone (eq type :tone))
           (filters (loop repeat (if tone 1 3) collect (make-syn-biquad)))
           (gains (make-array (length filters) :element-type 'single-float))
           (early (if tone row (nthcdr 4 row)))
           (late (if tone row (nthcdr 13 row)))
           (attack (* (/ (coerce sample-rate 'single-float) 1000.0f0) (if tone 10 (second row))))
           (release (* (/ (coerce sample-rate 'single-float) 1000.0f0) (if tone 10 (third row))))
           (n (- stop start)))
      (loop for k from start below stop for i from 0
            for blend = (definition-ramp (/ i (float (max 1 (1- n)))))
            for envelope = (* (definition-ramp (/ i attack)) (definition-ramp (/ (- n 1 i) release)))
            do (when (zerop (mod i 16))
                 (loop for filter in filters for index from 0
                       for (c1 w1 g1) on early by #'cdddr for (c2 w2 g2) on late by #'cdddr
                       do (set-bandpass filter (definition-mix c1 c2 blend)
                                        (definition-mix w1 w2 blend) sample-rate)
                          (setf (aref gains index) (definition-mix (db->linear g1) (db->linear g2) blend))))
               (incf (aref output k)
                      (* envelope (if tone (* 3.0f0 (definition-tone-level frames k samples-per-frame stop)) 1.0f0)
                        (loop for filter in filters for gain across gains
                              sum (* gain (process-biquad filter (aref source k))))))))))

(defun render-definition (tokens voice sample-rate)
  "Render TOKENS using VOICE and its associated definition bank."
  (let* ((token-vector (coerce tokens 'vector))
         (frames (coerce (build-syn-frames tokens voice) 'vector))
         (samples-per-frame (max 1 (round (* sample-rate (voice-frame-ms voice) 0.001))))
         (spans (definition-spans token-vector frames voice))
         (jobs (definition-jobs token-vector frames spans (voice-detail-bank voice) voice samples-per-frame))
         (sibs (sibilant-spans frames))
         (audio (if sibs (render-sibilants-raw frames samples-per-frame sample-rate sibs)
                    (render-raw-frames frames samples-per-frame sample-rate))))
    (when jobs
      (multiple-value-bind (tone noise) (definition-excitation frames samples-per-frame sample-rate)
        (dolist (job jobs)
          (definition-filter audio (if (eq (first job) :tone) tone noise) job sample-rate frames samples-per-frame))))
    (finish-samples audio sample-rate)
    (values audio sample-rate)))
