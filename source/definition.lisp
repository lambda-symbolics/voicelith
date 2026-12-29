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

(defparameter *phrase-intonation*
  #(#(-21 -12 3 18 21 12 -6 -23 -31 -29 -17 0 10 5 -14 -35 -46)
    #(-17 -8 3 11 12 3 -12 -25 -32 -31 -23 -13 -6 -6 -9 -12 -12)
    #(0 1 4 11 22 37 52 63 67 64 54 37 18 5 1 0 0)
    #(0 -2 -5 -6 -5 -1 6 16 28 42 57 71 83 92 99 103 104)))

(defun phrase-curve (kind position)
  "Interpolate five-cent contour knots."
  (let* ((knots (aref *phrase-intonation* kind))
         (x (* 16.0 (clamp position 0.0 1.0)))
         (j (min 15 (floor x))))
    (* 5.0 (definition-mix (aref knots j) (aref knots (1+ j)) (- x j)))))

(defun phrase-prosody-span (tokens frames spans voice)
  "Place a single phrase contour over voiced frames and stressed vowels."
  (let* ((vowels (remove-if-not (lambda (row) (vowel-phoneme-name-p (second row))) spans))
         (first (position-if #'plusp frames :key #'syn-frame-voicing))
         (last (position-if #'plusp frames :key #'syn-frame-voicing :from-end t))
         (question (and (plusp (length tokens))
                        (eq (token-boundary (aref tokens (1- (length tokens)))) :question)))
         (base (* (sqrt 2f0) (voice-base-pitch voice))))
    (when (and first vowels)
      (let* ((terminal (first (last vowels)))
             (rise-start (max first (- last 58) (- (third terminal) 5)))
             (n (float (max 1 (- last first)) 1f0)))
        (loop for f across frames for i from 0
              for u = (/ (- i first) n)
              for arch = (phrase-curve (if question 1 0) u)
              for lift = (if question (phrase-curve 3 (/ (- i rise-start) (max 1.0 (- last rise-start)))) 0.0)
              for accent = (loop for vowel in vowels for (index nil start stop) = vowel
                                 for stress = (token-stress (aref tokens index))
                                 for focus = (if (eq vowel terminal) (if question 0.0 0.65) 1.0)
                                 for center = (+ start (* 0.58 (- stop start)))
                                 for radius = (+ 14.0 (* 0.57 (- stop start)))
                                 maximize (* focus (case stress (1 1.0) (2 0.5) (otherwise 0.0))
                                             (phrase-curve 2 (+ 0.5 (/ (- i center) (* 2.0 radius))))))
              do (setf (syn-frame-f0 f) (* base (expt 2f0 (/ (+ arch lift accent) 1200.0)))))))))

(defun phrase-prosody (tokens frames spans voice)
  "Apply separate contours to phrases ending in sentence punctuation."
  (loop with start = 0
        for index below (length tokens)
        for boundary = (token-boundary (aref tokens index))
        when (or (member boundary '(:sentence :question))
                 (= index (1- (length tokens))))
          do (let* ((frame-start (third (nth start spans)))
                    (frame-end (if (< (1+ index) (length tokens))
                                   (third (nth (1+ index) spans))
                                   (length frames)))
                    (phrase-spans
                      (loop for row in (subseq spans start (1+ index))
                            collect (list (- (first row) start) (second row)
                                          (- (third row) frame-start)
                                          (- (fourth row) frame-start)))))
               (phrase-prosody-span (subseq tokens start (1+ index))
                                    (subseq frames frame-start frame-end)
                                    phrase-spans voice)
               (setf start (1+ index)))))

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
      (unless (<= start attack stop end)
        (error 'frontend-error :message "Invalid consonant definition span."))
      (loop for j from start below stop for frame = (aref frames j)
            do (setf (syn-frame-voicing frame) (* scale (syn-frame-voicing frame)))
               (when (>= j attack) (setf (syn-frame-noise frame) 0.0f0)))
      (when (< attack stop)
        (list :noise (* samples-per-frame attack) (* samples-per-frame stop) row)))))

(defun definition-jobs (tokens frames spans bank voice samples-per-frame)
  "Apply profiles, preserving the selected vowel contexts and unstressed AH."
  (remove nil (loop for span in spans for (i name) = span
        for token = (aref tokens i)
        for next = (when (< (1+ i) (length tokens)) (aref tokens (1+ i)))
        for vowel = (assoc name (first bank) :test #'equal)
        for consonant = (assoc name (second bank) :test #'equal)
        when (and vowel (not (vowel-context-row token next))
                  (not (and (equal name "AH") (eql (token-stress token) 0))))
          collect (definition-vowel frames tokens span vowel voice samples-per-frame)
        else when consonant
          collect (definition-consonant frames span consonant voice samples-per-frame))))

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

(defvar *art-model*)
(defvar *facet-model*)
(defun render-definition (tokens voice sample-rate)
  "Render TOKENS using VOICE and its associated definition bank."
  (let* ((*art-model* (voice-articulation-bank voice))
         (*facet-model* (voice-facet-bank voice))
         (token-vector (coerce tokens 'vector))
         (basic (coerce (build-syn-frames tokens voice) 'vector))
         (samples-per-frame (max 1 (round (* sample-rate (voice-frame-ms voice) 0.001))))
         (basic-spans (definition-spans token-vector basic voice)))
    (multiple-value-bind (frames spans)
        (if *art-model* (art-pace token-vector basic basic-spans voice) (values basic basic-spans))
      (let* ((jobs (definition-jobs token-vector frames spans (voice-detail-bank voice) voice samples-per-frame))
             (sibs (sibilant-spans frames)))
        (when *art-model* (art-focus token-vector frames spans jobs voice))
        (phrase-prosody token-vector frames spans voice)
        (when *facet-model*
          (facet-shape :frames frames :tokens token-vector :spans spans :jobs jobs :voice voice))
        (let ((audio (if sibs (render-sibilants-raw frames samples-per-frame sample-rate sibs)
                         (render-raw-frames frames samples-per-frame sample-rate))))
          (when jobs
            (multiple-value-bind (tone noise) (definition-excitation frames samples-per-frame sample-rate)
              (dolist (job jobs)
                (definition-filter audio (if (eq (first job) :tone) tone noise) job sample-rate frames samples-per-frame))))
          (finish-samples audio sample-rate)
          (values audio sample-rate))))))
