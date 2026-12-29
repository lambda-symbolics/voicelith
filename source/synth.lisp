(in-package #:voicelith)

(defconstant +syn-pi+ 3.14159265358979323846f0)

(defstruct (syn-frame
             (:constructor make-syn-frame
               (&key formants bandwidths gains voicing noise noise-low noise-high
                      f0 amplitude notch sibilant)))
  "One set of synthesis parameters at a five-millisecond frame boundary."
  (formants (vector 500.0f0 1500.0f0 2500.0f0) :type vector)
  (bandwidths (vector 80.0f0 100.0f0 150.0f0) :type vector)
  (gains (vector 1.0f0 0.5f0 0.25f0) :type vector)
  (voicing 0.0f0 :type number)
  (noise 0.0f0 :type number)
  (noise-low 0.0f0 :type number)
  (noise-high 0.0f0 :type number)
  (sibilant nil)
  (f0 122.0f0 :type number)
  (amplitude 1.0f0 :type number)
  (notch 0.0f0 :type number))

(defun float-vector (values)
  "Convert VALUES to a vector of single floats."
  (map 'vector (lambda (value) (coerce value 'single-float)) values))

(defun db->linear (db)
  "Convert decibels DB to an amplitude ratio."
  (if (<= db -60)
      0.0f0
      (coerce (expt 10.0f0 (/ (coerce db 'single-float) 20.0f0))
              'single-float)))

(defun clone-syn-frame (frame)
  "Copy FRAME, including its mutable parameter vectors."
  (make-syn-frame
   :formants (copy-seq (syn-frame-formants frame))
   :bandwidths (copy-seq (syn-frame-bandwidths frame))
   :gains (copy-seq (syn-frame-gains frame))
   :voicing (syn-frame-voicing frame)
   :noise (syn-frame-noise frame)
   :noise-low (syn-frame-noise-low frame)
   :noise-high (syn-frame-noise-high frame)
   :f0 (syn-frame-f0 frame)
   :amplitude (syn-frame-amplitude frame)
   :notch (syn-frame-notch frame)
   :sibilant (syn-frame-sibilant frame)))

(defun interpolate-syn-frame (left right amount)
  "Interpolate between LEFT and RIGHT by AMOUNT."
  (let ((result (clone-syn-frame left)))
    (loop for index below 3
          do (setf (aref (syn-frame-formants result) index)
                   (+ (aref (syn-frame-formants left) index)
                      (* amount (- (aref (syn-frame-formants right) index)
                                   (aref (syn-frame-formants left) index))))
                   (aref (syn-frame-bandwidths result) index)
                   (+ (aref (syn-frame-bandwidths left) index)
                      (* amount (- (aref (syn-frame-bandwidths right) index)
                                   (aref (syn-frame-bandwidths left) index))))
                   (aref (syn-frame-gains result) index)
                   (+ (aref (syn-frame-gains left) index)
                      (* amount (- (aref (syn-frame-gains right) index)
                                   (aref (syn-frame-gains left) index))))))
    (setf (syn-frame-voicing result)
          (+ (syn-frame-voicing left)
             (* amount (- (syn-frame-voicing right) (syn-frame-voicing left))))
          (syn-frame-noise result)
          (+ (syn-frame-noise left)
             (* amount (- (syn-frame-noise right) (syn-frame-noise left))))
          (syn-frame-noise-low result)
          (+ (syn-frame-noise-low left)
             (* amount (- (syn-frame-noise-low right) (syn-frame-noise-low left))))
          (syn-frame-noise-high result)
          (+ (syn-frame-noise-high left)
             (* amount (- (syn-frame-noise-high right) (syn-frame-noise-high left))))
          (syn-frame-f0 result)
          (+ (syn-frame-f0 left)
             (* amount (- (syn-frame-f0 right) (syn-frame-f0 left))))
          (syn-frame-amplitude result)
          (+ (syn-frame-amplitude left)
             (* amount (- (syn-frame-amplitude right) (syn-frame-amplitude left))))
          (syn-frame-notch result)
          (+ (syn-frame-notch left)
             (* amount (- (syn-frame-notch right) (syn-frame-notch left)))))
    result))

(defun frame-from-phoneme (phoneme &key end)
  "Convert PHONEME to a synthesis frame, optionally using its end targets."
  (let ((formants (if end
                      (or (phoneme-end-formants phoneme)
                          (phoneme-formants phoneme))
                      (phoneme-formants phoneme))))
    (make-syn-frame
     :formants (float-vector formants)
     :bandwidths (float-vector (phoneme-bandwidths phoneme))
     :gains (map 'vector #'db->linear (phoneme-gains phoneme))
     :voicing (db->linear (phoneme-voice-db phoneme))
     :noise (db->linear (phoneme-noise-db phoneme))
     :noise-low (coerce (phoneme-noise-low phoneme) 'single-float)
     :noise-high (coerce (phoneme-noise-high phoneme) 'single-float)
     :notch (coerce (phoneme-notch phoneme) 'single-float))))

(defun silent-syn-frame ()
  "Return a frame with no source or noise."
  (make-syn-frame :formants (vector 500.0f0 1500.0f0 2500.0f0)
                  :gains (vector 0.0f0 0.0f0 0.0f0)
                  :voicing 0.0f0 :noise 0.0f0
                  :noise-low 0.0f0 :noise-high 0.0f0 :notch 0.0f0))

(defun smoothstep (value)
  "Return a smooth zero-to-one interpolation for VALUE."
  (* value value (- 3.0f0 (* 2.0f0 value))))

(defun segment-envelope (kind elapsed remaining)
  "Return an amplitude envelope for a segment."
  (case kind
    (:silence 0.0f0)
    (:burst (* (min 1.0f0 (/ (max 0.0f0 elapsed) 1.0f0))
               (exp (- (/ (max 0.0f0 elapsed) 18.0f0)))))
    (:soft (max 0.0f0
                (min 1.0f0
                     (/ (max 0.0f0 elapsed) 5.0f0)
                     (/ (max 0.0f0 remaining) 5.0f0))))
    (otherwise 1.0f0)))

(defun emit-segment (reverse-frames start end duration-ms frame-ms envelope
                     &key smooth)
  "Add one segment to REVERSE-FRAMES and return the updated list."
  (let ((count (round (/ (max 0 duration-ms) frame-ms))))
    (when (plusp count)
      (loop for index below count
            for position = (/ (coerce index 'single-float)
                              (max 1 (1- count)))
            for shaped = (if smooth (smoothstep position) position)
            for frame = (interpolate-syn-frame start end shaped)
            for elapsed = (* index frame-ms)
            for remaining = (- duration-ms elapsed)
            do (setf (syn-frame-amplitude frame)
                     (* (syn-frame-amplitude frame)
                        (segment-envelope envelope elapsed remaining)))
               (push frame reverse-frames))))
  reverse-frames)

(defun normalize-formants (values sample-rate)
  "Keep formants ordered and inside the usable band for SAMPLE-RATE."
  (let* ((nyquist (/ (coerce sample-rate 'single-float) 2.0f0))
         (f3 (clamp (aref values 2) 300.0f0 (max 300.0f0 (- nyquist 100.0f0))))
         (f2 (clamp (aref values 1) 150.0f0 (max 150.0f0 (- f3 80.0f0))))
         (f1 (clamp (aref values 0) 50.0f0 (max 50.0f0 (- f2 80.0f0)))))
    (vector (coerce f1 'single-float)
            (coerce f2 'single-float)
            (coerce f3 'single-float))))

(defun token-phoneme (token voice)
  "Return the phoneme for TOKEN or signal a typed frontend error."
  (or (voice-phoneme voice (token-name token))
      (error 'unknown-phoneme-error
             :name (token-name token)
             :message (format nil "Unknown phoneme ~S." (token-name token)))))

(defun vowel-token-p (token voice)
  "Return true when TOKEN is a vowel in VOICE."
  (eq (phoneme-kind (token-phoneme token voice)) :vowel))

(defun consonant-token-p (token voice)
  "Return true when TOKEN can condition an adjacent vowel edge."
  (let ((kind (phoneme-kind (token-phoneme token voice))))
    (not (member kind '(:vowel :silence)))))

(defparameter *vowel-contexts*
  '(("UH" "L" #(490 1230 2370) #(0 -2 -12) 85)
    ("UW" "L" #(280 800 2230) #(-3 -4 -12) 155)
    ("AA" "T" #(760 1250 2460) #(0 -2 -11) 110)
    ("AO" "T" #(500 810 2370) #(-2 -4 -12) 150)))

(defun vowel-context-row (token next)
  (when (and next (eq (token-boundary token) :none))
    (find-if (lambda (row) (and (string= (token-name token) (first row))
                                (string= (token-name next) (second row))))
             *vowel-contexts*)))

(defun contextual-phoneme (tokens index voice)
  (let* ((token (aref tokens index))
         (phone (token-phoneme token voice))
         (next (when (< (1+ index) (length tokens)) (aref tokens (1+ index))))
         (previous (when (plusp index) (aref tokens (1- index))))
         (row (vowel-context-row token next)))
    (cond (row
           (let ((copy (copy-phoneme phone)))
             (setf (phoneme-formants copy) (third row)
                   (phoneme-end-formants copy) (third row)
                   (phoneme-gains copy) (fourth row)
                   (phoneme-duration copy) (fifth row))
             copy))
          ((and previous (eq (token-boundary previous) :none)
                (string= (token-name token) "ER")
                (member (token-name previous) '("SH" "CH") :test #'string=))
           (let ((copy (copy-phoneme phone)))
             (incf (phoneme-duration copy) 25)
             copy))
          (t phone))))

(defun contextual-token (tokens index)
  (let ((token (aref tokens index)))
    (if (and (plusp index) (string= (token-name token) "L")
             (vowel-context-row (aref tokens (1- index)) token))
        (let ((copy (copy-token token))) (setf (token-name copy) "LL") copy)
        token)))

(defun adjacent-vowel (tokens index voice direction)
  "Find the nearest vowel before or after INDEX."
  (let ((length (length tokens)))
    (if (eq direction :previous)
        (loop for cursor downfrom (1- index) to 0
              for token = (aref tokens cursor)
              when (vowel-token-p token voice)
                return (contextual-phoneme tokens cursor voice))
        (loop for cursor from (1+ index) below length
              for token = (aref tokens cursor)
              when (vowel-token-p token voice)
                return (contextual-phoneme tokens cursor voice)))))

(defun final-vowel-p (tokens index voice)
  "Return true when no vowel follows INDEX."
  (null (adjacent-vowel tokens index voice :next)))

(defun token-f0 (token voice)
  "Return the local fundamental frequency for TOKEN."
  (+ (coerce (voice-base-pitch voice) 'single-float)
     (case (token-stress token)
       (1 (coerce (voice-stress-peak voice) 'single-float))
       (2 (coerce (/ (voice-stress-peak voice) 2) 'single-float))
       (otherwise 0.0f0))))

(defun vowel-duration (token phoneme finalp)
  "Apply stress and final lengthening to a vowel duration."
  (let* ((stress (token-stress token))
         (factor (case stress
                   (1 1.0f0)
                   (2 0.90f0)
                   (otherwise (if (string= (phoneme-name phoneme) "AX")
                                  0.55f0 0.74f0))))
         (duration (* (phoneme-duration phoneme) factor)))
    (when finalp
      (setf duration (* duration 1.18f0)))
    (max 45 (round duration))))

(defun edge-frame (base vowel-token consonant-token direction voice sample-rate
                   &optional contextual-phoneme same-word-p)
  "Apply the appropriate consonant edge to a copy of BASE."
  (let ((edge (cond
                ((and same-word-p (string= (token-name vowel-token) "ER")
                      (eq direction :onset)
                      (member (token-name consonant-token) '("SH" "CH") :test #'string=))
                 (make-edge :offsets #(-10 26 37)))
                ((and same-word-p (string= (token-name vowel-token) "ER")
                      (eq direction :coda) (string= (token-name consonant-token) "CH"))
                 (make-edge :offsets #(-17 29 32)))
                (contextual-phoneme
                 (make-edge-for contextual-phoneme (token-phoneme consonant-token voice) direction))
                (t (voice-edge voice direction (token-name vowel-token)
                               (token-name consonant-token)))))
        (result (clone-syn-frame base)))
    (when edge
      (let ((source (syn-frame-formants base))
            (offsets (edge-offsets edge)))
        (setf (syn-frame-formants result)
              (normalize-formants
               (vector (+ (aref source 0) (* 10 (aref offsets 0)))
                       (+ (aref source 1) (* 10 (aref offsets 1)))
                       (+ (aref source 2) (* 10 (aref offsets 2))))
               sample-rate))))
    result))

(defun set-frame-f0 (frame value)
  "Set FRAME's fundamental frequency and return FRAME."
  (setf (syn-frame-f0 frame) (coerce value 'single-float))
  frame)

(defun emit-vowel (reverse-frames token phoneme previous next finalp voice &optional contextualp previous-same-word-p)
  "Emit a vowel with onset, nucleus and coda transitions."
  (let* ((sample-rate (voice-sample-rate voice))
         (frame-ms (voice-frame-ms voice))
         (duration (vowel-duration token phoneme finalp))
         (edge-ms (min 35 (max frame-ms (round (/ duration 4)))))
         (middle-ms (max frame-ms (- duration (* 2 edge-ms))))
         (f0 (token-f0 token voice))
         (nucleus-start (set-frame-f0 (frame-from-phoneme phoneme) f0))
         (nucleus-end (set-frame-f0 (frame-from-phoneme phoneme :end t) f0))
         (start (if (and previous (consonant-token-p previous voice))
                     (edge-frame nucleus-start token previous :onset voice sample-rate
                                 (when contextualp phoneme) previous-same-word-p)
                    (clone-syn-frame nucleus-start)))
         (end (if (and next (consonant-token-p next voice))
                   (edge-frame nucleus-end token next :coda voice sample-rate
                               (when contextualp phoneme) (eq (token-boundary token) :none))
                    (clone-syn-frame nucleus-end))))
    (setf reverse-frames
          (emit-segment reverse-frames start nucleus-start edge-ms frame-ms :tone))
    (setf reverse-frames
          (emit-segment reverse-frames nucleus-start nucleus-end
                        middle-ms frame-ms :tone :smooth t))
    (setf reverse-frames
          (emit-segment reverse-frames nucleus-end end edge-ms frame-ms :tone))
    reverse-frames))

(defun emit-stop (reverse-frames token phoneme previous next next-vowel voice)
  "Emit closure, burst and any aspiration for a stop."
  (declare (ignore token))
  (let* ((frame-ms (voice-frame-ms voice))
         (name (phoneme-name phoneme))
         (closure (phoneme-closure phoneme))
         (burst (max 1 (phoneme-burst phoneme)))
         (vot (phoneme-vot phoneme))
         (base (frame-from-phoneme phoneme))
         (f0 (voice-base-pitch voice)))
    (when (and previous (string= (token-name previous) "S")
               (member name '("P" "T" "K") :test #'string=))
      (setf vot (case (char name 0)
                  (#\P 15) (#\T 20) (#\K 25) (otherwise vot))))
    (set-frame-f0 base f0)
      (let ((closure-frame (clone-syn-frame base)))
      (setf (syn-frame-noise closure-frame) 0.0f0)
      (if (and (member name '("B" "D" "G") :test #'string=)
               next-vowel)
          (setf (syn-frame-voicing closure-frame)
                (* 0.35f0 (syn-frame-voicing closure-frame)))
          (setf (syn-frame-voicing closure-frame) 0.0f0))
      (setf reverse-frames
            (emit-segment reverse-frames closure-frame closure-frame
                          closure frame-ms
                          (if (plusp (syn-frame-voicing closure-frame))
                              :tone :silence))))
    (let ((burst-frame (clone-syn-frame base)))
      (setf (syn-frame-voicing burst-frame) 0.0f0)
      (setf reverse-frames
            (emit-segment reverse-frames burst-frame burst-frame
                          burst frame-ms :burst)))
    (when (and next next-vowel (> vot burst)
               (vowel-token-p next voice))
      (let ((aspiration (frame-from-phoneme next-vowel)))
        (set-frame-f0 aspiration f0)
        (setf (syn-frame-voicing aspiration) 0.0f0
              (syn-frame-noise aspiration) (db->linear -18)
              (syn-frame-noise-low aspiration)
              (* 0.65f0 (aref (phoneme-formants next-vowel) 1))
              (syn-frame-noise-high aspiration)
              (* 1.20f0 (aref (phoneme-formants next-vowel) 2)))
        (setf reverse-frames
              (emit-segment reverse-frames aspiration aspiration
                            (- vot burst) frame-ms :soft))))
    reverse-frames))

(defun emit-sibilant (reverse-frames frame duration frame-ms kind)
  "Emit the selected SH or CH envelope and tag its frames for filtering."
  (setf (syn-frame-noise frame) (db->linear -13)
        (syn-frame-sibilant frame) kind)
  (loop for index below (round (/ duration frame-ms))
        for item = (clone-syn-frame frame)
        do (setf (syn-frame-amplitude item)
                 (if (eq kind :sh)
                     (smoothstep (min 1.0f0 (/ (* index frame-ms) 30.0f0)))
                     (case index (0 1.5f0) (1 1.2f0) (otherwise 1.0f0))))
           (push item reverse-frames))
  reverse-frames)
(defun emit-fricative (reverse-frames phoneme next-vowel voice)
  "Emit a fricative with its noise band and optional voicing."
  (let ((frame (frame-from-phoneme phoneme))
        (frame-ms (voice-frame-ms voice)))
    (set-frame-f0 frame (voice-base-pitch voice))
    (when next-vowel
      (setf (syn-frame-formants frame)
            (float-vector (phoneme-formants next-vowel))))
    (when (string= (phoneme-name phoneme) "HH")
      (setf (syn-frame-noise-low frame)
            (* 0.65f0 (aref (syn-frame-formants frame) 1))
            (syn-frame-noise-high frame)
            (* 1.20f0 (aref (syn-frame-formants frame) 2))))
    (if (string= (phoneme-name phoneme) "SH")
        (emit-sibilant reverse-frames frame (phoneme-duration phoneme) frame-ms :sh)
        (emit-segment reverse-frames frame frame
                      (phoneme-duration phoneme) frame-ms :soft))))

(defun emit-affricate (reverse-frames phoneme voice)
  "Emit an affricate as a closure followed by a fricative."
  (let* ((frame-ms (voice-frame-ms voice))
         (base (set-frame-f0 (frame-from-phoneme phoneme)
                             (voice-base-pitch voice)))
         (closure (clone-syn-frame base)))
    (setf (syn-frame-voicing closure) 0.0f0
          (syn-frame-noise closure) 0.0f0)
    (setf reverse-frames
          (emit-segment reverse-frames closure closure
                        (phoneme-closure phoneme) frame-ms :silence))
    (if (string= (phoneme-name phoneme) "CH")
        (emit-sibilant reverse-frames base 65 frame-ms :ch)
        (emit-segment reverse-frames base base
                      (phoneme-duration phoneme) frame-ms :soft))))

(defun emit-nasal-or-glide (reverse-frames phoneme previous-vowel next-vowel voice)
  "Emit a nasal or glide with short transitions to adjacent vowels."
  (let* ((frame-ms (voice-frame-ms voice))
         (duration (phoneme-duration phoneme))
         (edge-ms (min 12 (max frame-ms (round (/ duration 4)))))
         (middle-ms (max frame-ms (- duration (* 2 edge-ms))))
         (base (set-frame-f0 (frame-from-phoneme phoneme)
                             (voice-base-pitch voice)))
         (start (clone-syn-frame base))
         (end (clone-syn-frame base)))
    (when previous-vowel
      (setf (syn-frame-formants start)
            (float-vector (or (phoneme-end-formants previous-vowel)
                              (phoneme-formants previous-vowel)))))
    (when next-vowel
      (setf (syn-frame-formants end)
            (float-vector (phoneme-formants next-vowel))))
    (setf reverse-frames
          (emit-segment reverse-frames start base edge-ms frame-ms :tone))
    (setf reverse-frames
          (emit-segment reverse-frames base base middle-ms frame-ms :tone))
    (setf reverse-frames
          (emit-segment reverse-frames base end edge-ms frame-ms :tone))
    reverse-frames))

(defun apply-prosody (frames voice final-boundary)
  "Apply declination and the final statement or question pitch ramp."
  (let* ((count (length frames))
         (ramp (min count (max 1 (round (/ 120 (voice-frame-ms voice))))))
         (final-offset (if (eq final-boundary :question)
                           (voice-final-question voice)
                           (voice-final-statement voice))))
    (loop for frame in frames
          for index from 0
          do (incf (syn-frame-f0 frame)
                   (* (voice-pitch-declination voice)
                      (/ (coerce index 'single-float) (max 1 (1- count)))))
             (when (>= index (- count ramp))
               (incf (syn-frame-f0 frame)
                     (* final-offset
                        (/ (coerce (- index (- count ramp)) 'single-float)
                           (max 1 (1- ramp)))))))
    (dolist (frame frames)
      (setf (syn-frame-f0 frame) (* (sqrt 2.0f0) (syn-frame-f0 frame))))
    frames))

(defun build-syn-frames (tokens voice)
  "Convert TOKENS to a chronological list of synthesis frames."
  (let* ((token-vector (coerce tokens 'vector))
         (count (length token-vector))
         (frame-ms (voice-frame-ms voice))
         (reverse-frames '()))
    (unless (plusp count)
      (error 'frontend-error :message "No phonemes were supplied."))
    (loop for index below count
           for token = (contextual-token token-vector index)
           for original-phoneme = (token-phoneme token voice)
           for phoneme = (if (eq (phoneme-kind original-phoneme) :vowel)
                             (contextual-phoneme token-vector index voice)
                             original-phoneme)
           for kind = (phoneme-kind phoneme)
           for previous = (when (> index 0) (contextual-token token-vector (1- index)))
           for next = (when (< (1+ index) count) (contextual-token token-vector (1+ index)))
          for previous-vowel = (adjacent-vowel token-vector index voice :previous)
          for next-vowel = (adjacent-vowel token-vector index voice :next)
          do (cond
               ((eq kind :vowel)
                (setf reverse-frames
                      (emit-vowel reverse-frames token phoneme previous next
                                   (final-vowel-p token-vector index voice) voice
                                   (vowel-context-row token next)
                                   (and previous (eq (token-boundary previous) :none)))))
               ((eq kind :stop)
                (setf reverse-frames
                      (emit-stop reverse-frames token phoneme previous next
                                 next-vowel voice)))
               ((eq kind :fricative)
                (setf reverse-frames
                      (emit-fricative reverse-frames phoneme next-vowel voice)))
               ((eq kind :affricate)
                (setf reverse-frames
                      (emit-affricate reverse-frames phoneme voice)))
               ((member kind '(:nasal :glide))
                (setf reverse-frames
                      (emit-nasal-or-glide reverse-frames phoneme
                                           previous-vowel next-vowel voice)))
               ((eq kind :silence)
                (setf reverse-frames
                      (emit-segment reverse-frames (silent-syn-frame)
                                    (silent-syn-frame)
                                    (phoneme-duration phoneme) frame-ms :silence))))
             (when (member (token-boundary token) '(:comma :sentence :question))
               (let ((pause (if (eq (token-boundary token) :comma)
                                (voice-comma-pause voice)
                                (voice-sentence-pause voice))))
                 (setf reverse-frames
                       (emit-segment reverse-frames (silent-syn-frame)
                                     (silent-syn-frame) pause frame-ms :silence)))))
    (apply-prosody (nreverse reverse-frames) voice
                   (token-boundary (aref token-vector (1- count))))))

(defstruct syn-biquad
  (b0 0.0f0 :type number) (b1 0.0f0 :type number) (b2 0.0f0 :type number)
  (a1 0.0f0 :type number) (a2 0.0f0 :type number)
  (x1 0.0f0 :type number) (x2 0.0f0 :type number)
  (y1 0.0f0 :type number) (y2 0.0f0 :type number))

(defun set-bandpass (filter frequency bandwidth sample-rate)
  "Set FILTER to an RBJ bandpass with the requested center and bandwidth."
  (let* ((nyquist (/ (coerce sample-rate 'single-float) 2.0f0))
         (frequency (clamp (coerce frequency 'single-float)
                           20.0f0 (max 20.0f0 (- nyquist 100.0f0))))
         (bandwidth (clamp (coerce bandwidth 'single-float)
                           20.0f0 (max 20.0f0 nyquist)))
         (q (max 0.05f0 (/ frequency bandwidth)))
         (omega (* 2.0f0 +syn-pi+ (/ frequency (coerce sample-rate 'single-float))))
         (alpha (/ (sin omega) (* 2.0f0 q)))
         (a0 (+ 1.0f0 alpha)))
    (setf (syn-biquad-b0 filter) (/ alpha a0)
          (syn-biquad-b1 filter) 0.0f0
          (syn-biquad-b2 filter) (- (/ alpha a0))
          (syn-biquad-a1 filter) (/ (* -2.0f0 (cos omega)) a0)
          (syn-biquad-a2 filter) (/ (- 1.0f0 alpha) a0))))

(defun set-notch (filter frequency sample-rate)
  "Set FILTER to a narrow notch at FREQUENCY."
  (let* ((nyquist (/ (coerce sample-rate 'single-float) 2.0f0))
         (frequency (clamp (coerce frequency 'single-float)
                           20.0f0 (max 20.0f0 (- nyquist 100.0f0))))
         (omega (* 2.0f0 +syn-pi+ (/ frequency (coerce sample-rate 'single-float))))
         (alpha (/ (sin omega) 16.0f0))
         (a0 (+ 1.0f0 alpha)))
    (setf (syn-biquad-b0 filter) (/ 1.0f0 a0)
          (syn-biquad-b1 filter) (/ (* -2.0f0 (cos omega)) a0)
          (syn-biquad-b2 filter) (/ 1.0f0 a0)
          (syn-biquad-a1 filter) (/ (* -2.0f0 (cos omega)) a0)
          (syn-biquad-a2 filter) (/ (- 1.0f0 alpha) a0))))

(defun process-biquad (filter input)
  "Process INPUT through FILTER and carry its state forward."
  (let ((output (- (+ (* (syn-biquad-b0 filter) input)
                      (* (syn-biquad-b1 filter) (syn-biquad-x1 filter))
                      (* (syn-biquad-b2 filter) (syn-biquad-x2 filter)))
                   (* (syn-biquad-a1 filter) (syn-biquad-y1 filter))
                   (* (syn-biquad-a2 filter) (syn-biquad-y2 filter)))))
    (setf (syn-biquad-x2 filter) (syn-biquad-x1 filter)
          (syn-biquad-x1 filter) input
          (syn-biquad-y2 filter) (syn-biquad-y1 filter)
          (syn-biquad-y1 filter) output)
    output))

(defstruct syn-render-state
  (phase 0.0f0 :type number)
  (noise-state #x12345678 :type integer)
  formants noise notch)

(defun make-render-state ()
  "Create independent filter and oscillator state."
  (make-syn-render-state
   :formants (vector (make-syn-biquad) (make-syn-biquad) (make-syn-biquad))
   :noise (make-syn-biquad) :notch (make-syn-biquad)))

(defparameter *syn-source-table*
  (let ((table (make-array 2048 :element-type 'single-float))
        (peak 0.0f0))
    (loop for index below (length table)
          for phase = (/ (coerce index 'single-float) (length table))
          for value = (loop for harmonic from 1 to 32
                            sum (/ (sin (* 2.0f0 +syn-pi+ harmonic phase))
                                     (expt harmonic 0.17f0)))
          do (setf (aref table index) (coerce value 'single-float)
                   peak (max peak (abs value))))
    (when (plusp peak)
      (loop for index below (length table)
            do (setf (aref table index) (/ (aref table index) peak))))
    table))

(defun source-sample (phase)
  "Read the band-limited robotic source table at PHASE."
  (let* ((position (* (coerce phase 'single-float) (length *syn-source-table*)))
         (index (floor position))
         (fraction (- position index)))
    (+ (* (- 1.0f0 fraction)
          (aref *syn-source-table* (mod index (length *syn-source-table*))))
       (* fraction
          (aref *syn-source-table*
                (mod (1+ index) (length *syn-source-table*)))))))

(defun next-noise (state)
  "Return deterministic white noise and the next LCG state."
  (let ((next (logand (+ (* 1664525 state) 1013904223) #xffffffff)))
    (values (- (/ (coerce next 'single-float) 2147483648.0f0) 1.0f0)
            next)))

(defun update-render-filters (state frame sample-rate)
  "Update all filter coefficients from FRAME."
  (loop for index below 3
        do (set-bandpass (aref (syn-render-state-formants state) index)
                         (aref (syn-frame-formants frame) index)
                         (aref (syn-frame-bandwidths frame) index)
                         sample-rate))
  (let ((low (syn-frame-noise-low frame))
        (high (syn-frame-noise-high frame)))
    (if (and (> low 0.0f0) (> high low))
        (set-bandpass (syn-render-state-noise state)
                      (sqrt (* low high)) (max 100.0f0 (- high low)) sample-rate)
        (set-bandpass (syn-render-state-noise state) 1000.0f0 1000.0f0 sample-rate)))
  (when (> (syn-frame-notch frame) 0.0f0)
    (set-notch (syn-render-state-notch state)
               (syn-frame-notch frame) sample-rate)))

(defun render-pair (left right output offset samples-per-frame state sample-rate)
  "Render one frame interval from LEFT toward RIGHT into OUTPUT."
  (let ((current left))
    (loop for index below samples-per-frame
          for amount = (/ (coerce index 'single-float) samples-per-frame)
          do (when (or (zerop index) (zerop (mod index 16)))
               (setf current (interpolate-syn-frame left right amount))
               (update-render-filters state current sample-rate))
             (let* ((f0 (+ (syn-frame-f0 left)
                           (* amount (- (syn-frame-f0 right)
                                        (syn-frame-f0 left)))))
                    (amplitude (+ (syn-frame-amplitude left)
                                  (* amount (- (syn-frame-amplitude right)
                                               (syn-frame-amplitude left)))))
                    (source (source-sample (syn-render-state-phase state)))
                    (voiced 0.0f0))
               (dotimes (filter-index 3)
                 (let ((filtered (process-biquad
                                  (aref (syn-render-state-formants state) filter-index)
                                  source)))
                   (incf voiced (* (aref (syn-frame-gains current) filter-index)
                                   filtered))))
               (when (> (syn-frame-notch current) 0.0f0)
                 (setf voiced (process-biquad (syn-render-state-notch state) voiced)))
               (multiple-value-bind (white next-state)
                   (next-noise (syn-render-state-noise-state state))
                 (setf (syn-render-state-noise-state state) next-state)
                 (let* ((noise (process-biquad (syn-render-state-noise state) white))
                        (sample (* amplitude
                                     (+ (* 3.0f0 (syn-frame-voicing current) voiced)
                                      (* (syn-frame-noise current) noise)))))
                   (setf (aref output (+ offset index))
                         (if (and (= sample sample) (< (abs sample) 1.0e20))
                             (coerce sample 'single-float) 0.0f0))))
               (setf (syn-render-state-phase state)
                     (let ((phase (+ (syn-render-state-phase state)
                                     (/ f0 (coerce sample-rate 'single-float)))))
                       (if (>= phase 1.0f0) (- phase (floor phase)) phase)))))))

(defun finish-samples (samples sample-rate)
  "Remove DC, apply short edge fades and normalize SAMPLES."
  (let ((length (length samples))
        (mean 0.0f0)
        (peak 0.0f0))
    (when (zerop length)
      (return-from finish-samples samples))
    (loop for sample across samples do (incf mean sample))
    (setf mean (/ mean length))
    (loop for index below length
          do (setf (aref samples index) (- (aref samples index) mean)
                   peak (max peak (abs (aref samples index)))))
    (let ((fade (min (floor length 2) (max 1 (round (* sample-rate 0.005))))))
      (loop for index below fade
            for gain = (/ (coerce index 'single-float) fade)
            do (setf (aref samples index) (* (aref samples index) gain)
                     (aref samples (- length 1 index))
                     (* (aref samples (- length 1 index)) gain))))
    (when (plusp peak)
      (let ((gain (/ 0.85f0 peak)))
        (loop for index below length
              do (setf (aref samples index) (* (aref samples index) gain)))))
    samples))

(defun sibilant-spans (frames)
  "Return tagged frame runs as (kind start end), with END exclusive."
  (loop with i = 0 while (< i (length frames))
        for kind = (syn-frame-sibilant (aref frames i))
        if kind collect (let ((start i))
                          (loop while (and (< i (length frames))
                                           (eq (syn-frame-sibilant (aref frames i)) kind))
                                do (incf i))
                          (list kind start i))
        else do (incf i)))

(defun sibilant-band (kind index count band)
  "Return center, width and relative gain for a sibilant band."
  (let* ((ch (eq kind :ch))
         (x (/ (coerce (clamp index 0 (1- count)) 'single-float) (max 1 (1- count))))
         (late (smoothstep (clamp (/ (- x 0.62f0) 0.38f0) 0.0f0 1.0f0)))
         (release (if ch (max 0.0f0 (- 1.0f0 (* 0.5f0 (max 0 index)))) 0.0f0)))
    (ecase band
      (:primary (values (+ (if ch 2740.0f0 2560.0f0) (* 1000.0f0 release) (* -470.0f0 late))
                        (+ (if ch 900.0f0 760.0f0) (* 900.0f0 release))
                        (* (if ch 1.0197f0 0.99f0) (- 1.0f0 (* 0.5f0 late)))))
      (:upper (values (+ (if ch 4070.0f0 3850.0f0) (* 1050.0f0 release) (* -280.0f0 late))
                      (+ 1100.0f0 (* 750.0f0 release))
                      (* (if ch 0.42f0 0.39f0) (+ 1.0f0 (* 0.24f0 release)) (- 1.0f0 (* 0.85f0 late)))))
      (:low (values (- 1870.0f0 (* 190.0f0 late)) 470.0f0 (* (if ch 0.76f0 0.88f0) late))))))

(defun group-sibilant-spans (spans)
  "Group chronological SPANS so their extended endpoints do not overlap."
  (let ((groups nil))
    (dolist (span spans)
      (let ((group (find-if (lambda (item)
                              (< (1+ (third (first item))) (second span)))
                            groups)))
        (if group
            (push span (car (member group groups :test #'eq)))
            (push (list span) groups))))
    (mapcar #'nreverse (nreverse groups))))
(defun sibilant-band-frames (frames spans band)
  "Copy FRAMES into an isolated, unvoiced sibilant noise path."
  (let ((copy (map 'vector #'clone-syn-frame frames)))
    (loop for frame across copy
          do (setf (syn-frame-voicing frame) 0.0f0
                   (syn-frame-noise frame) 0.0f0))
    (dolist (span spans)
      (destructuring-bind (kind start end) span
        (loop for i from (max 0 (1- start)) to (min (1- (length copy)) end)
              for frame = (aref copy i)
              for active = (<= start i (1- end))
              ;; Each group has disjoint extended ranges, even at tagged edges.
                do (multiple-value-bind (center width gain)
                       (sibilant-band kind (- i start) (- end start) band)
                     (let ((mid (sqrt (+ (* center center) (* 0.25f0 width width)))))
                       (setf (syn-frame-noise-low frame) (- mid (* 0.5f0 width))
                             (syn-frame-noise-high frame) (+ mid (* 0.5f0 width)))
                       (when active
                         (setf (syn-frame-noise frame)
                               (* gain (syn-frame-noise (aref frames i))))))))))
    copy))

(defun render-raw-frames (frames samples-per-frame sample-rate)
  (let* ((count (length frames))
         (output (make-array (* count samples-per-frame) :element-type 'single-float :initial-element 0.0f0))
         (state (make-render-state)))
    (loop for index below count
          do (render-pair (aref frames index) (aref frames (min (1+ index) (1- count)))
                          output (* index samples-per-frame) samples-per-frame state sample-rate))
    output))

(defun render-sibilants-raw (frame-vector samples-per-frame sample-rate spans)
  "Render ordinary sound and isolated sibilant noise paths with shared excitation."
  (let ((ordinary (map 'vector #'clone-syn-frame frame-vector)))
    (dolist (span spans)
      (loop for i from (second span) below (third span)
            do (setf (syn-frame-noise (aref ordinary i)) 0.0f0)))
    (let ((output (render-raw-frames ordinary samples-per-frame sample-rate)))
      (dolist (group (group-sibilant-spans spans))
        (dolist (band '(:primary :upper :low))
          (let ((samples (render-raw-frames
                          (sibilant-band-frames frame-vector group band)
                          samples-per-frame sample-rate)))
            (loop for i below (length output)
                  do (incf (aref output i) (aref samples i))))))
      output)))

(defun render-syn-frames (frames voice sample-rate)
  "Render FRAMES to a mono single-float sample vector."
  (let* ((frame-vector (coerce frames 'vector))
         (samples-per-frame (max 1 (round (* sample-rate (voice-frame-ms voice) 0.001))))
         (spans (sibilant-spans frame-vector))
         (output (if spans
                     (render-sibilants-raw frame-vector samples-per-frame sample-rate spans)
                     (render-raw-frames frame-vector samples-per-frame sample-rate))))
    (finish-samples output sample-rate)
    (values output sample-rate)))

(defun synthesize (tokens &key (voice (default-voice))
                         (sample-rate (voice-sample-rate voice)))
  "Synthesize TOKENS and return samples and the sample rate as two values."
  (unless (>= sample-rate 8000)
    (error 'voicelith-error))
  (if (or (voice-detail-bank voice) (voice-articulation-bank voice) (voice-facet-bank voice))
      (render-definition tokens voice sample-rate)
      (let* ((token-vector (coerce tokens 'vector))
             (frames (coerce (build-syn-frames tokens voice) 'vector))
             (spans (definition-spans token-vector frames voice)))
        (phrase-prosody token-vector frames spans voice)
        (render-syn-frames frames voice sample-rate))))

(defun synthesize-phonemes (string &key (voice (default-voice))
                                      (sample-rate (voice-sample-rate voice)))
  "Synthesize an ARPAbet STRING."
  (synthesize (parse-phonemes string :voice voice)
              :voice voice :sample-rate sample-rate))

(defun synthesize-text (text &key (voice (default-voice))
                              (sample-rate (voice-sample-rate voice)))
  "Synthesize English TEXT."
  (synthesize (text->phonemes text :voice voice)
              :voice voice :sample-rate sample-rate))
