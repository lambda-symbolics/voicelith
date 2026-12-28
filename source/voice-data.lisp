(in-package #:voicelith)

;;; The values below are starting points for a synthetic voice, not measured
;;; speaker data.  The renderer and listening tests determine whether they are
;;; useful.  All frequencies are in Hz and all durations are in milliseconds.

(defparameter *vowel-specs*
  '(("IY" :kind :vowel :duration 110
     :formants #(280 2250 2900) :end-formants #(300 2100 2800)
     :bandwidths #(60 90 140) :gains #(0 -4 -9))
    ("IH" :kind :vowel :duration 85
     :formants #(400 1920 2560) :end-formants #(400 1920 2560)
     :bandwidths #(70 110 160) :gains #(0 -6 -12))
    ("EH" :kind :vowel :duration 100
     :formants #(550 1770 2490) :end-formants #(550 1770 2490)
     :bandwidths #(80 120 170) :gains #(0 -5 -11))
    ("AE" :kind :vowel :duration 125
     :formants #(690 1660 2490) :end-formants #(690 1660 2490)
     :bandwidths #(90 130 180) :gains #(0 -4 -10))
    ("AA" :kind :vowel :duration 125
     :formants #(730 1090 2440) :end-formants #(730 1090 2440)
     :bandwidths #(90 120 170) :gains #(0 -5 -11))
    ("AO" :kind :vowel :duration 120
     :formants #(570 840 2410) :end-formants #(570 840 2410)
     :bandwidths #(80 120 170) :gains #(0 -6 -12))
    ("UH" :kind :vowel :duration 85
     :formants #(450 1030 2380) :end-formants #(450 1030 2380)
     :bandwidths #(70 110 160) :gains #(0 -7 -13))
    ("UW" :kind :vowel :duration 110
     :formants #(310 870 2250) :end-formants #(310 870 2250)
     :bandwidths #(60 100 150) :gains #(0 -5 -11))
    ("AH" :kind :vowel :duration 90
     :formants #(620 1220 2550) :end-formants #(620 1220 2550)
     :bandwidths #(90 130 180) :gains #(0 -6 -12))
    ("AX" :kind :vowel :duration 65
     :formants #(500 1500 2500) :end-formants #(500 1500 2500)
     :bandwidths #(100 150 220) :gains #(0 -10 -16))
    ("ER" :kind :vowel :duration 115
     :formants #(490 1350 1690) :end-formants #(490 1350 1690)
     :bandwidths #(80 120 170) :gains #(0 -5 -4))
    ("EY" :kind :vowel :duration 150
     :formants #(480 1720 2520) :end-formants #(340 2150 2750)
     :bandwidths #(70 110 160) :gains #(0 -5 -11))
    ("AY" :kind :vowel :duration 170
     :formants #(720 1150 2450) :end-formants #(360 2000 2600)
     :bandwidths #(90 130 180) :gains #(0 -4 -10))
    ("AW" :kind :vowel :duration 170
     :formants #(720 1150 2450) :end-formants #(400 900 2350)
     :bandwidths #(90 130 180) :gains #(0 -4 -10))
    ("OW" :kind :vowel :duration 150
     :formants #(500 900 2350) :end-formants #(330 1800 2500)
     :bandwidths #(70 110 160) :gains #(0 -5 -11))
    ("OY" :kind :vowel :duration 170
     :formants #(570 840 2410) :end-formants #(350 1900 2600)
     :bandwidths #(80 120 170) :gains #(0 -4 -10))))

(defparameter *consonant-specs*
  '(("P" :kind :stop :duration 128 :formants #(300 750 2200)
     :bandwidths #(80 120 180) :gains #(-6 -12 -18)
     :voice-db -60 :noise-db -12 :noise-low 500 :noise-high 2600
     :closure 65 :burst 8 :vot 55)
    ("B" :kind :stop :duration 61 :formants #(300 750 2200)
     :bandwidths #(80 120 180) :gains #(-6 -12 -18)
     :voice-db -18 :noise-db -18 :noise-low 500 :noise-high 2600
     :closure 35 :burst 6 :vot 20)
    ("T" :kind :stop :duration 143 :formants #(300 1800 2600)
     :bandwidths #(80 120 180) :gains #(-6 -12 -18)
     :voice-db -60 :noise-db -12 :noise-low 3900 :noise-high 7200
     :closure 70 :burst 8 :vot 65)
    ("D" :kind :stop :duration 61 :formants #(300 1800 2600)
     :bandwidths #(80 120 180) :gains #(-6 -12 -18)
     :voice-db -18 :noise-db -18 :noise-low 3900 :noise-high 7200
     :closure 35 :burst 6 :vot 20)
    ("K" :kind :stop :duration 170 :formants #(300 2000 2800)
     :bandwidths #(80 120 180) :gains #(-6 -12 -18)
     :voice-db -60 :noise-db -12 :noise-low 1500 :noise-high 2700
     :closure 80 :burst 10 :vot 80)
    ("G" :kind :stop :duration 73 :formants #(300 2000 2800)
     :bandwidths #(80 120 180) :gains #(-6 -12 -18)
     :voice-db -18 :noise-db -18 :noise-low 1500 :noise-high 2700
     :closure 40 :burst 8 :vot 25)
    ("F" :kind :fricative :duration 110 :formants #(400 1200 2400)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -60 :noise-db -14 :noise-low 1200 :noise-high 7000)
    ("V" :kind :fricative :duration 75 :formants #(400 1200 2400)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -16 :noise-db -20 :noise-low 1200 :noise-high 7000)
    ("TH" :kind :fricative :duration 105 :formants #(400 1400 2500)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -60 :noise-db -20 :noise-low 1400 :noise-high 7500)
    ("DH" :kind :fricative :duration 70 :formants #(400 1400 2500)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -18 :noise-db -26 :noise-low 1400 :noise-high 7500)
    ("S" :kind :fricative :duration 125 :formants #(400 1800 2600)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -60 :noise-db -10 :noise-low 4200 :noise-high 9500)
    ("Z" :kind :fricative :duration 90 :formants #(400 1800 2600)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -16 :noise-db -18 :noise-low 4200 :noise-high 9500)
    ("SH" :kind :fricative :duration 120 :formants #(400 1800 2500)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -60 :noise-db -12 :noise-low 2200 :noise-high 7500)
    ("ZH" :kind :fricative :duration 85 :formants #(400 1800 2500)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -16 :noise-db -20 :noise-low 2200 :noise-high 7500)
    ("HH" :kind :fricative :duration 70 :formants #(500 1500 2500)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -60 :noise-db -20 :noise-low 500 :noise-high 5000)
    ("M" :kind :nasal :duration 85 :formants #(280 900 2200)
     :bandwidths #(80 180 220) :gains #(0 -13 -18)
     :voice-db -8 :noise-db -60 :notch 800)
    ("N" :kind :nasal :duration 75 :formants #(280 1700 2600)
     :bandwidths #(80 180 220) :gains #(0 -13 -18)
     :voice-db -8 :noise-db -60 :notch 1400)
    ("NG" :kind :nasal :duration 85 :formants #(280 2000 2700)
     :bandwidths #(80 180 220) :gains #(0 -13 -18)
     :voice-db -8 :noise-db -60 :notch 2000)
    ("L" :kind :glide :duration 70 :formants #(360 1300 2700)
     :bandwidths #(70 100 140) :gains #(0 -5 -10)
     :voice-db -4 :noise-db -60)
    ("R" :kind :glide :duration 80 :formants #(420 1200 1600)
     :bandwidths #(70 100 140) :gains #(0 -5 -4)
     :voice-db -4 :noise-db -60)
    ("W" :kind :glide :duration 65 :formants #(300 650 2200)
     :bandwidths #(70 100 140) :gains #(0 -5 -10)
     :voice-db -4 :noise-db -60)
    ("Y" :kind :glide :duration 60 :formants #(280 2200 3000)
     :bandwidths #(70 100 140) :gains #(0 -5 -10)
     :voice-db -4 :noise-db -60)
    ("CH" :kind :affricate :duration 80 :formants #(400 1800 2500)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -60 :noise-db -12 :noise-low 2200 :noise-high 7500
     :closure 45 :burst 5)
    ("JH" :kind :affricate :duration 65 :formants #(400 1800 2500)
     :bandwidths #(100 150 220) :gains #(-8 -14 -20)
     :voice-db -16 :noise-db -20 :noise-low 2200 :noise-high 7500
     :closure 35 :burst 5)))

(defparameter *extra-specs*
  '(("LL" :kind :glide :duration 75 :formants #(410 900 2530)
     :end-formants #(410 900 2530)
     :bandwidths #(70 100 140) :gains #(0 -5 -10)
     :voice-db -4 :noise-db -60)
    ("SIL" :kind :silence :duration 120 :formants #(0 0 0)
     :end-formants #(0 0 0) :bandwidths #(80 100 150)
     :gains #(-60 -60 -60) :voice-db -60 :noise-db -60)))

(setf *vowel-order* (mapcar #'first *vowel-specs*)
      *consonant-order* (mapcar #'first *consonant-specs*)
      *phoneme-order* (append *vowel-order* *consonant-order* '("LL" "SIL")))

(defun clamp (value low high)
  "Limit VALUE to the inclusive range LOW through HIGH."
  (max low (min high value)))

(defun rounded-hz (value)
  "Round VALUE to the nearest ten Hz."
  (* 10 (round (/ value 10))))

(defun edge-targets (vowel consonant direction)
  "Return quantized edge formants for VOWEL, CONSONANT and DIRECTION."
  (let* ((source (if (eq direction :onset)
                     (phoneme-formants vowel)
                     (or (phoneme-end-formants vowel)
                         (phoneme-formants vowel))))
         (v1 (aref source 0))
         (v2 (aref source 1))
         (v3 (aref source 2))
         (name (phoneme-name consonant))
         (e1 (min v1 300))
         (e2 v2)
         (e3 v3))
    (cond
      ((member name '("P" "B" "M") :test #'string=)
       (setf e2 (+ (* 0.6 v2) (* 0.4 750))
             e3 (- v3 180)))
      ((member name '("T" "D" "N") :test #'string=)
       (setf e2 (+ (* 0.45 v2) (* 0.55 1800))
             e3 (+ v3 100)))
      ((member name '("K" "G" "NG") :test #'string=)
       (let ((locus (clamp (+ (* 0.8 v2) 700) 1500 2700)))
         (setf e2 (/ (+ v2 locus) 2)
               e3 (max (+ e2 250) (/ (+ v3 locus) 2)))))
      ((member name '("F" "V") :test #'string=)
       (setf e2 (+ (* 0.8 v2) 150)
             e3 (- v3 90)))
      ((member name '("TH" "DH" "S" "Z") :test #'string=)
       (setf e2 (+ (* 0.725 v2) 495)
             e3 (+ v3 50)))
      ((member name '("SH" "ZH" "CH" "JH") :test #'string=)
       (setf e2 (/ (+ v2 2000) 2))))
    (setf e1 (rounded-hz e1)
          e2 (rounded-hz e2)
          e3 (rounded-hz e3))
    ;; Keep the upper two resonances separated after quantization.  This is
    ;; especially important for ER, whose third formant is unusually low.
    (setf e2 (min e2 (- e3 200))
          e1 (min e1 (- e2 200)))
    (vector (max 0 e1) (max 0 e2) (max 0 e3))))

(defun make-edge-for (vowel consonant direction)
  "Construct one quantized transition record."
  (let* ((source (if (eq direction :onset)
                     (phoneme-formants vowel)
                     (or (phoneme-end-formants vowel)
                         (phoneme-formants vowel))))
         (target (edge-targets vowel consonant direction))
         (offsets (make-array 3)))
    (loop for index below 3
          do (setf (aref offsets index)
                   (clamp (round (/ (- (aref target index)
                                       (aref source index))
                                    10))
                          -120 120)))
    (make-edge :offsets offsets :time 35)))

(defun copy-phoneme-spec (spec)
  "Make an independent phoneme from a SPEC list."
  (let ((phoneme (apply #'make-phoneme :name (first spec) (rest spec))))
    (setf (phoneme-formants phoneme)
          (copy-seq (phoneme-formants phoneme))
          (phoneme-end-formants phoneme)
          (if (phoneme-end-formants phoneme)
              (copy-seq (phoneme-end-formants phoneme))
              (copy-seq (phoneme-formants phoneme)))
          (phoneme-bandwidths phoneme)
          (copy-seq (phoneme-bandwidths phoneme))
          (phoneme-gains phoneme)
          (copy-seq (phoneme-gains phoneme)))
    phoneme))

(defun make-default-voice ()
  "Build the built-in 6,848-byte voice bank in memory."
  (let ((voice (make-voice
                :name "voicelith-robot"
                :sample-rate *default-sample-rate*
                :base-pitch 122
                :pitch-declination -10
                :stress-peak 9
                :final-statement -8
                :final-question 15
                :comma-pause 120
                :sentence-pause 260
                :frame-ms 5)))
    (dolist (spec (append *vowel-specs* *consonant-specs* *extra-specs*))
      (let ((phoneme (copy-phoneme-spec spec)))
        (setf (gethash (phoneme-name phoneme) (voice-phonemes voice))
              phoneme)))
    (dolist (direction '(:onset :coda))
      (loop for vowel-name in *vowel-order*
            for vowel-index from 0
            for vowel = (voice-phoneme voice vowel-name)
            do (loop for consonant-name in *consonant-order*
                     for consonant-index from 0
                     for consonant = (voice-phoneme voice consonant-name)
                     do (setf (gethash (edge-key direction vowel-index
                                                 consonant-index)
                                       (voice-edges voice))
                              (make-edge-for vowel consonant direction)))))
    voice))
