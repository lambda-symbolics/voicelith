(in-package #:voicelith)

(defun whitespace-char-p (char)
  "Return true when CHAR separates phoneme tokens."
  (member char '(#\Space #\Tab #\Newline #\Return #\Page) :test #'char=))

(defun split-whitespace (string)
  "Split STRING on spaces, tabs and newlines."
  (let ((length (length string))
        (start 0)
        (parts '()))
    (loop while (< start length)
          do (loop while (and (< start length)
                              (whitespace-char-p (char string start)))
                   do (incf start))
             (when (>= start length)
               (return))
             (let ((end (or (position-if #'whitespace-char-p string :start start)
                            length)))
               (push (subseq string start end) parts)
               (setf start end)))
    (nreverse parts)))

(defun boundary-rank (boundary)
  "Return a numeric rank used to combine punctuation boundaries."
  (case boundary
    (:none 0)
    (:word 1)
    (:comma 2)
    (:sentence 3)
    (:question 4)
    (otherwise 0)))

(defun merge-boundaries (left right)
  "Return the stronger of two token boundaries."
  (let ((left (or left :none))
        (right (or right :none)))
    (if (>= (boundary-rank left) (boundary-rank right)) left right)))

(defun punctuation-boundary (char)
  "Convert punctuation CHAR to a prosodic boundary, or NIL."
  (case char
    (#\? :question)
    ((#\. #\!) :sentence)
    ((#\, #\; #\:) :comma)
    (otherwise nil)))

(defun checked-phoneme-name (name voice)
  "Check NAME against VOICE, offering skip and replacement restarts."
  (let ((name (string-upcase name)))
    (if (voice-phoneme voice name)
        name
        (restart-case
            (error 'unknown-phoneme-error
                   :name name :message (format nil "Unknown phoneme ~S." name))
          (skip-phoneme ()
            :report "Skip this phoneme."
            nil)
          (use-phoneme (replacement)
            :report "Use a replacement phoneme."
            (checked-phoneme-name (string-upcase replacement) voice))))))

(defun parse-phoneme-token (raw voice)
  "Parse one whitespace-delimited ARPAbet token."
  (let ((name (string-upcase raw))
        (stress 0)
        (boundary :none))
    (loop while (and (> (length name) 0)
                     (punctuation-boundary (char name (1- (length name)))))
          for char = (char name (1- (length name)))
          do (setf boundary (merge-boundaries boundary
                                               (punctuation-boundary char))
                   name (subseq name 0 (1- (length name)))))
    (when (and (> (length name) 0)
               (digit-char-p (char name (1- (length name)))))
      (setf stress (digit-char-p (char name (1- (length name))))
            name (subseq name 0 (1- (length name)))))
    (when (and (> (length name) 0) (not (string= name "|")))
      (let ((checked (checked-phoneme-name name voice)))
        (when checked
          (make-token :name checked :stress stress :boundary boundary))))))

(defun parse-phonemes (string &key (voice (default-voice)))
  "Parse whitespace-separated ARPAbet STRING into token objects.

Vowel stress suffixes 0, 1 and 2 are accepted.  Periods, question marks,
commas and semicolons may follow a token and set its prosodic boundary."
  (let ((tokens '()))
    (dolist (raw (split-whitespace string))
      (if (string= raw "|")
          (when tokens
            (setf (token-boundary (first tokens))
                  (merge-boundaries (token-boundary (first tokens)) :word)))
          (let ((token (parse-phoneme-token raw voice)))
            (if token
                (push token tokens)
                (when (and (> (length raw) 0)
                           (punctuation-boundary
                            (char raw (1- (length raw))))
                           tokens)
                  (setf (token-boundary (first tokens))
                        (merge-boundaries
                         (token-boundary (first tokens))
                         (punctuation-boundary
                          (char raw (1- (length raw)))))))))))
    (unless tokens
      (error 'frontend-error :message "No phonemes were supplied."))
    (nreverse tokens)))

(defvar *dictionary* (make-hash-table :test #'equal))


(defun text-items (text)
  "Split TEXT into words and prosodic punctuation."
  (let ((items '())
        (start nil)
        (length (length text)))
    (loop for index below length
          for char = (char text index)
          do (cond
               ((or (alphanumericp char) (char= char #\'))
                (unless start (setf start index)))
               (t
                (when start
                  (push (subseq text start index) items)
                  (setf start nil))
                (when (punctuation-boundary char)
                  (push (string char) items)))))
    (when start
      (push (subseq text start length) items))
    (mapcan (lambda (item)
              (if (every #'digit-char-p item)
                  (loop for char across item
                        collect (aref #("zero" "one" "two" "three" "four"
                                        "five" "six" "seven" "eight" "nine")
                                      (digit-char-p char)))
                  (list item)))
            (nreverse items))))

(defun normalize-word (word)
  "Normalize a dictionary word without discarding internal apostrophes."
  (let ((word (string-downcase word)))
    (string-trim '(#\' #\-) word)))

(defun vowel-phoneme-name-p (name)
  "Return true when NAME belongs to the vowel inventory."
  (member name *vowel-order* :test #'string=))

(defun assign-fallback-stress (names)
  "Add primary stress to the first vowel and zero stress to later vowels."
  (let ((seen-vowel nil))
    (loop for name in names
          collect (if (vowel-phoneme-name-p name)
                      (prog1 (format nil "~A~D" name (if seen-vowel 0 1))
                        (setf seen-vowel t))
                      name))))

(defun match-at (string pattern start)
  "Return true when PATTERN occurs in STRING at START."
  (let ((end (+ start (length pattern))))
    (and (<= end (length string))
         (string= pattern string :start2 start :end2 end))))

(defparameter *fallback-rules*
  '(("eigh" . "EY") ("igh" . "AY") ("tch" . "CH")
    ("sch" . "S K") ("tion" . "SH AX N") ("sion" . "ZH AX N")
    ("cious" . "SH AX S") ("ough" . "AO") ("augh" . "AO")
    ("th" . "TH") ("sh" . "SH") ("ch" . "CH") ("ph" . "F")
    ("wh" . "W") ("ck" . "K") ("ng" . "NG") ("qu" . "K W")
    ("ee" . "IY") ("ea" . "IY") ("ai" . "EY") ("ay" . "EY")
    ("oa" . "OW") ("oe" . "OW") ("oo" . "UW") ("ou" . "AW")
    ("ow" . "OW") ("oi" . "OY") ("oy" . "OY") ("au" . "AO")
    ("aw" . "AO") ("ew" . "UW") ("ue" . "UW") ("ui" . "UW")
    ("ar" . "AA R") ("er" . "ER") ("ir" . "ER")
    ("or" . "AO R") ("ur" . "ER")))

(defun ascii-vowel-char-p (char)
  "Return true for an ASCII vowel letter."
  (member char '(#\a #\e #\i #\o #\u #\y) :test #'char=))

(defun fallback-letter (word index silent-e)
  "Convert one unmatched letter in WORD at INDEX to phoneme names."
  (let* ((char (char word index))
         (next (when (< (1+ index) (length word)) (char word (1+ index))))
         (previous (when (> index 0) (char word (1- index))))
         (long (and silent-e (member char '(#\a #\e #\i #\o #\u)
                                     :test #'char=))))
    (case char
      (#\a (list (if long "EY" "AE")))
      (#\e (list (if long "IY" "EH")))
      (#\i (list (if long "AY" "IH")))
      (#\o (list (if long "OW" "AA")))
      (#\u (list (if long "UW" "AH")))
      (#\y (cond
             ((and (= index 0) next (ascii-vowel-char-p next)) '("Y"))
             ((= index (1- (length word))) '("IY"))
             (t '("IH"))))
      (#\b '("B"))
      (#\c (if (and next (member next '(#\e #\i #\y) :test #'char=))
               '("S") '("K")))
      (#\d '("D"))
      (#\f '("F"))
      (#\g (if (and next (member next '(#\e #\i #\y) :test #'char=))
               '("JH") '("G")))
      (#\h '("HH"))
      (#\j '("JH"))
      (#\k '("K"))
      (#\l (if (and (= index (1- (length word))) previous
                    (ascii-vowel-char-p previous))
               '("LL") '("L")))
      (#\m '("M"))
      (#\n '("N"))
      (#\p '("P"))
      (#\r '("R"))
      (#\s (if (and previous next
                    (ascii-vowel-char-p previous)
                    (ascii-vowel-char-p next))
               '("Z") '("S")))
      (#\t '("T"))
      (#\v '("V"))
      (#\w '("W"))
      (#\x '("K" "S"))
      (#\z '("Z"))
      (otherwise '("AX")))))

(defun fallback-word (word)
  "Return an approximate pronunciation for WORD using ordered letter rules."
  (let* ((word (normalize-word word))
         (length (length word))
         (silent-e (and (> length 3)
                        (char= (char word (1- length)) #\e)
                        (not (and (> length 1)
                                  (char= (char word (- length 2)) #\l)))
                        (not (and (> length 1)
                                  (char= (char word (- length 2)) #\e)))))
         (scan-length (if silent-e (1- length) length))
         (index 0)
         (names '()))
    (loop while (< index scan-length)
          do (cond
               ((and (char= (char word index) #\l)
                     (< (1+ index) scan-length)
                     (char= (char word (1+ index)) #\e)
                     (= (+ index 2) scan-length))
               (setf names (append names '("AX" "L"))
                      index (+ index 2)))
               (t
                (let ((rule (find-if (lambda (rule)
                                       (match-at word (car rule) index))
                                     *fallback-rules*)))
                  (cond
                    (rule
                    (setf names (append names (split-whitespace (cdr rule)))
                           index (+ index (length (car rule)))))
                    (t
                    (setf names (append names
                                        (fallback-letter word index silent-e))
                           index (1+ index))))))))
    (unless names
      (setf names '("AX")))
    (format nil "~{~A~^ ~}" (assign-fallback-stress names))))

(defun text->phonemes (text &key (voice (default-voice)))
  "Convert English TEXT to tokens using the dictionary and fallback rules."
  (let ((tokens '()))
    (dolist (item (text-items text))
      (if (and (= (length item) 1)
               (punctuation-boundary (char item 0)))
          (when tokens
            (setf (token-boundary (first tokens))
                  (merge-boundaries (token-boundary (first tokens))
                                    (punctuation-boundary (char item 0)))))
          (let* ((word (normalize-word item))
                 (entry (and (> (length word) 0)
                             (gethash word *dictionary*)))
                 (pronunciation
                   (or entry
                       (progn
                         (warn 'unknown-word-warning :word word)
                         (fallback-word word))))
                 (parsed (parse-phonemes pronunciation :voice voice)))
            (dolist (token parsed)
              (push token tokens))
            (setf (token-boundary (first tokens))
                  (merge-boundaries (token-boundary (first tokens)) :word)))))
    (unless tokens
      (error 'frontend-error :message "No words were supplied."))
    (nreverse tokens)))
