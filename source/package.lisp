(defpackage #:voicelith
  (:use #:cl)
  (:export
   #:voicelith-error
   #:voice-format-error
   #:frontend-error
   #:unknown-phoneme-error
   #:unknown-word-warning
   #:phoneme
   #:voice
   #:token
   #:make-default-voice
   #:default-voice
   #:load-voice
   #:save-voice
   #:voice-phoneme
   #:phoneme-names
   #:parse-phonemes
   #:text->phonemes
   #:synthesize
   #:synthesize-text
   #:synthesize-phonemes
   #:write-wav
   #:run-listening-test
   #:main))
