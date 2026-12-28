(in-package #:voicelith)

(define-condition voicelith-error (error)
  ()
  (:documentation "The base condition for Voicelith errors."))

(define-condition voice-format-error (voicelith-error)
  ((path :initarg :path :reader voice-format-error-path)
   (message :initarg :message :reader voice-format-error-message))
  (:report
   (lambda (condition stream)
     (format stream "Invalid voice file ~A: ~A"
             (voice-format-error-path condition)
             (voice-format-error-message condition))))
  (:documentation "A voice file does not follow the VLV1 format."))

(define-condition frontend-error (voicelith-error)
  ((message :initarg :message :reader frontend-error-message))
  (:report
   (lambda (condition stream)
     (write-string (frontend-error-message condition) stream)))
  (:documentation "Text or phoneme input cannot be processed."))

(define-condition unknown-phoneme-error (frontend-error)
  ((name :initarg :name :reader unknown-phoneme-error-name))
  (:report
   (lambda (condition stream)
     (format stream "Unknown phoneme ~S."
             (unknown-phoneme-error-name condition))))
  (:documentation "A phoneme token is absent from the selected voice."))

(define-condition unknown-word-warning (warning)
  ((word :initarg :word :reader unknown-word-warning-word))
  (:report
   (lambda (condition stream)
     (format stream "No dictionary pronunciation for ~S. Using fallback rules."
             (unknown-word-warning-word condition))))
  (:documentation "The frontend uses fallback rules for a word."))
