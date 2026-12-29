(defsystem "voicelith"
  :version "0.1.0"
  :author "Lambda Symbolics OÜ"
  :license "MIT"
  :depends-on ("uiop")
  :serial t
  :components
  ((:module "source"
    :components
    ((:file "package")
     (:file "conditions")
     (:file "binary")
      (:file "detail-bank")
     (:file "voice")
     (:file "voice-data")
     (:file "frontend")
     (:file "lexicon")
     (:file "synth")
      (:file "definition")
      (:file "articulation")
      (:file "facet")
     (:file "wav")
     (:file "cli"))))
  :in-order-to ((test-op (test-op "voicelith/tests")))
  :description "A small robotic formant speech synthesizer.")

(defsystem "voicelith/tests"
  :depends-on ("voicelith")
  :serial t
  :components
  ((:module "tests"
    :components
    ((:file "package")
      (:file "tests")
     (:file "definition-reference")
      (:file "lexicon")
      (:file "articulation")
      (:file "facet"))))
  :perform
    (test-op (operation component)
      (declare (ignore operation component))
      (unless (uiop:symbol-call '#:voicelith/tests '#:run-tests)
      (error "Voicelith tests failed."))))
