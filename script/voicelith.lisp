(require :asdf)
(asdf:load-asd (merge-pathnames "../voicelith.asd" *load-truename*))
(asdf:load-system "voicelith")
(uiop:quit (voicelith:main))
