# Voicelith

Voicelith is a Common Lisp formant synthesizer for robotic English speech. It writes mono 16-bit PCM WAV files. The bundled VLV1 voice bank is 6,848 bytes. This excludes the synthesizer and text frontend.

## Run

Install SBCL with ASDF, then run these commands from the repository directory:

```sh
sbcl --script script/voicelith.lisp --text "Hello world." --output hello.wav
sbcl --script script/voicelith.lisp --phonemes "HH AH0 L OW1" --output hello-phonemes.wav
```

Run `sbcl --script script/voicelith.lisp --help` for all options. Use `--list-phonemes` to print the inventory. Use `--voice PATH` to load a VLV1 voice bank and `--sample-rate HZ` to change the output sample rate. The default is 24,000 Hz.

The English frontend uses a small pronunciation dictionary and letter-to-sound rules. Pronunciations can be approximate. Standalone digit sequences are spoken one digit at a time, so `123` is pronounced as “one two three”. Use ARPAbet input for direct control. Vowel stress suffixes 0, 1 and 2 are accepted.

## Common Lisp

Load the system through ASDF. For example, from the repository directory:

```lisp
(require :asdf)
(asdf:load-asd (truename "voicelith.asd"))
(asdf:load-system "voicelith")

(multiple-value-bind (samples sample-rate)
    (voicelith:synthesize-text "Hello world.")
  (voicelith:write-wav "hello.wav" samples :sample-rate sample-rate))
```

Use `voicelith:synthesize-phonemes` for ARPAbet strings. Both synthesis functions return samples and the sample rate as two values. Pass a voice through `:voice` and a sample rate through `:sample-rate` if needed.

## Listening examples

The WAV files in `examples/current/` use the current voice. The files directly under `examples/` are the original listening controls. Each directory has an `answers.txt` file with the corresponding text. Generate a fresh set with:

```sh
sbcl --script script/voicelith.lisp --listening-test examples/current
```

## Voice bank

The default bank is `voice/robot.vlv`. It contains 42 phoneme records and 768 transition records. Voicelith loads it on first use and caches the result. If the file is absent, Voicelith constructs the default voice from the Lisp data. Use `voicelith:load-voice` and `voicelith:save-voice` to read and write VLV1 banks.

## Tests

```lisp
(require :asdf)
(asdf:load-asd (truename "voicelith.asd"))
(asdf:test-system "voicelith")
```

## License

MIT. See [LICENSE](LICENSE).
