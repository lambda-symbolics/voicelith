# Voicelith

Voicelith is a Common Lisp formant synthesizer for robotic English speech. It writes mono 16-bit PCM WAV files. The bundled voice and pronunciation files occupy 31,932 bytes.

## Run

Install SBCL with ASDF, then run these commands from the repository directory:

```sh
sbcl --script script/voicelith.lisp --text "Hello world." --output hello.wav
sbcl --script script/voicelith.lisp --phonemes "HH AH0 L OW1" --output hello-phonemes.wav
```

Run `sbcl --script script/voicelith.lisp --help` for all options. Use `--list-phonemes` to print the inventory. Use `--voice PATH` to load a VLV1 voice bank and `--sample-rate HZ` to change the output sample rate. The default is 24,000 Hz. The minimum is 8,000 Hz.

The English frontend uses a pronunciation dictionary of 3,239 word forms and letter-to-sound rules. Pronunciations can be approximate. Standalone digit sequences are spoken one digit at a time, so `123` is pronounced as “one two three”. Use ARPAbet input for direct control. Vowel stress suffixes 0, 1 and 2 are accepted.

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

The bundled voice and pronunciation data consists of four files:

| File | Contents | Size |
| --- | --- | ---: |
| `voice/robot.vlv` | VLV1 bank with 42 phoneme records and 768 transition records | 6,848 bytes |
| `voice/robot.vld` | VLD1 vowel and consonant detail profiles | 848 bytes |
| `voice/robot.vla` | VLA1 articulation parameters | 355 bytes |
| `voice/robot.vlx` | VLX1 pronunciation dictionary | 23,881 bytes |
| **Total** | | **31,932 bytes** |

Four intonation curves are stored in the Lisp source as 68 signed values, each of which fits in one byte. Counting those values as packed bytes gives 32,000 bytes. Source-code representation and runtime memory are excluded. The VLX1 file is required to load the system.

`voicelith:default-voice` loads the bundled VLV1 bank and its same-basename VLD1 and VLA1 files on first use. The voice is then cached. `voicelith:load-voice` and `--voice` load the optional `.vld` and `.vla` files beside the specified bank. A malformed sidecar signals an error. Without a VLA1 file, synthesis uses no articulation profiles.

`voicelith:save-voice` writes a VLV1 file and the optional sidecars associated with the voice. For example:

```lisp
(let ((voice (voicelith:load-voice "voice/robot.vlv")))
  (voicelith:save-voice voice "custom.vlv"))
```

This writes `custom.vlv`, `custom.vld` and `custom.vla`. Keep the files together to use the profiles after loading the saved voice.

If a VLD1 or VLA1 file already exists at the destination, saving succeeds only if its profiles match the voice. A different sidecar, or a sidecar absent from the voice, causes a `voicelith:voice-format-error`. Choose another destination or move the existing sidecar before saving.

## Tests

```lisp
(require :asdf)
(asdf:load-asd (truename "voicelith.asd"))
(asdf:test-system "voicelith")
```

## License

MIT. See [LICENSE](LICENSE).
