# Voicelith

Voicelith is a Common Lisp formant synthesizer for robotic English speech. It writes mono 16-bit PCM WAV files. The bundled voice and pronunciation files occupy 15,416 bytes.

## Run

Install SBCL with ASDF, then run these commands from the repository directory:

```sh
sbcl --script script/voicelith.lisp --text "Hello world." --output hello.wav
sbcl --script script/voicelith.lisp --phonemes "HH AH0 L OW1" --output hello-phonemes.wav
```

Run `sbcl --script script/voicelith.lisp --help` for all options. Use `--list-phonemes` to print the inventory. Use `--voice PATH` to load a VLV1 voice bank and `--sample-rate HZ` to change the output sample rate. The default is 24,000 Hz. The minimum is 8,000 Hz.

The English frontend uses a pronunciation dictionary of 1,218 word forms and letter-to-sound rules. Pronunciations can be approximate. Standalone digit sequences are spoken one digit at a time, so `123` is pronounced as “one two three”. Use ARPAbet input for direct control. Vowel stress suffixes 0, 1 and 2 are accepted.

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

The bundled voice and pronunciation data consists of three files:

| File | Contents | Size |
| --- | --- | ---: |
| `voice/robot.vlv` | VLV1 bank with 42 phoneme records and 768 transition records | 6,848 bytes |
| `voice/robot.vld` | VLD1 vowel and consonant detail profiles | 848 bytes |
| `voice/robot.vlx` | VLX1 pronunciation dictionary | 7,720 bytes |
| **Total** | | **15,416 bytes** |

Four intonation curves are stored in the Lisp source as 68 signed values, each of which fits in one byte. Counting those values as packed bytes gives 15,484 bytes, 16,516 bytes below the 32,000-byte budget. Source-code representation and runtime memory are excluded. The VLX1 file is required to load the system.

`voicelith:default-voice` loads the bundled VLV1 bank and the same-basename VLD1 file on first use. The voice is then cached. `voicelith:load-voice` and the CLI option `--voice` also look for a `.vld` file beside the specified bank. For example, `custom.vlv` loads `custom.vld` if that file exists.

The VLD1 file is optional. Without it, synthesis uses the VLV1 bank without the detail profiles and sounds different. If the default VLV1 file is absent, `default-voice` constructs a voice from Lisp data without the detail profiles. A malformed VLD1 file signals an error instead of being ignored.

`voicelith:save-voice` writes a VLV1 file. If the voice has detail profiles, it also writes a same-basename VLD1 file. For example:

```lisp
(let ((voice (voicelith:load-voice "voice/robot.vlv")))
  (voicelith:save-voice voice "custom.vlv"))
```

This writes `custom.vlv` and `custom.vld`. Keep both files together to use the detail profiles after loading the saved voice.

If a VLD1 file already exists at the destination, saving succeeds only if its profiles match the voice. A different sidecar, or any sidecar for a voice without detail profiles, causes a `voicelith:voice-format-error`. Choose another destination or move the existing sidecar before saving. A matching sidecar is left unchanged.

## Tests

```lisp
(require :asdf)
(asdf:load-asd (truename "voicelith.asd"))
(asdf:test-system "voicelith")
```

## License

MIT. See [LICENSE](LICENSE).
