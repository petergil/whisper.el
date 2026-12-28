"""Tests for whisper_meeting.py.  Run with "make test"."""

import array
import contextlib
import email
import http.client
import http.server
import io
import json
import threading
import types
import unittest
import wave
from unittest import mock

import whisper_meeting
from whisper_meeting import (
    Line,
    Unit,
    assign,
    clock,
    join,
    name_speakers,
    paragraphs,
    render_subtitles,
    render_text,
    speaker_in,
    split_quiet,
    split_times,
    units,
    wav,
)


def word(text, start, end):
    """Return a word as in the response from a server."""
    return {"word": text, "start": start, "end": end}


def run_main(arguments, responses, seconds=40, lines=None):
    """Run the program on SECONDS of audio, without a server or Moonshine.

    RESPONSES are what is transcribed for each part, or errors, and LINES what
    is found of speakers.  Return an object with what it printed, whether it
    failed, the seconds in each part, and the threshold for finding speakers.
    """
    # The value of each sample is the second it is in
    samples = array.array("h", [n for n in range(seconds) for _ in range(16000)])
    output, errors = io.StringIO(), io.StringIO()
    failed = False
    with (
        mock.patch("sys.argv", ["x", "file", *arguments]),
        mock.patch.object(whisper_meeting, "read_audio", return_value=samples),
        mock.patch.object(whisper_meeting, "find_speakers", return_value=lines) as find,
        mock.patch.object(whisper_meeting, "transcribe", side_effect=responses) as transcribe,
        contextlib.redirect_stdout(output),
        contextlib.redirect_stderr(errors),
    ):
        try:
            whisper_meeting.main()
        except SystemExit:
            failed = True
    parts = [call.args[0] for call in transcribe.call_args_list]
    return types.SimpleNamespace(
        output=output.getvalue(),
        errors=errors.getvalue(),
        failed=failed,
        parts=[(part[0], part[-1] + 1, len(part) / 16000) for part in parts],
        threshold=find.call_args and find.call_args.args[1],
    )


class Tests(unittest.TestCase):
    """Tests that need neither a transcription server nor Moonshine."""

    def test_main_speakers(self):
        lines = [Line(0, 10, 7), Line(12, 40, 3)]
        segments = [{"text": f"{n}.", "start": n, "end": n + 1} for n in range(3)]
        texts = [{"text": "One."}, {"text": "0. 1. 2.", "segments": segments}]
        result = run_main(["--part=20", "--names=Anna, Bo"], texts, lines=lines)
        self.assertEqual(result.output, "[0:00:00] Anna: One.\n\n[0:00:11] Bo: 0. 1. 2.\n")
        self.assertEqual(result.parts, [(0, 11, 11), (11, 40, 29)])
        self.assertEqual((result.failed, result.threshold), (False, 0.6))
        self.assertIn("Found 2 speakers", result.errors)
        # Emacs shows the progress from this
        self.assertIn("Transcribing 0:00:11 of 0:00:40\n", result.errors)
        result = run_main(["--part=20", "--format=srt"], texts, lines=lines)
        self.assertTrue(
            result.output.startswith("1\n00:00:00,000 --> 00:00:11,000\nSpeaker 1: One.")
        )
        result = run_main(["--part=20", "--format=vtt"], texts, lines=lines)
        self.assertTrue(result.output.startswith("WEBVTT\n\n1\n00:00:00.000 --> 00:00:11.000\n<v "))

    def test_main_failed_part(self):
        texts = [{"text": "One."}, OSError("Oops"), {"text": "Three."}, {"text": "Four."}]
        result = run_main(["--no-speakers", "--part=10"], texts, seconds=27)
        self.assertTrue(result.failed)
        self.assertIn("Failed: Oops", result.errors)
        # All that was transcribed is there once, and in order
        said = [line.split("] ")[1] for line in result.output.split("\n") if line]
        self.assertEqual(said[0], "One.")
        self.assertRegex(said[1], r"^!: Could not transcribe until 0:00:1\d$")
        self.assertEqual(" ".join(said[2:]), "Three. Four.")

    def test_transcribe(self):
        requests, responses = [], []

        class Handler(http.server.BaseHTTPRequestHandler):
            def do_POST(self):
                body = self.rfile.read(int(self.headers["Content-Length"]))
                requests.append((self.path, self.headers, body))
                status, response = responses.pop(0)
                self.send_response(status)
                self.end_headers()
                self.wfile.write(response)

            def log_message(self, *_):
                pass

        server = http.server.HTTPServer(("127.0.0.1", 0), Handler)
        self.addCleanup(server.server_close)
        self.addCleanup(server.shutdown)
        threading.Thread(target=server.serve_forever, args=(0.01,), daemon=True).start()
        args = types.SimpleNamespace(
            url=f"http://127.0.0.1:{server.server_port}/", model="m", language="sv", timeout=10
        )
        samples = array.array("h", [1, 2, 3])

        def ask(status, response):
            responses.append((status, response))
            return whisper_meeting.transcribe(samples, args)

        with mock.patch.dict("os.environ", {"WHISPER_API_KEY": "secret"}):
            self.assertEqual(ask(200, b'{"text": "Hej"}'), {"text": "Hej"})
        path, headers, body = requests[0]
        self.assertEqual(path, "/v1/audio/transcriptions")
        self.assertEqual(headers["Authorization"], "Bearer secret")
        form = email.message_from_bytes(
            f"Content-Type: {headers['Content-Type']}\r\n\r\n".encode() + body
        )
        self.assertEqual(form.defects, [])
        fields = {
            part.get_param("name", header="content-disposition"): part.get_payload(decode=True)
            for part in form.get_payload()
        }
        self.assertEqual(
            fields,
            {
                "model": b"m",
                "language": b"sv",
                "response_format": b"verbose_json",
                "file": wav(samples),
            },
        )
        with self.assertRaisesRegex(OSError, "400.*no such model") as caught:
            ask(400, b"no such model")
        caught.exception.__cause__.close()
        for bad in ([], {}, {"text": None}):
            with self.assertRaisesRegex(OSError, "no text in the response"):
                ask(200, json.dumps(bad).encode())

    def test_split_times(self):
        lines = [Line(i * 10, i * 10 + 8, 0) for i in range(10)]
        parts = split_times(lines, 100, 30)
        self.assertEqual(parts, [(0, 29), (29, 59), (59, 89), (89, 100)])
        self.assertEqual(split_times(lines, 20, 30), [(0, 20)])
        # With nowhere to split, or only late
        self.assertEqual(split_times([], 100, 30), [(0, 100)])
        self.assertEqual(
            split_times([Line(0, 50, 0), Line(52, 60, 0)], 100, 30), [(0, 51), (51, 100)]
        )
        # Lines can overlap
        self.assertEqual(
            split_times([Line(0, 25, 0), Line(23, 60, 1)], 60, 30), [(0, 24), (24, 60)]
        )

    def test_split_times_limits(self):
        # Exactly the longest is not split
        self.assertEqual(split_times([Line(0, 9, 0), Line(11, 30, 0)], 30, 30), [(0, 30)])
        # Rather a long part than a very short one
        lines = [Line(0, 4, 0), Line(6, 49, 0), Line(51, 60, 0)]
        self.assertEqual(split_times(lines, 60, 30), [(0, 50), (50, 60)])
        # Also when it does not start at 0
        lines = [Line(0, 29, 0), Line(31, 34, 0), Line(36, 69, 0), Line(71, 90, 0)]
        self.assertEqual(split_times(lines, 90, 30), [(0, 30), (30, 70), (70, 90)])

    def test_split_quiet(self):
        loud, quiet = array.array("h", [900, -900]), array.array("h", [5, -5])
        samples = loud * (8000 * 25) + quiet * 8000 + loud * (8000 * 24)
        (first, second) = split_quiet(samples, 30)
        self.assertTrue(25 < first[1] < 26)
        self.assertEqual((first[0], second), (0, (first[1], 50)))
        # In the middle of a short pause
        samples = loud * (8000 * 25) + quiet * 1600 + loud * (8000 * 24)
        self.assertAlmostEqual(split_quiet(samples, 30)[0][1], 25.1, delta=0.03)
        self.assertEqual(len(split_quiet(loud * (8000 * 30), 30)), 1)
        parts = split_quiet(loud * (8000 * 100), 30)
        self.assertEqual(parts[-1][1], 100)
        self.assertTrue(all(0 < end - start <= 30 for start, end in parts))
        self.assertEqual([a[1] for a in parts[:-1]], [b[0] for b in parts[1:]])
        self.assertEqual(split_quiet(array.array("h"), 30), [(0, 0)])

    def test_no_speakers(self):
        said = [Unit(n * 10, n * 10 + 9, f"{n}. " if n % 2 else f"{n} ") for n in range(8)]
        turns = name_speakers(paragraphs(said), ["Anna"])
        self.assertEqual(render_text(turns), "[0:00:00] 0 1. 2 3.\n\n[0:00:40] 4 5. 6 7.\n")
        self.assertIn("\n0\n", render_subtitles(turns, False))
        self.assertNotIn("<v", render_subtitles(turns, True))

    def test_paragraphs(self):
        said = [Unit(0, 1, "One. "), Unit(30, 30.4, "Two. "), Unit(30.5, 32, "Three.")]
        self.assertEqual(paragraphs(said), [("", said[:2]), ("", said[2:])])

    def test_units(self):
        response = {
            "text": " Hej på dig. (Skratt) Hallå",
            "segments": [
                {
                    "words": [
                        word(" Hej", 0, 1),
                        word(" p", 1, 1.2),
                        word("å", 1.2, 1.4),
                        word(" dig", 2, 3),
                        word(".", 3, 3),
                    ]
                },
                {"words": [word(" Hallå", 5, 6)]},
            ],
        }
        result = units(response, 10, 20)
        self.assertEqual("".join(unit.text for unit in result), response["text"])
        self.assertEqual([unit.text for unit in result][:2], [" Hej ", "på "])
        self.assertEqual(result[0][:2], (10, 11))
        # Split by the model, but one word
        self.assertEqual(result[1][:2], (11, 11.4))
        self.assertEqual(result[-1], Unit(15, 16, "Hallå"))

    def test_units_not_found(self):
        # The word is there, but so much later that it must be another one
        text = "One, " + "and more " * 4 + "two. Three"
        result = units({"text": text, "words": [word("One", 0, 1), word("two", 1, 2)]}, 0, 9)
        self.assertEqual(result, [Unit(0, 1, text)])
        # What follows is still found
        result = units(
            {"text": "a b c", "words": [word("a", 0, 1), word("x", 1, 2), word("c", 2, 3)]}, 0, 9
        )
        self.assertEqual(result, [Unit(0, 1, "a b "), Unit(2, 3, "c")])

    def test_units_line_breaks(self):
        self.assertEqual(
            units({"text": " den s\nista.\n Bra.\n"}, 0, 4)[0].text, " den sista.\n Bra."
        )
        self.assertEqual(units({"text": "One.\nTwo."}, 0, 4)[0].text, "One.\nTwo.")

    def test_units_without_words(self):
        segments = [{"text": "One.", "start": 0, "end": 2}, {"text": "Two.", "start": 2, "end": 4}]
        self.assertEqual(
            units({"text": "One. Two.", "segments": segments}, 0, 4),
            [Unit(0, 2, "One. "), Unit(2, 4, "Two.")],
        )
        self.assertEqual(units({"text": "One. Two."}, 0, 4), [Unit(0, 4, "One. Two.")])
        self.assertEqual(units({"text": " "}, 0, 4), [])

    def test_speaker_in(self):
        lines = [Line(0, 2, 0), Line(5, 6, 1), Line(6, 7, 0), Line(7, 8, 1)]
        for start, end, speaker in (
            (0, 1, 0),
            (1, 5.5, 0),
            (5, 8, 1),
            (2.5, 3, 0),
            (4, 4.5, 1),
            (9, 9, 1),
        ):
            self.assertEqual(speaker_in(lines, start, end), speaker, (start, end))
        # Other lines of a speaker do not matter
        lines = [Line(0, 1, 0), Line(2, 3, 1), Line(20, 30, 0)]
        self.assertEqual(speaker_in(lines, 0, 1), 0)

    def test_units_without_times(self):
        for item in ({"text": "a"}, {"text": "a", "start": None, "end": 1}):
            self.assertEqual(units({"text": "a b", "segments": [item]}, 3, 5), [Unit(3, 5, "a b")])

    def test_connection_cut(self):
        good = io.BytesIO(b'{"text": "Good."}')
        errors = io.StringIO()
        with (
            mock.patch("sys.argv", ["x", "file", "--no-speakers"]),
            mock.patch.object(
                whisper_meeting, "read_audio", return_value=array.array("h", bytes(2 * 16000 * 40))
            ),
            mock.patch("urllib.request.urlopen") as urlopen,
            contextlib.redirect_stdout(io.StringIO()) as output,
            contextlib.redirect_stderr(errors),
        ):
            urlopen.return_value.__enter__.side_effect = [good, http.client.IncompleteRead(b"")]
            with self.assertRaises(SystemExit):
                whisper_meeting.main()
        self.assertIn("Good.", output.getvalue())
        self.assertIn("!: Could not transcribe", output.getvalue())
        self.assertIn("IncompleteRead", errors.getvalue())

    def test_assign(self):
        def turns(said, lines):
            return [[speaker, own[0].start, join(own)] for speaker, own in assign(said, lines)]

        lines = [Line(0, 4, 0), Line(4, 10, 1)]
        said = [
            Unit(0, 1, "Are "),
            Unit(1, 2, "you "),
            Unit(2, 3, "there "),
            Unit(4.2, 5, "now? "),
            Unit(5, 6, "Yes "),
            Unit(6, 7, "I  am."),
        ]
        # "now?" is a little late, but belongs to the sentence
        self.assertEqual(turns(said, lines), [[0, 0, "Are you there now?"], [1, 5, "Yes I am."]])
        # A short answer is a sentence of its own
        long = [Unit(n / 2, n / 2 + 0.5, f"{n} ") for n in range(7)]
        long += [Unit(3.5, 4, "7? "), Unit(5, 6, "Yes. "), Unit(3, 3.5, "Good.")]
        self.assertEqual(
            turns(long, lines), [[0, 0, "0 1 2 3 4 5 6 7?"], [1, 5, "Yes."], [0, 3, "Good."]]
        )
        # Someone else finishing a sentence is kept
        self.assertEqual(
            turns([Unit(1, 2, "It is "), Unit(5, 6, "blue.")], lines),
            [[0, 1, "It is"], [1, 5, "blue."]],
        )
        self.assertEqual(turns(said[:1], []), [[0, 0, "Are"]])
        self.assertEqual(assign([], lines), [])

    def test_render(self):
        turns = [
            (speaker, [Unit(start, start + 1, text)])
            for speaker, start, text in (
                (3, 0, "Hi."),
                (1, 3661, "Hello."),
                (None, 3700, "Failed"),
                (3, 3800, "Bye."),
            )
        ]
        self.assertEqual(
            render_text(name_speakers(turns, ["Anna"])),
            "[0:00:00] Anna: Hi.\n\n[1:01:01] Speaker 2: Hello.\n\n"
            "[1:01:40] !: Failed\n\n[1:03:20] Anna: Bye.\n",
        )
        self.assertEqual(clock(59.9), "0:00:59")

    def test_subtitles(self):
        turns = [
            ("A<B", [Unit(0.5, 1, "R&D "), Unit(1, 1.9996, "now?")]),
            ("Bo", [Unit(1.8, 2, "Yes. "), Unit(5, 5.1, "No.")]),
        ]
        self.assertEqual(
            render_subtitles(turns, False),
            "1\n00:00:00,500 --> 00:00:01,800\nA<B: R&D now?\n\n"
            "2\n00:00:01,800 --> 00:00:02,800\nBo: Yes.\n\n"
            "3\n00:00:05,000 --> 00:00:06,000\nNo.\n",
        )
        self.assertEqual(
            render_subtitles(turns, True).split("\n\n")[:2],
            ["WEBVTT", "1\n00:00:00.500 --> 00:00:01.800\n<v AB>R&amp;D now?"],
        )
        self.assertEqual(render_subtitles([], False), "")

    def test_subtitles_split(self):
        def texts(*said):
            cues = render_subtitles([("", [Unit(*unit) for unit in said])], False)
            return [cue.split("\n", 2)[2].strip() for cue in cues.split("\n\n")]

        # At a pause
        self.assertEqual(texts((0, 1, "a "), (1.5, 2, "b ")), ["a b"])
        self.assertEqual(texts((0, 1, "a "), (4, 5, "b ")), ["a", "b"])
        # After a sentence, but only if it is long
        long = "x" * 30 + " " + "y" * 20 + ". "
        self.assertEqual(texts((0, 1, "a. "), (1, 2, "b ")), ["a. b"])
        self.assertEqual(texts((0, 2, long), (2, 3, "b "))[1:], ["b"])
        # When shown for too long
        self.assertEqual(texts(*((n, n + 1, f"{n} ") for n in range(9)))[0], "0 1 2 3 4 5")

    def test_subtitles_overlap(self):
        turns = [("", [Unit(0, 5, "a")]), ("", [Unit(3, 4, "b")]), ("", [Unit(3, 6, "c")])]
        times = [cue.split("\n")[1] for cue in render_subtitles(turns, False).split("\n\n")]
        self.assertEqual(
            times,
            [
                "00:00:00,000 --> 00:00:03,000",
                "00:00:03,000 --> 00:00:04,000",
                "00:00:04,000 --> 00:00:06,000",
            ],
        )
        self.assertIn(
            "01:01:01,500 --> 01:01:03,000",
            render_subtitles([("", [Unit(3661.5, 3663, "a")])], False),
        )

    def test_subtitles_long(self):
        # A model that only gives times for a long segment
        text = " ".join(f"word{n}" for n in range(100))
        cues = render_subtitles([("Anna", [Unit(10, 60, text)])], False).split("\n\n")
        shown = []
        previous = "00:00:10,000"
        for cue in cues:
            _, times, *lines = cue.strip().split("\n")
            start, end = times.split(" --> ")
            self.assertEqual(start, previous)
            self.assertLess(start, end)
            previous = end
            self.assertLessEqual(len(lines), 2)
            self.assertLessEqual(max(map(len, lines)), 42)
            shown += lines
        self.assertEqual(" ".join(shown), "Anna: " + text)
        self.assertEqual(previous, "00:01:00,000")

    def test_wav(self):
        samples = array.array("h", [1, -2, 300])
        with wave.open(io.BytesIO(wav(samples))) as reader:
            self.assertEqual(reader.getparams()[:4], (1, 2, 16000, 3))
            self.assertEqual(reader.readframes(9), b"\x01\x00\xfe\xff\x2c\x01")


if __name__ == "__main__":
    unittest.main()
