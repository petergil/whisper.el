"""Tests for whisper_meeting.py.  Run with "make test"."""

import array
import contextlib
import http.client
import io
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


class Tests(unittest.TestCase):
    """Tests of what needs neither a server nor Moonshine."""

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

    def test_split_quiet(self):
        loud, quiet = array.array("h", [900, -900]), array.array("h", [5, -5])
        samples = loud * (8000 * 25) + quiet * 8000 + loud * (8000 * 24)
        (first, second) = split_quiet(samples, 30)
        self.assertTrue(25 < first[1] < 26)
        self.assertEqual((first[0], second), (0, (first[1], 50)))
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
            self.assertEqual(reader.getframerate(), 16000)
            self.assertEqual(reader.readframes(9), b"\x01\x00\xfe\xff\x2c\x01")


if __name__ == "__main__":
    unittest.main()
