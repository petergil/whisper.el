"""Tests for whisper_meeting.py.  Run with "make test"."""

import array
import io
import unittest
import wave

from whisper_meeting import Line, Unit, assign, clock, render, speaker_in, split_times, units, wav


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

    def test_assign(self):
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
        self.assertEqual(assign(said, lines), [[0, 0, "Are you there now?"], [1, 5, "Yes I am."]])
        # Someone else finishing a sentence is kept
        self.assertEqual(
            assign([Unit(1, 2, "It is "), Unit(5, 6, "blue.")], lines),
            [[0, 1, "It is"], [1, 5, "blue."]],
        )
        self.assertEqual(assign(said[:1], []), [[0, 0, "Are"]])
        self.assertEqual(assign([], lines), [])

    def test_render(self):
        turns = [[3, 0, "Hi."], [1, 3661, "Hello."], [None, 3700, "Failed"], [3, 3800, "Bye."]]
        self.assertEqual(
            render(turns, ["Anna"]),
            "[0:00:00] Anna: Hi.\n\n[1:01:01] Speaker 2: Hello.\n\n"
            "[1:01:40] !: Failed\n\n[1:03:20] Anna: Bye.\n",
        )
        self.assertEqual(clock(59.9), "0:00:59")

    def test_wav(self):
        samples = array.array("h", [1, -2, 300])
        with wave.open(io.BytesIO(wav(samples))) as reader:
            self.assertEqual(reader.getframerate(), 16000)
            self.assertEqual(reader.readframes(9), b"\x01\x00\xfe\xff\x2c\x01")


if __name__ == "__main__":
    unittest.main()
