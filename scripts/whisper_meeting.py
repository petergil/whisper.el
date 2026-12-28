#!/usr/bin/env python3
# /// script
# requires-python = ">=3.10"
# dependencies = ["moonshine-voice==0.0.62"]
# ///
"""Transcribe a recording of a meeting, with who said what.

The text comes from an OpenAI compatible server, which has to give the times of
words (response_format=verbose_json).  Who speaks when comes from Moonshine
Voice, which runs in this script and tells voices apart in any language.

Needs FFmpeg, and the Python package moonshine-voice.  The first run downloads
a small model for the latter.
"""

import argparse
import array
import bisect
import io
import json
import os
import re
import subprocess
import sys
import urllib.error
import urllib.request
import uuid
import wave
from collections import Counter, namedtuple
from itertools import pairwise

RATE = 16000
# The part of a sentence that one speaker must have to get all of it
SAME_SPEAKER = 0.7

# When SPEAKER, a number, talks, in seconds
Line = namedtuple("Line", "start end speaker")
# Some TEXT, with any space around it, said from START to END
Unit = namedtuple("Unit", "start end text")


def read_audio(path):
    """Return the audio of any media file as 16 bit mono samples."""
    command = [
        "ffmpeg",
        "-loglevel",
        "error",
        "-nostdin",
        "-i",
        path,
        "-vn",
        "-ac",
        "1",
        "-ar",
        str(RATE),
        "-f",
        "s16le",
        "-",
    ]
    result = subprocess.run(command, stdout=subprocess.PIPE, check=False)
    if result.returncode != 0:
        sys.exit(f"FFmpeg could not read {path}")
    return array.array("h", result.stdout)


def find_speakers(samples, threshold):
    """Return a list of Line for SAMPLES, with speakers numbered from 0."""
    try:
        from moonshine_voice import download, moonshine_api, transcriber
    except ImportError:
        sys.exit("This needs the Python package moonshine-voice, see the README")
    # Its text is not used, so the smallest model will do
    path, arch = download.get_model_for_language("en", moonshine_api.ModelArch.TINY_STREAMING)
    engine = transcriber.Transcriber(
        model_path=path,
        model_arch=arch,
        options={
            "identify_speakers": "true",
            "skip_transcription": "true",
            "speaker_id_cluster_threshold": str(threshold),
            # Shorter than the default, to notice short pauses.  Each piece
            # between pauses is taken to be by one speaker.
            "vad_window_duration": "0.2",
        },
    )
    try:
        transcript = engine.transcribe_without_streaming(
            [sample / 32768 for sample in samples], RATE
        )
    finally:
        engine.close()
    return [
        Line(line.start_time, line.start_time + line.duration, line.speaker_index)
        for line in transcript.lines
        if line.has_speaker_id
    ]


def split_times(lines, duration, longest):
    """Return (start, end) times that cover DURATION, split between LINES.

    They are at most about LONGEST seconds, unless there is no pause to split in.
    """
    pauses = [(a.end + b.start) / 2 for a, b in pairwise(lines)]
    parts, start = [], 0
    while duration - start > longest:
        # The last pause that is not too late, or else the first after that
        index = bisect.bisect_right(pauses, start + longest)
        if index and pauses[index - 1] > start + longest / 4:
            end = pauses[index - 1]
        elif index < len(pauses):
            end = pauses[index]
        else:
            break
        parts.append((start, end))
        start = end
    parts.append((start, duration))
    return parts


def wav(samples):
    """Return SAMPLES as the contents of a WAV file."""
    if sys.byteorder == "big":
        samples = samples[:]
        samples.byteswap()
    file = io.BytesIO()
    with wave.open(file, "wb") as writer:
        writer.setnchannels(1)
        writer.setsampwidth(2)
        writer.setframerate(RATE)
        writer.writeframes(samples.tobytes())
    return file.getvalue()


def transcribe(samples, args):
    """Return the server's response for SAMPLES."""
    boundary = uuid.uuid4().hex
    body = b""
    for name, value in (
        ("model", args.model),
        ("language", args.language),
        ("response_format", "verbose_json"),
    ):
        body += (
            f'--{boundary}\r\nContent-Disposition: form-data; name="{name}"\r\n\r\n{value}\r\n'
        ).encode()
    body += (
        f'--{boundary}\r\nContent-Disposition: form-data; name="file"; '
        'filename="audio.wav"\r\nContent-Type: audio/wav\r\n\r\n'
    ).encode()
    body += wav(samples) + f"\r\n--{boundary}--\r\n".encode()
    request = urllib.request.Request(
        args.url.rstrip("/") + "/v1/audio/transcriptions",
        body,
        {
            "Content-Type": f"multipart/form-data; boundary={boundary}",
            "Authorization": "Bearer " + os.environ.get("WHISPER_API_KEY", "none"),
        },
    )
    try:
        with urllib.request.urlopen(request, timeout=args.timeout) as response:
            result = json.load(response)
    except urllib.error.HTTPError as error:
        raise OSError(f"{error}: {error.read(500).decode(errors='replace')}") from error
    if not isinstance(result.get("text"), str):
        raise OSError(f"no text in the response: {str(result)[:500]}")
    return result


def units(response, start, end):
    """Return a list of Unit for all text in RESPONSE, for audio from START to END."""
    text = response["text"]
    if text.startswith(" "):
        # From whisper.cpp, where words start with a space, also on new lines.
        # Other line breaks are inside words.
        text = re.sub(r"\n(?! )", "", text)
    timed = []
    for segment in response.get("segments") or []:
        timed += segment.get("words") or [segment]
    timed = timed or response.get("words") or []
    found, position = [], 0
    for item in timed:
        word = (item.get("word") or item.get("text") or "").strip()
        at = text.find(word, position) if word else -1
        # Not much later, which would be another place with the same word
        if at < 0 or at - position > 20:
            continue
        # Models can split words, but speakers do not change inside them
        if not found or at == 0 or text[at - 1].isspace() or not text[at - 1].isalnum():
            found.append([at, start + item["start"], start + item["end"]])
        else:
            found[-1][2] = start + item["end"]
        position = at + len(word)
    if not found:
        return [Unit(start, end, text)] if text.strip() else []
    # What was not found goes with what is before it, so that no text is lost
    starts = [0] + [at for at, _, _ in found[1:]] + [len(text)]
    return [
        Unit(first, last, text[a:b])
        for (_, first, last), (a, b) in zip(found, pairwise(starts), strict=True)
    ]


def speaker_in(lines, start, end):
    """Return who speaks most from START to END, or else closest to it, in LINES."""
    times = Counter()
    for line in lines:
        if line.start < end and line.end > start:
            times[line.speaker] += min(end, line.end) - max(start, line.start)
    if times:
        return times.most_common(1)[0][0]
    middle = (start + end) / 2
    return min(lines, key=lambda line: max(line.start - middle, middle - line.end, 0)).speaker


def assign(all_units, lines):
    """Return a list of [speaker, time, text] turns for ALL_UNITS."""
    speakers = [speaker_in(lines, unit.start, unit.end) if lines else 0 for unit in all_units]
    # Times are not exact, so do not let a word or two of a sentence stray
    first = 0
    for index, unit in enumerate(all_units):
        if re.search(r"[.!?…。！？][\"'”’»)]*\s*$", unit.text) or index == len(all_units) - 1:
            ((common, count),) = Counter(speakers[first : index + 1]).most_common(1)
            if count >= SAME_SPEAKER * (index + 1 - first):
                speakers[first : index + 1] = [common] * (index + 1 - first)
            first = index + 1
    turns = []
    for speaker, unit in zip(speakers, all_units, strict=True):
        if turns and turns[-1][0] == speaker:
            turns[-1][2] += unit.text
        else:
            turns.append([speaker, unit.start, unit.text])
    for turn in turns:
        turn[2] = " ".join(turn[2].split())
    return [turn for turn in turns if turn[2]]


def clock(seconds):
    """Return SECONDS as hours, minutes and seconds."""
    minutes, seconds = divmod(int(seconds), 60)
    hours, minutes = divmod(minutes, 60)
    return f"{hours}:{minutes:02}:{seconds:02}"


def render(turns, names):
    """Return TURNS as text, using NAMES for speakers in order of appearance."""
    order = {}
    result = []
    for speaker, time, text in turns:
        if speaker is None:
            name = "!"
        else:
            number = order.setdefault(speaker, len(order))
            name = names[number] if number < len(names) else f"Speaker {number + 1}"
        result.append(f"[{clock(time)}] {name}: {text}\n")
    return "\n".join(result)


def main():
    """Run the program."""
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="The environment variable WHISPER_API_KEY is used if the server needs a key.",
    )
    parser.add_argument("file", help="audio or video file")
    parser.add_argument("--url", default="http://localhost:13305", help="server (%(default)s)")
    parser.add_argument("--model", default="whisper-v3-turbo-FLM", help="(%(default)s)")
    parser.add_argument("--language", default="en", help="(%(default)s)")
    parser.add_argument(
        "--names",
        default="",
        metavar="A,B,...",
        help="names of the speakers, in the order they first speak",
    )
    parser.add_argument(
        "--threshold",
        type=float,
        default=0.6,
        help="lower if different people are taken for one, higher if"
        " one is taken for several (%(default)s)",
    )
    parser.add_argument(
        "--part",
        type=float,
        default=30,
        metavar="SECONDS",
        help="about how much to send to the server at a time (%(default)s)",
    )
    parser.add_argument(
        "--timeout",
        type=float,
        default=300,
        metavar="SECONDS",
        help="how long to wait for each part (%(default)s)",
    )
    args = parser.parse_args()

    samples = read_audio(args.file)
    duration = len(samples) / RATE
    print(f"Finding speakers in {clock(duration)} of audio...", file=sys.stderr)
    lines = find_speakers(samples, args.threshold)
    print(f"Found {len({line.speaker for line in lines})} speakers", file=sys.stderr)

    turns, pending, failed = [], [], False
    for start, end in split_times(lines, duration, args.part):
        print(f"Transcribing {clock(start)} of {clock(duration)}", file=sys.stderr)
        part = samples[int(start * RATE) : int(end * RATE)]
        try:
            new = units(transcribe(part, args), start, end)
            # Parts have no space between them
            if new:
                pending += [new[0]._replace(text=" " + new[0].text), *new[1:]]
        except (OSError, ValueError) as error:
            print(f"Failed: {error}", file=sys.stderr)
            failed = True
            turns += assign(pending, lines)
            pending = []
            turns.append([None, start, f"Could not transcribe until {clock(end)}"])
    turns += assign(pending, lines)
    names = [name.strip() for name in args.names.split(",") if name.strip()]
    print(render(turns, names), end="")
    if failed:
        sys.exit('Some parts could not be transcribed; they are marked with "!"')


if __name__ == "__main__":
    main()
