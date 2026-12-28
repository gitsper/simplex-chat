#!/usr/bin/env python3
# Generates the desktop emoji picker data from Unicode emoji-test.txt.
# Emoji version must not exceed the bundled NotoColorEmoji font (2.038 covers Emoji 15.0):
#   curl -O https://unicode.org/Public/emoji/15.0/emoji-test.txt
#   python3 scripts/desktop/generate-emoji-data.py emoji-test.txt apps/multiplatform/common/src/desktopMain/resources/emoji/emoji.txt
# Output: "@<group>" lines followed by "<emoji>\t<name>" lines, in CLDR order.
# An emoji that has skin tone variants gets a third field: its variant with the light skin tone (U+1F3FB) in every
# modifiable position; the app makes the other tones by replacing that modifier.

import sys

SKIPPED_GROUPS = {"Component"}
SKIN_TONE_MODIFIERS = {0x1F3FB, 0x1F3FC, 0x1F3FD, 0x1F3FE, 0x1F3FF}
LIGHT_SKIN_TONE = 0x1F3FB
EMOJI_PRESENTATION_SELECTOR = 0xFE0F


def without_tones(code_points):
    return tuple(c for c in code_points if c not in SKIN_TONE_MODIFIERS and c != EMOJI_PRESENTATION_SELECTOR)


def light_tone_variants(lines):
    # emoji without tones -> its variant where every modifier is light (mixed tones, as in couples, are skipped)
    variants = {}
    for line in lines:
        if not line.strip() or line.startswith("#"):
            continue
        codes, rest = line.split(";", 1)
        if rest.split("#", 1)[0].strip() != "fully-qualified":
            continue
        code_points = [int(c, 16) for c in codes.split()]
        modifiers = SKIN_TONE_MODIFIERS.intersection(code_points)
        if modifiers == {LIGHT_SKIN_TONE}:
            key = without_tones(code_points)
            if key in variants:
                raise ValueError("two light skin tone variants of " + "".join(map(chr, key)))
            variants[key] = "".join(map(chr, code_points))
    return variants


def parse(lines, variants):
    group = None
    for line in lines:
        line = line.rstrip("\n")
        if line.startswith("# group: "):
            group = line[len("# group: "):]
            if group not in SKIPPED_GROUPS:
                yield "@" + group
        elif line and not line.startswith("#") and group not in SKIPPED_GROUPS:
            codes, rest = line.split(";", 1)
            status, comment = rest.split("#", 1)
            if status.strip() != "fully-qualified":
                continue
            code_points = [int(c, 16) for c in codes.split()]
            if SKIN_TONE_MODIFIERS.intersection(code_points):
                continue
            # comment is "<emoji> E<version> <name>"
            name = comment.strip().split(" ", 2)[2]
            toned = variants.get(without_tones(code_points))
            yield "".join(map(chr, code_points)) + "\t" + name + ("\t" + toned if toned else "")


def main():
    src, dst = sys.argv[1], sys.argv[2]
    with open(src, encoding="utf-8") as f:
        lines = f.readlines()
    out = list(parse(lines, light_tone_variants(lines)))
    with open(dst, "w", encoding="utf-8", newline="\n") as f:
        f.write("\n".join(out) + "\n")


if __name__ == "__main__":
    main()
