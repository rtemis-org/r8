"""Write src/name/transliteration.rs, the table of letters that clean_names()
transliterates to ASCII.

Each letter of the Latin blocks, the Latin ligatures, the fullwidth Latin
letters and digits, and the superscript and subscript digits and letters whose
compatibility decomposition (NFKD), without its combining marks, is ASCII letters
and digits maps to those; the letters of ICAO Doc 9303 that decompose otherwise
or not at all map as that document gives them. The table is data of the crate,
so that a name cleans to one result in every host and locale.

The same file holds the ranges of the symbols outside ASCII, the characters of
Unicode's general category S (Sm, Sc, Sk, and So), which a cleaning reads as a
break and states as lost (`°`, `€`, `±`, `№`).

Run from the crate's directory: python3 tools/transliteration.py
"""

import unicodedata

# ICAO Doc 9303, Part 3, the transliteration of Latin characters: the letters
# whose decomposition does not give it.
ICAO = {
    "Ä": "AE", "ä": "ae", "Ö": "OE", "ö": "oe",
    "Ü": "UE", "ü": "ue", "Å": "AA", "å": "aa",
    "Æ": "AE", "æ": "ae", "Ø": "OE", "ø": "oe",
    "Œ": "OE", "œ": "oe", "ß": "ss", "ẞ": "SS",
    "Þ": "TH", "þ": "th", "Ð": "D", "ð": "d",
    "Đ": "D", "đ": "d", "Ł": "L", "ł": "l",
    "ı": "i", "Ħ": "H", "ħ": "h", "Ŀ": "L",
    "ŀ": "l", "Ŋ": "N", "ŋ": "n", "Ŧ": "T",
    "ŧ": "t",
}

RANGES = [
    (0x00AA, 0x00BF),  # feminine and masculine ordinals, superscript digits
    (0x00C0, 0x024F),  # Latin-1 Supplement, Latin Extended-A and -B
    (0x1E00, 0x1EFF),  # Latin Extended Additional
    (0x2070, 0x209F),  # superscripts and subscripts
    (0x2C60, 0x2C7F),  # Latin Extended-C
    (0xA720, 0xA7FF),  # Latin Extended-D
    (0xFB00, 0xFB06),  # Latin ligatures
    (0xFF10, 0xFF5A),  # fullwidth digits and Latin letters
]


def mapped(c):
    if c in ICAO:
        return ICAO[c]
    if not c.isalnum():
        return None
    base = "".join(
        ch for ch in unicodedata.normalize("NFKD", c)
        if not unicodedata.category(ch).startswith("M")
    )
    if base and all(ch.isascii() and ch.isalnum() for ch in base):
        return base
    return None


def symbol_ranges():
    """The ranges of the characters outside ASCII of the general category S."""
    out = []
    start = None
    for cp in range(0x80, 0x110000):
        symbol = unicodedata.category(chr(cp)).startswith("S")
        if symbol and start is None:
            start = cp
        if not symbol and start is not None:
            out.append((start, cp - 1))
            start = None
    if start is not None:
        out.append((start, 0x10FFFF))
    return out


def main():
    rows = []
    for lo, hi in RANGES:
        for cp in range(lo, hi + 1):
            to = mapped(chr(cp))
            if to is not None:
                rows.append((cp, to))
    for c, to in ICAO.items():
        if all(cp != ord(c) for cp, _ in rows):
            rows.append((ord(c), to))
    rows.sort()
    lines = [
        "//! The table of letters that a clean name writes in ASCII, and the ranges of",
        "//! the symbols that a cleaning states as lost, written by",
        "//! `tools/transliteration.py` from Unicode "
        + unicodedata.unidata_version + "; edit the script, not this file.",
        "",
        "/// The letters and digits that a clean name writes in ASCII, by code point,",
        "/// in increasing order.",
        "pub(super) const TABLE: &[(char, &str)] = &[",
    ]
    for cp, to in rows:
        lines.append(f"    ('\\u{{{cp:04x}}}', \"{to}\"),")
    lines.append("];")
    symbols = symbol_ranges()
    lines += [
        "",
        "/// The symbols outside ASCII, the characters of Unicode's general category S",
        "/// (Sm, Sc, Sk, and So), as inclusive ranges of code points in",
        "/// increasing order.",
        "pub(super) const SYMBOLS: &[(char, char)] = &[",
    ]
    for lo, hi in symbols:
        lines.append(f"    ('\\u{{{lo:04x}}}', '\\u{{{hi:04x}}}'),")
    lines.append("];")
    lines.append("")
    with open("src/name/transliteration.rs", "w", encoding="utf-8") as f:
        f.write("\n".join(lines))
    print(len(rows), "entries,", len(symbols), "ranges of symbols")


if __name__ == "__main__":
    main()
