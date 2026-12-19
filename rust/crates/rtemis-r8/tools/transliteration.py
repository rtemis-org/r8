"""Write src/name/transliteration.rs, the tables by which clean_names() writes a
name in ASCII and compares names without case and accents.

- TABLE: each letter of the Latin blocks, the Latin ligatures, the fullwidth
  Latin letters and digits, and the superscript and subscript digits and
  letters whose compatibility decomposition (NFKD), without its combining
  marks, is ASCII letters and digits maps to those; the letters of ICAO Doc
  9303, Part 3, table A, that decompose otherwise or not at all map as that
  document gives them. The Cyrillic letters map by table B of the same
  document, one value for every language, a letter with a diacritic by its
  base letter, and the letters that the table lacks or misprints by R8's
  values: `Ь` dropped, `Ђ` d, `Ћ` c, `Ѓ` g, `Һ` h.
- SYMBOLS: the ranges of the symbols outside ASCII, the characters of
  Unicode's general category S (Sm, Sc, Sk, and So), which a cleaning reads as
  a break and states as lost (`°`, `€`, `±`, `№`).
- GREEK: each Greek letter of the monotonic and the polytonic orthography, with
  its base letter and whether it is a capital, carries an accent (tonos, oxia,
  varia, or perispomeni), or carries a dialytika; the micro sign and the ohm
  sign, which decompose to a Greek letter, among them. GREEK_LETTERS: each base
  letter's value in ELOT 743 (ISO 843, Type 2, as the UN's form gives it) and
  its English name, which a Greek letter used as a symbol takes.
- HANGUL_INITIALS, HANGUL_VOWELS, HANGUL_FINALS: the values of the Revised
  Romanization of Korean for the letters of a syllable, by Unicode's order of
  the letters.
- UNITS: the unit symbols whose capital a lowercase letter follows, each read
  as one word where a part of a name equals it.
- FOLD: the letters whose full case folding differs from their lowercase
  (`ς` and `σ`, `ß` and `ss`).

The tables are data of the crate, so that a name cleans to one result in every
host and locale.

Run from the crate's directory: python3 tools/transliteration.py, which
formats the file with rustfmt.
"""

import subprocess
import unicodedata

# ICAO Doc 9303, Part 3, table A, the transliteration of Latin characters: the
# letters whose decomposition does not give it.
ICAO = {
    "Ä": "AE",
    "ä": "ae",
    "Ö": "OE",
    "ö": "oe",
    "Ü": "UE",
    "ü": "ue",
    "Å": "AA",
    "å": "aa",
    "Æ": "AE",
    "æ": "ae",
    "Ø": "OE",
    "ø": "oe",
    "Œ": "OE",
    "œ": "oe",
    "ß": "ss",
    "ẞ": "SS",
    "Þ": "TH",
    "þ": "th",
    "Ð": "D",
    "ð": "d",
    "Đ": "D",
    "đ": "d",
    "Ł": "L",
    "ł": "l",
    "ı": "i",
    "Ħ": "H",
    "ħ": "h",
    "Ŀ": "L",
    "ŀ": "l",
    "Ŋ": "N",
    "ŋ": "n",
    "Ŧ": "T",
    "ŧ": "t",
}

# ICAO Doc 9303, Part 3, table B, the transliteration of Cyrillic characters
# (Eighth Edition, 2021), each letter's value for every language; the
# exceptions of one language that the table states are not read. The table
# prints the glyph `Ћ` in the row of U+0402 `Ђ`, whose value D this table keeps,
# and has no row of `Ћ`, `Ѓ`, or `Ь`; its value C in the row of U+04BA `Һ`
# belongs to `Ћ`. R8's values for these letters close the table.
ICAO_CYRILLIC = {
    "А": "A",
    "Б": "B",
    "В": "V",
    "Г": "G",
    "Ґ": "G",
    "Д": "D",
    "Ђ": "D",
    "Ѓ": "G",
    "Е": "E",
    "Ё": "E",
    "Є": "IE",
    "Ж": "ZH",
    "З": "Z",
    "Ѕ": "DZ",
    "И": "I",
    "І": "I",
    "Ї": "I",
    "Й": "I",
    "Ј": "J",
    "К": "K",
    "Л": "L",
    "Љ": "LJ",
    "М": "M",
    "Н": "N",
    "Њ": "NJ",
    "О": "O",
    "П": "P",
    "Р": "R",
    "С": "S",
    "Т": "T",
    "Ћ": "C",
    "Ќ": "K",
    "У": "U",
    "Ў": "U",
    "Ф": "F",
    "Х": "KH",
    "Ц": "TS",
    "Ч": "CH",
    "Џ": "DZ",
    "Ш": "SH",
    "Щ": "SHCH",
    "Ъ": "IE",
    "Ы": "Y",
    "Ь": "",
    "Э": "E",
    "Ю": "IU",
    "Я": "IA",
    "Ѫ": "U",
    "Ѵ": "Y",
    "Ғ": "G",
    "Һ": "H",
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

# ELOT 743 (ISO 843:1997, Type 2; UN 1987), the value of each base letter of
# Greek, and its English name. The pairs `αυ`, `ευ`, `ηυ`, `ου`, `μπ`, and `γ`
# before `γ`, `ξ`, or `χ` are rules of `name::greek`. `ϝ` and `ϳ` take the
# values of the archaic letters of ISO 843.
GREEK_VALUES = [
    ("α", "a", "alpha"),
    ("β", "v", "beta"),
    ("γ", "g", "gamma"),
    ("δ", "d", "delta"),
    ("ε", "e", "epsilon"),
    ("ζ", "z", "zeta"),
    ("η", "i", "eta"),
    ("θ", "th", "theta"),
    ("ι", "i", "iota"),
    ("κ", "k", "kappa"),
    ("λ", "l", "lambda"),
    ("μ", "m", "mu"),
    ("ν", "n", "nu"),
    ("ξ", "x", "xi"),
    ("ο", "o", "omicron"),
    ("π", "p", "pi"),
    ("ρ", "r", "rho"),
    ("σ", "s", "sigma"),
    ("τ", "t", "tau"),
    ("υ", "y", "upsilon"),
    ("φ", "f", "phi"),
    ("χ", "ch", "chi"),
    ("ψ", "ps", "psi"),
    ("ω", "o", "omega"),
    ("ϝ", "w", "digamma"),
    ("ϳ", "j", "yot"),
]

# The marks of a Greek letter that the transcription reads: an accent, which
# keeps a vowel from the pair it would begin, and the dialytika, which keeps
# `υ` and `ι` from the pair they would end.
ACCENTS = {"̀", "́", "͂", "̀", "́"}
DIALYTIKA = {"̈"}

GREEK_RANGES = [
    (0x00B5, 0x00B5),  # micro sign
    (0x0370, 0x03FF),  # Greek and Coptic
    (0x1F00, 0x1FFF),  # Greek Extended
    (0x2126, 0x2126),  # ohm sign
]

# The Revised Romanization of Korean (2000), by Unicode's order of the 19
# initial consonants, the 21 vowels, and the 27 final consonants after none.
HANGUL_INITIALS = [
    "g",
    "kk",
    "n",
    "d",
    "tt",
    "r",
    "m",
    "b",
    "pp",
    "s",
    "ss",
    "",
    "j",
    "jj",
    "ch",
    "k",
    "t",
    "p",
    "h",
]
HANGUL_VOWELS = [
    "a",
    "ae",
    "ya",
    "yae",
    "eo",
    "e",
    "yeo",
    "ye",
    "o",
    "wa",
    "wae",
    "oe",
    "yo",
    "u",
    "wo",
    "we",
    "wi",
    "yu",
    "eu",
    "ui",
    "i",
]
# A final consonant at a word's end, by its sound: ㄱ ㄲ ㄳ ㄺ ㅋ k; ㄴ ㄵ ㄶ n;
# ㄷ ㅅ ㅆ ㅈ ㅊ ㅌ ㅎ t; ㄹ ㄼ ㄽ ㄾ ㅀ l; ㅁ ㄻ m; ㅂ ㅄ ㄿ ㅍ p; ㅇ ng.
HANGUL_FINALS = [
    "",
    "k",
    "k",
    "k",
    "n",
    "n",
    "n",
    "t",
    "l",
    "k",
    "m",
    "l",
    "l",
    "l",
    "p",
    "l",
    "m",
    "p",
    "p",
    "t",
    "t",
    "ng",
    "t",
    "t",
    "k",
    "t",
    "p",
    "t",
]

# The unit symbols whose capital a lowercase letter follows, as written in
# clinical and laboratory names; a part of a name that equals one is one word.
UNITS = [
    "mmHg",
    "cmH2O",
    "mmH2O",
    "kPa",
    "hPa",
    "MPa",
    "GPa",
    "mEq",
    "mOsm",
    "kDa",
    "kWh",
    "mGy",
    "cGy",
    "mSv",
    "uSv",
    "kHz",
    "MHz",
    "GHz",
    "keV",
    "MeV",
    "GeV",
    "kBq",
    "MBq",
    "GBq",
]


def mapped(c):
    if c in ICAO:
        return ICAO[c]
    if not c.isalnum():
        return None
    base = "".join(
        ch
        for ch in unicodedata.normalize("NFKD", c)
        if not unicodedata.category(ch).startswith("M")
    )
    if base and all(ch.isascii() and ch.isalnum() for ch in base):
        return base
    return None


def cyrillic(c):
    """The value of a Cyrillic letter: table B's, or its base letter's."""
    if c in ICAO_CYRILLIC:
        return ICAO_CYRILLIC[c]
    if c.upper() in ICAO_CYRILLIC and c.upper() != c:
        return ICAO_CYRILLIC[c.upper()].lower()
    base = unicodedata.normalize("NFD", c)[0]
    if base != c:
        return cyrillic(base)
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


def greek_rows():
    """Each Greek letter: its code point, its base letter in lowercase, and its
    flags (1, a capital; 2, an accent; 4, a dialytika)."""
    bases = {b for b, _, _ in GREEK_VALUES} | {"ς", "ϲ"}
    rows = []
    for lo, hi in GREEK_RANGES:
        for cp in range(lo, hi + 1):
            c = chr(cp)
            if not unicodedata.category(c).startswith("L"):
                continue
            d = unicodedata.normalize("NFKD", c)
            base, marks = d[0], set(d[1:])
            lower = base.lower()
            if lower not in bases:
                continue
            if lower in ("ς", "ϲ"):
                lower = "σ"
            flags = (
                (1 if base.isupper() else 0)
                | (2 if marks & ACCENTS else 0)
                | (4 if marks & DIALYTIKA else 0)
            )
            rows.append((cp, lower, flags))
    return rows


def fold_rows():
    """The characters, other than marks, that are their own canonical
    decomposition and whose full case folding differs from their lowercase,
    with the folding without its marks."""
    rows = []
    for cp in range(0x110000):
        if 0xD800 <= cp <= 0xDFFF:
            continue
        c = chr(cp)
        if unicodedata.category(c).startswith("M"):
            continue
        if unicodedata.normalize("NFD", c) != c:
            continue
        f = "".join(
            ch
            for ch in unicodedata.normalize("NFD", c.casefold())
            if not unicodedata.category(ch).startswith("M")
        )
        if f != c.lower():
            rows.append((cp, f))
    return rows


def rust_str(s):
    return (
        '"'
        + "".join(
            ch
            if ch.isascii() and ch.isprintable() and ch not in '"\\'
            else f"\\u{{{ord(ch):04x}}}"
            for ch in s
        )
        + '"'
    )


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
    for cp in range(0x0400, 0x0500):
        c = chr(cp)
        if c.isalpha():
            to = cyrillic(c)
            if to is not None:
                rows.append((cp, to))
    rows.sort()
    lines = [
        "//! The tables by which a clean name is written in ASCII and names compare",
        "//! without case and accents, written by `tools/transliteration.py` from",
        "//! Unicode "
        + unicodedata.unidata_version
        + "; edit the script, not this file.",
        "",
        "/// The letters and digits that a clean name writes in ASCII, by code point,",
        "/// in increasing order: Latin by ICAO Doc 9303, table A, and by the",
        "/// compatibility decomposition; Cyrillic by table B.",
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
    greek = greek_rows()
    lines += [
        "",
        "/// The Greek letters of the monotonic and the polytonic orthography, by",
        "/// code point in increasing order: the base letter in lowercase (`σ` for",
        "/// `ς` and `ϲ`), and the flags 1 (a capital), 2 (an accent: tonos, oxia,",
        "/// varia, or perispomeni), and 4 (a dialytika).",
        "pub(super) const GREEK: &[(char, char, u8)] = &[",
    ]
    for cp, base, flags in greek:
        lines.append(f"    ('\\u{{{cp:04x}}}', '\\u{{{ord(base):04x}}}', {flags}),")
    lines.append("];")
    lines += [
        "",
        "/// Each base letter of Greek: its value in ELOT 743 and its English name.",
        "pub(super) const GREEK_LETTERS: &[(char, &str, &str)] = &[",
    ]
    for base, value, name in GREEK_VALUES:
        lines.append(f'    (\'\\u{{{ord(base):04x}}}\', "{value}", "{name}"),')
    lines.append("];")
    for name, values, doc in [
        (
            "HANGUL_INITIALS",
            HANGUL_INITIALS,
            "The Revised Romanization of the 19 initial consonants of Hangul.",
        ),
        (
            "HANGUL_VOWELS",
            HANGUL_VOWELS,
            "The Revised Romanization of the 21 vowels of Hangul.",
        ),
        (
            "HANGUL_FINALS",
            HANGUL_FINALS,
            (
                "The Revised Romanization of no final consonant and the 27 final\n"
                "/// consonants of Hangul at a word's end."
            ),
        ),
    ]:
        lines += [
            "",
            f"/// {doc}",
            f"pub(super) const {name}: [&str; {len(values)}] = [",
        ]
        lines.append("    " + ", ".join(f'"{v}"' for v in values) + ",")
        lines.append("];")
    lines += [
        "",
        "/// The unit symbols whose capital a lowercase letter follows, each one word",
        "/// where a part of a name equals it, in increasing order.",
        "pub(super) const UNITS: &[&str] = &[",
    ]
    for u in sorted(UNITS):
        lines.append(f'    "{u}",')
    lines.append("];")
    fold = fold_rows()
    lines += [
        "",
        "/// The characters whose full case folding, without its marks, differs from",
        "/// their lowercase, by code point in increasing order.",
        "pub(super) const FOLD: &[(char, &str)] = &[",
    ]
    for cp, f in fold:
        lines.append(f"    ('\\u{{{cp:04x}}}', {rust_str(f)}),")
    lines.append("];")
    lines.append("")
    with open("src/name/transliteration.rs", "w", encoding="utf-8") as f:
        f.write("\n".join(lines))
    subprocess.run(
        ["rustfmt", "--edition", "2024", "src/name/transliteration.rs"], check=True
    )
    print(
        len(rows),
        "entries,",
        len(symbols),
        "ranges of symbols,",
        len(greek),
        "Greek letters,",
        len(fold),
        "foldings",
    )


if __name__ == "__main__":
    main()
