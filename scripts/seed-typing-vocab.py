#!/usr/bin/env python3
"""Seed data/typing-vocab/ from curated data/topik-vocab/ words.

Generates level 1 sub-levels (11-19), level 2 and level 3 files matching
the TypingVocabFile schema: { "level": N, "name": ..., "description": ...,
"words": [{"korean", "english", "romanization"}, ...] }.

Run from the repo root:  python3 scripts/seed-typing-vocab.py
"""
import json
import os

# ---------------------------------------------------------------------------
# Hangul syllable decomposition tables (Unicode formula:
# code = initial*588 + vowel*28 + final)
# ---------------------------------------------------------------------------

INITIALS = "ㄱㄲㄴㄷㄸㄹㅁㅂㅃㅅㅆㅇㅈㅉㅊㅋㅌㅍㅎ"

VOWELS = [
    "ㅏ", "ㅐ", "ㅑ", "ㅒ", "ㅓ", "ㅔ", "ㅕ", "ㅖ", "ㅗ",
    ["ㅗ", "ㅏ"], ["ㅗ", "ㅐ"], ["ㅗ", "ㅣ"], "ㅛ", "ㅜ",
    ["ㅜ", "ㅓ"], ["ㅜ", "ㅔ"], ["ㅜ", "ㅣ"], "ㅠ", "ㅡ",
    ["ㅡ", "ㅣ"], "ㅣ",
]

FINALS = [
    [], ["ㄱ"], ["ㄲ"], ["ㄱ", "ㅅ"], ["ㄴ"], ["ㄴ", "ㅈ"], ["ㄴ", "ㅎ"],
    ["ㄷ"], ["ㄹ"], ["ㄹ", "ㄱ"], ["ㄹ", "ㅁ"], ["ㄹ", "ㅂ"], ["ㄹ", "ㅅ"],
    ["ㄹ", "ㅌ"], ["ㄹ", "ㅍ"], ["ㄹ", "ㅎ"], ["ㅁ"], ["ㅂ"], ["ㅅ", "ㅂ"],
    ["ㅅ"], ["ㅆ"], ["ㅇ"], ["ㅈ"], ["ㅊ"], ["ㅋ"], ["ㅌ"], ["ㅍ"], ["ㅎ"],
]

HOME_ROW = set("ㅁㄴㅇㄹㅎ") | set("ㅗㅓㅏㅣ")
TOP_ROW = set("ㅂㅈㄷㄱㅅ") | set("ㅛㅕㅑㅐㅔ")
LEVEL3_KEYS = HOME_ROW | TOP_ROW


def syllable_jamos(ch):
    """Constituent jamo of a Hangul syllable, or None if not a syllable."""
    code = ord(ch) - 0xAC00
    if not (0 <= code < 11172):
        return None
    initial = INITIALS[code // 588]
    vowel = VOWELS[(code % 588) // 28]
    final = FINALS[code % 28]
    jamo = [initial]
    jamo.extend(vowel if isinstance(vowel, list) else [vowel])
    jamo.extend(final)
    return jamo


def word_jamos(word):
    """All jamo of a word; None if any character is not a syllable."""
    out = []
    for ch in word:
        jamo = syllable_jamos(ch)
        if jamo is None:
            return None
        out.extend(jamo)
    return out


def syllable_count(word):
    return sum(1 for ch in word if 0xAC00 <= ord(ch) < 0xD7A3)


def has_batchim(word, index):
    for ch in word:
        code = ord(ch) - 0xAC00
        if 0 <= code < 11172 and code % 28 == index:
            return True
    return False


def any_batchim(word):
    for ch in word:
        code = ord(ch) - 0xAC00
        if 0 <= code < 11172 and code % 28 != 0:
            return True
    return False


def no_batchim(word):
    for ch in word:
        code = ord(ch) - 0xAC00
        if 0 <= code < 11172 and code % 28 != 0:
            return False
    return True


def subset_of(word, allowed):
    jamo = word_jamos(word)
    return jamo is not None and set(jamo) <= allowed


def load_topik(*levels):
    words = []
    for level in levels:
        path = f"data/topik-vocab/level{level}.json"
        with open(path, encoding="utf-8") as f:
            for entry in json.load(f):
                english = entry.get("english") or [""]
                words.append({
                    "korean": entry["korean"],
                    "english": english[0],
                    "romanization": entry.get("romanization", ""),
                })
    return words


# ---------------------------------------------------------------------------
# Seed data
# ---------------------------------------------------------------------------

JAMO_SOUND = {
    "ㄱ": "g", "ㄴ": "n", "ㄷ": "d", "ㄹ": "l", "ㅁ": "m", "ㅂ": "b",
    "ㅅ": "s", "ㅇ": "ng", "ㅈ": "j", "ㅎ": "h",
    "ㅏ": "a", "ㅓ": "eo", "ㅗ": "o", "ㅣ": "i",
}

DRILLS = [
    ("ㅁㅁㅁ", "m"), ("ㄴㄴㄴ", "n"), ("ㅇㅇㅇ", "ng"), ("ㄹㄹㄹ", "l"),
    ("ㅎㅎㅎ", "h"), ("ㅂㅂㅂ", "b"), ("ㅅㅅㅅ", "s"), ("ㄱㄱㄱ", "g"),
    ("ㅏㅏㅏ", "a"), ("ㅓㅓㅓ", "eo"), ("ㅗㅗㅗ", "o"), ("ㅣㅣㅣ", "i"),
]

HOME_ROW_SYLLABLES = [
    ("나", "na"), ("너", "neo"), ("노", "no"), ("누", "nu"),
    ("마", "ma"), ("머", "meo"), ("미", "mi"), ("모", "mo"), ("무", "mu"),
    ("아", "a"), ("어", "eo"), ("오", "o"), ("우", "u"), ("이", "i"),
    ("하", "ha"), ("허", "heo"), ("호", "ho"), ("후", "hu"), ("히", "hi"),
]

HOME_ROW_WORDS = [
    ("나무", "tree"), ("하나", "one"), ("아이", "child"),
    ("어머니", "mother"), ("온라인", "online"), ("오이", "cucumber"),
    ("노랑", "yellow"), ("나비", "butterfly"),
]

LEVEL3_FALLBACK = [
    ("고기", "meat"), ("시간", "time"), ("바다", "sea"),
    ("가방", "bag"), ("나라", "country"), ("사이", "between"),
    ("고개", "hill"), ("바지", "pants"),
]

CVC_FALLBACK = {
    14: [("산", "mountain"), ("눈", "eye"), ("한", "one"), ("분", "part"),
         ("민", "citizen"), ("전", "electric"), ("안", "inside")],
    15: [("침", "saliva"), ("심", "heart"), ("힘", "strength"),
         ("음", "sound"), ("담", "bag")],
    16: [("강", "river"), ("공", "ball"), ("동", "east"), ("왕", "king")],
    17: [("살", "age"), ("물", "water"), ("팔", "arm"), ("달", "moon"),
         ("별", "star")],
}


def dedup(words):
    seen = set()
    out = []
    for w in words:
        if w["korean"] not in seen:
            seen.add(w["korean"])
            out.append(w)
    return out


def pick(topik_words, predicate, fallback, minimum):
    chosen = [w for w in topik_words if predicate(w["korean"])]
    if len(chosen) < minimum:
        chosen.extend({"korean": k, "english": e, "romanization": e}
                      for k, e in fallback)
    return dedup(chosen)[:12]


def write_file(level, name, description, words):
    payload = {
        "level": level,
        "name": name,
        "description": description,
        "words": [{"korean": w["korean"], "english": w["english"],
                   "romanization": w.get("romanization", "")} for w in words],
    }
    os.makedirs("data/typing-vocab", exist_ok=True)
    filename = {
        11: "level1.1-drills.json", 12: "level1.2-cv.json",
        13: "level1.3-cv-pairs.json", 14: "level1.4-cvc-n.json",
        15: "level1.5-cvc-m.json", 16: "level1.6-cvc-ng.json",
        17: "level1.7-cvc-l.json", 18: "level1.8-cvc-mixed.json",
        19: "level1.9-words.json", 2: "level2-cv.json", 3: "level3-toprow.json",
    }[level]
    path = os.path.join("data/typing-vocab", filename)
    with open(path, "w", encoding="utf-8") as f:
        json.dump(payload, f, ensure_ascii=False, indent=2)
        f.write("\n")
    print(f"wrote {path} ({len(payload['words'])} words)")


def main():
    topik123 = load_topik(1, 2, 3)

    # Level 11: single-jamo finger drills
    write_file(11, "1.1 Finger Drills",
               "Press each key alone: jamo repeated three times.",
               [{"korean": k, "english": e, "romanization": e} for k, e in DRILLS])

    # Level 12: home-row CV syllables
    write_file(12, "1.2 CV Syllables",
               "Home-row consonants with home-row vowels: 나 너 마 아.",
               [{"korean": k, "english": r, "romanization": r}
                for k, r in HOME_ROW_SYLLABLES])

    # Level 13: two-syllable words without batchim
    write_file(13, "1.3 CV Pairs",
               "Two-syllable words, no batchim.",
               pick(topik123,
                    lambda w: syllable_count(w) == 2 and no_batchim(w),
                    HOME_ROW_WORDS, 5))

    # Levels 14-17: words with a specific batchim
    batchim_index = {14: 4, 15: 16, 16: 21, 17: 8}  # ㄴ ㅁ ㅇ ㄹ
    names = {
        14: ("1.4 CVC (ㄴ)", "Words with ㄴ batchim: 산 눈 한."),
        15: ("1.5 CVC (ㅁ)", "Words with ㅁ batchim: 침 심 힘."),
        16: ("1.6 CVC (ㅇ)", "Words with ㅇ batchim: 강 공 동."),
        17: ("1.7 CVC (ㄹ)", "Words with ㄹ batchim: 살 물 달."),
    }
    for level, index in batchim_index.items():
        name, description = names[level]
        write_file(level, name, description,
                   pick(topik123,
                        lambda w, i=index: has_batchim(w, i),
                        CVC_FALLBACK[level], 3))

    # Level 18: mixed batchim
    write_file(18, "1.8 CVC Mixed",
               "Any batchim pattern.",
               pick(topik123, any_batchim, CVC_FALLBACK[14], 5))

    # Level 19: home-row-only words
    write_file(19, "1.9 Home Row Words",
               "Words using only home-row jamo: ㅁ ㄴ ㅇ ㄹ ㅎ ㅗ ㅓ ㅏ ㅣ.",
               pick(topik123,
                    lambda w: subset_of(w, HOME_ROW),
                    HOME_ROW_WORDS, 3))

    # Level 2: simple syllables (home-row keys forming syllables/words)
    level2_words = ([{"korean": k, "english": r, "romanization": r}
                     for k, r in HOME_ROW_SYLLABLES[:10]]
                    + [{"korean": k, "english": e, "romanization": e}
                       for k, e in HOME_ROW_WORDS])
    write_file(2, "2 Simple Syllables",
               "Combine consonants and vowels: 나 너 아 오 이.",
               level2_words)

    # Level 3: top-row words (home row + top row keys)
    write_file(3, "3 Top Row",
               "Add top row: ㅂ ㅈ ㄷ ㄱ ㅅ ㅛ ㅕ ㅑ ㅐ ㅔ.",
               pick(topik123,
                    lambda w: subset_of(w, LEVEL3_KEYS),
                    LEVEL3_FALLBACK, 3))


if __name__ == "__main__":
    main()