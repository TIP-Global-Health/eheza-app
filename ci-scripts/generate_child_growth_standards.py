#!/usr/bin/env python3
"""Write the WHO tables of the child growth check from WHO's own files.

    python3 ci-scripts/generate_child_growth_standards.py --download <folder>
    python3 ci-scripts/generate_child_growth_standards.py <folder>
    python3 ci-scripts/generate_child_growth_standards.py --check <folder>
"""

import argparse
import csv
import hashlib
import json
import re
import sys
import urllib.request
import xml.etree.ElementTree as ElementTree
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parent.parent
ELM_MODULE = REPO / "client/src/elm/ChildGrowth/Standards.elm"
MUAC_TEXT = REPO / "client/src/assets/z-score/acanthro.txt"
MUAC_JSON = (
    REPO / "server/hedley/modules/custom/hedley_zscore/json/acanthro.json"
)
# The sha256 of the files above, so that a changed value is noticed without
# WHO's files.
CHECKSUMS = REPO / "ci-scripts/child_growth_standards.sha256"

WHO = (
    "https://cdn.who.int/media/docs/default-source/child-growth/"
    "child-growth-standards/indicators/"
)

# Measure, sex, months between the two measurements, address and sha256.
INCREMENT_FILES = (
    (
        "length",
        "boys",
        2,
        "length-velocity/ttt_length_boys_2mon_z.xlsx?sfvrsn=255408ca_9",
        "19831984d62878cf484be81c4c4454d92853b249326cc42d96572a218b3d3182",
    ),
    (
        "length",
        "boys",
        3,
        "length-velocity/ttt_length_boys_3mon_z.xlsx?sfvrsn=beb78186_9",
        "5a7951b40be2e940cf20d7d2ca7e6001515ac047c4cad4bce44db1ca17bb8851",
    ),
    (
        "length",
        "boys",
        4,
        "length-velocity/ttt_length_boys_4mon_z.xlsx?sfvrsn=d809c6c2_9",
        "449783ce6691f43c4b7d53c698589da3f5576474fe83ff9a7ca6d66c38141e31",
    ),
    (
        "length",
        "boys",
        6,
        "length-velocity/ttt_length_boys_6mon_z.xlsx?sfvrsn=3b63c227_7",
        "74d405f57bd1a9f6e67e8328cfa087df50b30ed9b5b7ed5df50775f678f5045a",
    ),
    (
        "length",
        "girls",
        2,
        "length-velocity/ttt_length_girls_2mon_z.xlsx?sfvrsn=fce434f1_9",
        "a9f767dac212732b37913dee30e4887d8e25bb0f8a437041db6628e73140defc",
    ),
    (
        "length",
        "girls",
        3,
        "length-velocity/ttt_length_girls_3mon_z.xlsx?sfvrsn=1f745fe5_7",
        "b6da72b3889db7d393e8ea5564945fff858045aeb22596374954ee05916acc35",
    ),
    (
        "length",
        "girls",
        4,
        "length-velocity/ttt_length_girls_4mon_z.xlsx?sfvrsn=64a8066_7",
        "a5ccf56276ea83aaefec9f155c8d1b99f825aa551a0a5de1b02f4aea1ea93054",
    ),
    (
        "length",
        "girls",
        6,
        "length-velocity/ttt_length_girls_6mon_z.xlsx?sfvrsn=2f28095f_7",
        "26f1ec3ba5c773246e0feb34047f9976d5d4b7d70a0a602e59c6dd5c6578813f",
    ),
    (
        "weight",
        "boys",
        1,
        "weight-velocity/ttt-weight-boys-1mon-z.xlsx?sfvrsn=96b0a570_7",
        "191b598cfb762c1a8a57e534235ff1048ff1e20c7a039728ea60d89b8b9a957e",
    ),
    (
        "weight",
        "boys",
        2,
        "weight-velocity/ttt-weight-boys-2mon-z.xlsx?sfvrsn=f46e16da_7",
        "cd69ce7b699c712dc23f3ac6d7fac6fa09dfbfb1ab8580243a23eaf4a153d524",
    ),
    (
        "weight",
        "boys",
        3,
        "weight-velocity/ttt-weight-boys-3mon-z.xlsx?sfvrsn=6b98a969_5",
        "39f51c0745b35e1ddf518518bfafaec96088d44bbc9c684c1ae427a0fd31e636",
    ),
    (
        "weight",
        "boys",
        4,
        "weight-velocity/ttt_weight_boys_4mon_z.xlsx?sfvrsn=4e8a2336_9",
        "da5533441acaed97d2a60b72c3775964e84008144ffff6346587f37448287dd7",
    ),
    (
        "weight",
        "boys",
        6,
        "weight-velocity/ttt_weight_boys_6mon_z.xlsx?sfvrsn=70af3bc0_11",
        "1bf8a5c06fc36a7ae4172e0aa178211113a19cfaf442031ef1c24a7c28f93cd8",
    ),
    (
        "weight",
        "girls",
        1,
        "weight-velocity/ttt-weight-girls-1mon-z.xlsx?sfvrsn=d2c6d0df_5",
        "ed310f13f46890b857045254adc50d2c86526932ed08a7991564c8f41fe90170",
    ),
    (
        "weight",
        "girls",
        2,
        "weight-velocity/ttt-weight-girls-2mon-z.xlsx?sfvrsn=fc163d74_7",
        "856c5a5da7ef30d43ba04dbd89ee255b6d92fd6dbecf1d5570fb65fd37901c5e",
    ),
    (
        "weight",
        "girls",
        3,
        "weight-velocity/ttt-weight-girls-3mon-z.xlsx?sfvrsn=4b06e34c_5",
        "39fb8de7204f10df8fbd871ac3b2122a3f092639674d214c6f1ded4732b2abfb",
    ),
    (
        "weight",
        "girls",
        4,
        "weight-velocity/ttt_weight_girls_4mon_z.xlsx?sfvrsn=33002931_7",
        "fb893a680f855a0db290a2fff05c21f84abc2131c43d1282cf847dc42d155e4e",
    ),
    (
        "weight",
        "girls",
        6,
        "weight-velocity/ttt_weight_girls_6mon_z.xlsx?sfvrsn=fdf77440_7",
        "debdda5a56d79d1df38d849b812e8b542c223b726c9f6b41500b01044a9fcc55",
    ),
)

# Sex, address and sha256.
MUAC_FILES = (
    (
        "boys",
        "arm-circumference-for-age/expanded-tables/acfa-boys-zscore-expanded-tables.xlsx?sfvrsn=76ed87fa_10",
        "20066947ff80fb5d7718dcae4ead71b4eb747c1d4fd871bdb3434b28dc6d303c",
    ),
    (
        "girls",
        "arm-circumference-for-age/expanded-tables/acfa-girls-zscore-expanded-tables.xlsx?sfvrsn=31a482c5_8",
        "ebbfac8c73a017914c970e513bcb0534789c3ad97c5a71ab41a48c2b1b7bba5d",
    ),
)

MUAC_DAYS = range(91, 1857)

# The age, in months, at which the tables end.
LAST_MONTH = {1: 12, 2: 24, 3: 24, 4: 24, 6: 24}

# In the order Elm lists them, alphabetical.
TABLES = (
    ("FourMonths", 4),
    ("OneMonth", 1),
    ("SixMonths", 6),
    ("ThreeMonths", 3),
    ("TwoMonths", 2),
)
GENDERS = (("Female", "girls"), ("Male", "boys"))
SEX_CODES = (("1", "boys"), ("2", "girls"))

SHEET = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"


class SourceError(Exception):
    """A WHO file that is not what this script expects."""


def file_name(address):
    return address.split("?")[0].rsplit("/", 1)[-1]


def verified(content, address, sha256):
    if hashlib.sha256(content).hexdigest() != sha256:
        raise SourceError(f"{file_name(address)}: the sha256 differs")
    return content


def sources():
    for *_, address, sha256 in INCREMENT_FILES + MUAC_FILES:
        yield address, sha256


def download(folder):
    folder.mkdir(parents=True, exist_ok=True)
    for address, sha256 in sources():
        request = urllib.request.Request(
            WHO + address, headers={"User-Agent": "Mozilla/5.0"}
        )
        with urllib.request.urlopen(request, timeout=60) as response:
            content = verified(response.read(), address, sha256)
        (folder / file_name(address)).write_bytes(content)


def read_rows(folder, address, sha256):
    """The rows of the file's only sheet, as dictionaries by column name."""
    path = folder / file_name(address)
    verified(path.read_bytes(), address, sha256)
    with zipfile.ZipFile(path) as archive:
        strings = [
            "".join(text.text or "" for text in item.iter(f"{SHEET}t"))
            for item in ElementTree.fromstring(
                archive.read("xl/sharedStrings.xml")
            )
        ]
        sheet = ElementTree.fromstring(
            archive.read("xl/worksheets/sheet1.xml")
        )

    def value(cell):
        text = cell.findtext(f"{SHEET}v", default="")
        return strings[int(text)] if cell.get("t") == "s" else text

    header, *rows = [
        [value(cell) for cell in row] for row in sheet.iter(f"{SHEET}row")
    ]
    return [dict(zip(header, row)) for row in rows]


def value_at_sd(row, sd):
    """The value WHO's L, M and S give at the number of SDs."""
    l, m, s = (float(row[column]) for column in "LMS")
    return m * (1 + l * s * sd) ** (1 / l) - float(row.get("Delta", 0))


def check_printed(name, row, column, sd, step):
    """Refuse a printed value that L, M and S do not round to."""
    if abs(float(row[column]) - value_at_sd(row, sd)) > step / 2 + step / 100:
        raise SourceError(f"{name}: {column} does not match L, M and S: {row}")


def interval_name(start, months):
    if months > 1:
        return f"{start}-{start + months} mo"
    if start == 0:
        return "0 – 4 wks"
    if start == 1:
        return "4 wks – 2 mo"
    return f"{start} – {start + 1} mo"


def read_increments(folder, measure, months, address, sha256):
    """Median and -2 SD gain, by the starting month."""
    name = file_name(address)
    rows = read_rows(folder, address, sha256)
    intervals = [
        interval_name(start, months)
        for start in range(LAST_MONTH[months] - months + 1)
    ]
    if [row["Interval"].strip() for row in rows] != intervals:
        raise SourceError(f"{name}: the intervals are not the expected ones")
    step = 1 if measure == "weight" else 0.1
    for row in rows:
        check_printed(name, row, "Median", 0, step)
        check_printed(name, row, "-2 SD", -2, step)
    return [(number(row["Median"]), number(row["-2 SD"])) for row in rows]


def number(text):
    """The number as written, without the noise a spreadsheet stores."""
    value = float(text)
    return int(value) if value.is_integer() else value


def elm_module(increments):
    lines = [
        "module ChildGrowth.Standards exposing"
        " (lengthIncrements, weightIncrements)",
        "",
        "{-| WHO growth velocity standards. Generated by",
        "`ci-scripts/generate_child_growth_standards.py`, not edited by hand.",
        "-}",
        "",
        "import Backend.Measurement.Model exposing (Gender(..))",
        "import ChildGrowth.Model exposing (IncrementTable(..))",
    ]
    for measure, unit in (("length", "cm"), ("weight", "grams")):
        lines += [
            "",
            "",
            f"{{-| Median and -2 SD {measure} gain in {unit}, by the child's"
            " age in full months at",
            "the start.",
            "-}",
            f"{measure}Increments : Gender -> IncrementTable"
            " -> List ( Float, Float )",
            f"{measure}Increments gender table =",
            "    case gender of",
        ]
        for index, (gender, sex) in enumerate(GENDERS):
            lines += [""] * (index > 0)
            lines += [f"        {gender} ->", "            case table of"]
            for table_index, (constructor, months) in enumerate(TABLES):
                rows = increments.get((measure, sex, months), [])
                lines += [""] * (table_index > 0)
                lines.append(f"                {constructor} ->")
                for row_index, (median, minimum) in enumerate(rows):
                    mark = "," if row_index else "["
                    lines.append(
                        f"                    {mark} ( {median}, {minimum} )"
                    )
                lines.append(
                    "                    ]" if rows
                    else "                    []"
                )
    return "\n".join(lines) + "\n"


def muac_text(folder):
    """MUAC-for-age L, M and S, in the form of WHO's other tables."""
    lines = ["sex\tage\tl\tm\ts"]
    by_sex = {sex: source for sex, *source in MUAC_FILES}
    for code, sex in SEX_CODES:
        address, sha256 = by_sex[sex]
        rows = read_rows(folder, address, sha256)
        if [number(row["Day"]) for row in rows] != list(MUAC_DAYS):
            raise SourceError(f"{file_name(address)}: days are missing")
        for row in rows:
            for column, sd in (("SD2neg", -2), ("SD0", 0), ("SD2", 2)):
                check_printed(file_name(address), row, column, sd, 0.001)
            values = [number(row[column]) for column in ("Day", *"LMS")]
            lines.append("\t".join([code, *map(str, values)]))
    return "\n".join(lines) + "\n"


def text_to_json(text):
    """The JSON the `zscore` gulp task writes for a z-score text file."""

    def cast(value):
        return number(value) if re.fullmatch(r"-?[\d.]+", value) else value

    rows = csv.DictReader(text.splitlines(), delimiter="\t")
    entries = [
        {name.strip(): cast(value.strip()) for name, value in row.items()}
        for row in rows
    ]
    return json.dumps(entries, separators=(",", ":"))


def checksums(contents):
    """The sha256 of each file's content, in the form `sha256sum` reads."""
    return "".join(
        f"{hashlib.sha256(content).hexdigest()}  {path.relative_to(REPO)}\n"
        for path, content in contents.items()
    )


def outputs(folder):
    increments = {
        (measure, sex, months): read_increments(
            folder, measure, months, address, sha256
        )
        for measure, sex, months, address, sha256 in INCREMENT_FILES
    }
    muac = muac_text(folder)
    tables = {
        ELM_MODULE: elm_module(increments),
        MUAC_TEXT: muac,
        MUAC_JSON: text_to_json(muac),
    }
    encoded = {path: text.encode() for path, text in tables.items()}
    return {**tables, CHECKSUMS: checksums(encoded)}


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("folder", type=Path, help="where WHO's files are")
    parser.add_argument(
        "--check",
        action="store_true",
        help="compare with the files in the repository, and write nothing",
    )
    parser.add_argument(
        "--download",
        action="store_true",
        help="fetch WHO's files into the folder first",
    )
    arguments = parser.parse_args()

    try:
        if arguments.download:
            download(arguments.folder)
        generated = outputs(arguments.folder)
    except (OSError, SourceError) as error:
        sys.exit(f"{error}")

    if not arguments.check:
        for path, content in generated.items():
            path.write_text(content, encoding="utf-8")
        return

    differing = [
        str(path.relative_to(REPO))
        for path, content in generated.items()
        if not path.exists() or path.read_text(encoding="utf-8") != content
    ]
    if differing:
        sys.exit("Differs from WHO's files: " + ", ".join(differing))
    print("The tables match WHO's files.")


if __name__ == "__main__":
    main()
