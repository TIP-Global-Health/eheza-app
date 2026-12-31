"""That the committed child growth tables are the ones made from WHO's files."""

import json
import unittest

import generate_child_growth_standards as standards

# The `SD2neg` column of WHO's tables, in cm, by sex code and day.
PRINTED_AT_MINUS_2_SD = {
    (1, 91): 11.554,
    (1, 183): 12.192,
    (2, 91): 11.066,
    (2, 183): 11.689,
}


class Checksums(unittest.TestCase):
    def test_the_tables_are_as_the_generator_wrote_them(self):
        paths = (standards.ELM_MODULE, standards.MUAC_TEXT, standards.MUAC_JSON)
        self.assertEqual(
            standards.checksums({path: path.read_bytes() for path in paths}),
            standards.CHECKSUMS.read_text(encoding="utf-8"),
        )


class MuacForAgeTable(unittest.TestCase):
    def setUp(self):
        self.text = standards.MUAC_TEXT.read_text(encoding="utf-8")
        self.rows = json.loads(standards.text_to_json(self.text))

    def test_it_gives_the_values_who_prints(self):
        by_key = {(row["sex"], row["age"]): row for row in self.rows}
        for key, printed in PRINTED_AT_MINUS_2_SD.items():
            with self.subTest(sex_and_day=key):
                l, m, s = (by_key[key][column] for column in "lms")
                self.assertAlmostEqual(
                    m * (1 - 2 * l * s) ** (1 / l), printed, delta=0.0015
                )

    def test_each_sex_has_every_day_of_the_table(self):
        for sex in (1, 2):
            days = [row["age"] for row in self.rows if row["sex"] == sex]
            self.assertEqual(days, list(standards.MUAC_DAYS))

    def test_the_json_is_made_from_the_text(self):
        self.assertEqual(
            standards.MUAC_JSON.read_text(encoding="utf-8"),
            standards.text_to_json(self.text),
        )


if __name__ == "__main__":
    unittest.main()
