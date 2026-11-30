"""`loopback.query_list`: a list-valued query param the API's `_query_list` (api/src/routes/helpers.jl)
reads back item for item, even when an item holds a comma ("Lymphoid, mixed (AF)") or a percent sign.
The decoder below is the server's rule as documented there: split on ',', strip, drop empties, then
`%2C` → ',' and `%25` → '%'."""
import re
import unittest

from cecelia.utils.loopback import query_list


def _server_query_list(s):
    items = [x.strip() for x in s.split(",") if x.strip()]
    return [re.sub(r"%(2C|25)", lambda m: "," if m.group(1).upper() == "2C" else "%", x, flags=re.I)
            for x in items]


class QueryListTest(unittest.TestCase):
    def test_comma_in_a_population_name_stays_one_item(self):
        pops = ["clust~cells/Lymphoid, mixed (AF)", "clust~cells/Stromal (AF)"]
        self.assertEqual(query_list(pops), "clust~cells/Lymphoid%2C mixed (AF),clust~cells/Stromal (AF)")
        self.assertEqual(_server_query_list(query_list(pops)), pops)

    def test_percent_round_trips(self):
        pops = ["A/50%2C done", "B/100%"]
        self.assertEqual(_server_query_list(query_list(pops)), pops)

    def test_plain_names_unchanged(self):
        self.assertEqual(query_list(["B/qc", "T/qc"]), "B/qc,T/qc")


if __name__ == "__main__":
    unittest.main()
