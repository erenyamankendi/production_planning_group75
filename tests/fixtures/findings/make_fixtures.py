"""Workbooks for tests/run_findings_*.R (findings B26 to B55).

The workbooks are kept in the repository, so the tests do not need Python. This script documents every cell and
writes the files again: python3 tests/fixtures/findings/make_fixtures.py
Numbers, texts and dates can share a column here, which writexl cannot do.
"""
from datetime import datetime, timedelta
from pathlib import Path

from openpyxl import Workbook

FOLDER = Path(__file__).resolve().parent


def workbook(name, sheets):
    book = Workbook()
    book.remove(book.active)
    for title, rows in sheets.items():
        sheet = book.create_sheet(title)
        for row in rows:
            sheet.append(row)
    book.properties.created = book.properties.modified = datetime(2027, 1, 2)
    book.save(FOLDER / f"{name}.xlsx")


# B26: a first record that looks like a year, and headers that have to stay headers.
first = {}
for year in (1899, 1900, 1999, 2000, 2100, 2101):
    first[f"n{year}"] = [["Jan", year], ["Feb", 2101], ["Mar", 2200]]
    first[f"t{year}"] = [["Jan", str(year)], ["Feb", "2101"], ["Mar", "2200"]]
first["Line"] = [["Line", 2024, 2025], ["A", 5, 6], ["B", 7, 8]]
first["Hat"] = [["Hat", 2024, 2025], ["A", 5, 6], ["B", 7, 8]]
first["Department"] = [["Department", 1, 2], [1, 0, 3], [2, 4, 0]]
first["Corner"] = [[None, 1, 2], [1, 0, 3], [2, 4, 0]]
first["Period"] = [["Period", "Demand"], [1, 2000], [2, 2001], [3, 2002]]
first["Unclear"] = [["Plant", 2000], ["Depot", 2101], ["Store", 2200]]
first["Letters"] = [["X", 2024, 2025], ["Y", 2030, 2050], ["Z", 2040, 2060]]
first["Codes"] = [["P1", 2000], ["P2", 2101], ["P3", 2200]]
workbook("first_row", first)

# B34: one column with a title above its name.
workbook("one_column", {
    "Report": [["Talep raporu"], ["Demand"], [16], [17], [20]],
    "Plain": [[10], [20], [30]],
    "Gap": [["Talep raporu"], ["Ocak - Mart"], [], ["Demand"], ["16"], ["17"], ["20"]],
    "Wrong": [["Talep raporu"], ["Demand"], [16], ["hata"], [20]],
    "WrongFirst": [["Talep raporu"], ["Demand"], ["hata"], [17], [20]],
    "Unknown": [["Talep raporu"], ["Kutular"], [16], [17], [20]],
    "Table": [["Talep raporu"], ["Period", "Demand"], [1, 16], [2, 17], [3, 20]],
})

# B35: real numbers and numbers typed with a decimal comma in one column.
dates = ["2026-01", "2026-02", "2026-03", "2026-04"]
mixed = lambda *values: [["Date", "Demand"]] + [[d, v] for d, v in zip(dates, values)]
workbook("mixed_numbers", {
    "Data": mixed("10,5", 12.5, "13,5"),
    "Blank": mixed("10,5", 12.5, None, "-13,5"),
    "Negative": mixed("10,5", 12.5, "-13,5"),
    "Wrong": mixed("10,5", 12.5, "hata", "13,5"),
    "Codes": [["Period", "Code", "Demand"], [1, "007", 10], [2, 8, 12.5], [3, "009", "13,5"]],
    "Point": mixed("1.500", 12.5, 13),
    "Comma": mixed("1,500", 12.5, 13),
    "Conflict": mixed("10,5", 12.5, "13.5"),
    "Total": [["Satış tablosu"], [], ["Date", "Demand", "Code"], ["2025-11", "10,5", "007"], ["2025-12", "12,5", "008"],
              ["2026-01", "13,5", "009"], ["Total", 36.5, None], [], ["Kaynak dosyası"]],
    "Plan": [["Month", "Demand", "Working_days"], ["Jan", "1280,5", 20], ["Feb", 640.5, 24], ["Mar", "hata", 18]],
})

# B36: real Excel times with one wrong cell.
start = datetime(2024, 2, 28, 21)
hour = lambda i: start + timedelta(hours=i)
times = lambda *values: [["Date", "Demand"]] + [[v, 10 + i] for i, v in enumerate(values)]
workbook("hours", {
    "Last": times(hour(0), hour(1), hour(2), "bad"),
    "First": times("bad", hour(1), hour(2), hour(3)),
    "Middle": times(hour(0), "bad", hour(2), hour(3)),
    "Blank": times(hour(0), hour(1), None, hour(3)),
    "Clean": times(hour(0), hour(1), hour(2), hour(3)),
    "Days": times(datetime(2024, 2, 27), datetime(2024, 2, 28), "bad", datetime(2024, 3, 1)),
    "Mixed": times(hour(0), hour(1), "2024-02-28", hour(3)),
    "Seconds": times(datetime(2024, 2, 28, 21, 0, 30), datetime(2024, 2, 28, 22, 0, 30), datetime(2024, 2, 28, 23, 0, 30), "bad"),
})

# B46 and B47: periods stored as text, and empty period cells.
periods = lambda *values: [["Period", "Demand"]] + [[v, 11 + i] for i, v in enumerate(values)]
workbook("periods", {
    "Codes": [["Period", "Code", "Demand"], ["001", "007", 10], ["002", "008", 20], ["003", "009", 30]],
    "Repeat": periods("001", "002", "002", "003"),
    "Gap": periods("001", "002", "004", "005"),
    "Word": periods("1", "2", "hata", "4"),
    "Months": periods("Jan", "Feb", "Mar"),
    "Middle": periods(1, None, 3),
    "FirstCell": periods(None, 2, 3),
    "LastCell": periods(1, 2, None),
    "Many": periods(1, None, 3, None, 5),
    "Spaces": periods("Jan", "  ", "Mar"),
    "Offset": [["Talep raporu", None], [None, None]] + periods(1, None, 3),
})

# B39: two columns with the same header.
workbook("two_sites", {"Site costs": [["Site", "Site", "Fixed", "Variable"], ["A", "B", 10, 3], ["C", "D", 20, 4]]})
