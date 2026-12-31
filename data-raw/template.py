# Makes the templates that sced_template() copies. Run from the package's root: python3 data-raw/template.py
# Needs openpyxl.
from openpyxl import Workbook
from openpyxl.styles import Alignment, Font, PatternFill
from openpyxl.worksheet.datavalidation import DataValidation

columns = ["Participant", "Timepoint", "Score", "Condition"]
last_row = 5000

book = Workbook()
bold = Font(bold=True)
fill = PatternFill("solid", fgColor="D9E2EC")


def add_header(sheet):
    sheet.append(columns)
    for cell in sheet[1]:
        cell.font = bold
        cell.fill = fill
    for letter in "ABCD":
        sheet.column_dimensions[letter].width = 16
    sheet.freeze_panes = "A2"


data = book.active
data.title = "Data"
add_header(data)

number = DataValidation(type="decimal", operator="between", formula1="-1E+100", formula2="1E+100", allow_blank=True,
                        showErrorMessage=True, errorTitle="Not a number", error="Enter a number.")
number.add(f"B2:C{last_row}")
condition = DataValidation(type="list", formula1='"A,B,FU"', allow_blank=True, showErrorMessage=True,
                           errorTitle="Not a condition", error="Enter A (before the intervention), B (after it), or FU (follow-up).")
condition.add(f"D2:D{last_row}")
data.add_data_validation(number)
data.add_data_validation(condition)

example = book.create_sheet("Example")
add_header(example)
scores = {"P1": ([14, 15, 13, 16], [11, 9, 10, 8]), "P2": ([20, 18, 19, 21, 19, 20], [15, 13])}
for participant, (before, after) in scores.items():
    for i, score in enumerate(before + after):
        example.append([participant, i + 1, score, "A" if i < len(before) else "B"])

instructions = book.create_sheet("Instructions")
lines = [
    ("How to use this file", True),
    ("Enter your data in the sheet called Data, and save the file. The sheet called Example shows what it should look like.", False),
    ("Use one row for each measurement: if a participant was measured 20 times, they have 20 rows.", False),
    ("Then load it in R with sced_read(\"my_data.xlsx\"), using your file's name.", False),
    ("", False),
    ("Columns", True),
    ("Participant: a name or number that identifies the participant. Repeat it in every one of their rows. Do not use real names.", False),
    ("Timepoint: a number that gives the order of the measurements, such as 1, 2, 3, or the number of days since the study began.", False),
    ("Score: the outcome, as a number.", False),
    ("Condition: A for measurements before the intervention, and B for those after it started. If you measured participants again later, use FU for this follow-up.", False),
    ("", False),
    ("Good to know", True),
    ("If a measurement is missing, leave its Score empty. Do not use a number such as 99 or -1 for missing scores, as it would be analysed as a real score.", False),
    ("Keep the column names as they are. You can add other columns, which will be ignored.", False),
    ("Do not merge cells, and keep the Data sheet first.", False),
]
for row, (text, heading) in enumerate(lines, start=1):
    cell = instructions.cell(row=row, column=1, value=text)
    cell.alignment = Alignment(wrap_text=True, vertical="top")
    if heading:
        cell.font = bold
instructions.column_dimensions["A"].width = 100

book.save("inst/extdata/sced_template.xlsx")

with open("inst/extdata/sced_template.csv", "w", newline="") as file:
    file.write(",".join(columns) + "\n")
