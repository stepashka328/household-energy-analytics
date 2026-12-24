"""Export daily household electricity measurements to an Excel workbook."""
from pathlib import Path

import pandas as pd

DATA = Path(__file__).resolve().parents[1] / "data"
POWER = ["Global_active_power", "Global_reactive_power", "Voltage", "Global_intensity"]
METERS = ["Sub_metering_1", "Sub_metering_2", "Sub_metering_3"]


def main():
    raw = pd.read_csv(DATA / "household_power_consumption.txt", sep=";", na_values="?")
    dates = pd.to_datetime(raw["Date"], format="%d/%m/%Y")
    days = raw.groupby(dates.rename("date"))
    daily = days[POWER].mean().join(days[METERS].sum(min_count=1))
    daily["observed_minutes"] = days["Global_active_power"].count()
    daily.to_excel(DATA / "df_daily.xlsx")
    print(f"Exported {len(daily)} days to data/df_daily.xlsx")


if __name__ == "__main__":
    main()
