# Print the date that is offset_days after start_date (a negative number is earlier).
# Variables:
#   start_date   "YYYY-MM-DD".
#   offset_days  A whole number of days.
# Load days-since-epoch.awk before this file.
BEGIN {
  shifted = days_since_epoch(substr(start_date, 1, 4) + 0, substr(start_date, 6, 2) + 0, substr(start_date, 9, 2) + 0) + offset_days + 719468
  era = int(shifted / 146097)
  day_of_era = shifted - era * 146097
  year_of_era = int((day_of_era - int(day_of_era / 1460) + int(day_of_era / 36524) - int(day_of_era / 146096)) / 365)
  day_of_year = day_of_era - (365 * year_of_era + int(year_of_era / 4) - int(year_of_era / 100))
  month_index = int((5 * day_of_year + 2) / 153)
  day = day_of_year - int((153 * month_index + 2) / 5) + 1
  month = month_index < 10 ? month_index + 3 : month_index - 9
  year = year_of_era + era * 400 + (month <= 2 ? 1 : 0)
  printf "%04d-%02d-%02d\n", year, month, day
}
