# Day count of a calendar date, as days since 1970-01-01 (proleptic Gregorian calendar).
# Other programs load this file with an extra "-f" option.
function days_since_epoch(year, month, day,   era, year_of_era, day_of_year, day_of_era) {
  if (month <= 2) year--
  era = int(year / 400)
  year_of_era = year - era * 400
  day_of_year = int((153 * (month + (month > 2 ? -3 : 9)) + 2) / 5) + day - 1
  day_of_era = year_of_era * 365 + int(year_of_era / 4) - int(year_of_era / 100) + day_of_year
  return era * 146097 + day_of_era - 719468
}
