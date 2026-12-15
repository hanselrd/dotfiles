# Read the output of "LC_ALL=C ls -ln" and print one line for each file that changed in the
# last max_minutes minutes. The time of "ls" has minute precision. It is in local time.
# It has no year for a recent file.
# Variables:
#   now          The local time now, "YYYY-MM-DD HH:MM".
#   max_minutes  The age limit in minutes, or empty for no limit.
#   mode         "ages" prints "<minutes> <file>", and "names" prints only "<file>".
# Load days-since-epoch.awk before this file.
BEGIN {
  split(now, now_parts, /[-: ]/)
  now_year = now_parts[1] + 0
  now_minutes = days_since_epoch(now_parts[1] + 0, now_parts[2] + 0, now_parts[3] + 0) * 1440 + now_parts[4] * 60 + now_parts[5]
  month_count = split("Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec", month_names, " ")
  for (i = 1; i <= month_count; i++) month_number[month_names[i]] = i
}

# A line of a file or a link: type and permissions, links, owner, group, size, month, day, time or year, name.
NF >= 9 && ($1 ~ /^[-l]/) && ($6 in month_number) {
  name = $0
  for (i = 1; i <= 8; i++) sub(/^[^ ]+ +/, "", name)
  sub(/ -> .*/, "", name)
  if ($8 ~ /:/) {
    split($8, clock, ":")
    changed_at = days_since_epoch(now_year, month_number[$6], $7 + 0) * 1440 + clock[1] * 60 + clock[2]
    # "ls" prints no year for a file of the last six months. A time in the future means last year.
    if (changed_at > now_minutes + 1440) changed_at = days_since_epoch(now_year - 1, month_number[$6], $7 + 0) * 1440 + clock[1] * 60 + clock[2]
  } else {
    changed_at = days_since_epoch($8 + 0, month_number[$6], $7 + 0) * 1440
  }
  age_minutes = now_minutes - changed_at
  if (age_minutes < 0) age_minutes = 0
  if (max_minutes != "" && age_minutes > max_minutes + 0) next
  if (mode == "names") print name
  else print age_minutes " " name
}
