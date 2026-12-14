#!/bin/sh
# Find and hide possible secrets. The script never prints the value of a possible secret.
# Load this file with ".". It builds its two lists one time, when it loads.

# One pattern for each line, as "name|regular expression".
# The patterns use POSIX basic syntax with no alternation. Then grep and sed read the
# same list, and the masking works in every sed.
secret_pattern_table='private-key|-----BEGIN [A-Z ]*PRIVATE KEY-----
age-secret-key|AGE-SECRET-KEY-
github-token|ghp_[A-Za-z0-9_]\{20,\}
github-token|gho_[A-Za-z0-9_]\{20,\}
github-token|ghs_[A-Za-z0-9_]\{20,\}
github-token|github_pat_[A-Za-z0-9_]\{20,\}
aws-access-key|AKIA[0-9A-Z]\{16\}
slack-token|xox[baprs]-[A-Za-z0-9-]\{10,\}
api-key|sk-[A-Za-z0-9_-]\{20,\}
jwt|eyJ[A-Za-z0-9_-]\{10,\}\.eyJ[A-Za-z0-9_-]\{10,\}
assigned-secret|password[[:space:]]*[:=][[:space:]]*[^[:space:]`]\{12,\}
assigned-secret|passwd[[:space:]]*[:=][[:space:]]*[^[:space:]`]\{12,\}
assigned-secret|secret[[:space:]]*[:=][[:space:]]*[^[:space:]`]\{12,\}
assigned-secret|token[[:space:]]*[:=][[:space:]]*[^[:space:]`]\{12,\}
assigned-secret|api[_-]\{0,1\}key[[:space:]]*[:=][[:space:]]*[^[:space:]`]\{12,\}'

# Build the two lists that the functions below use.
#   secret_regex_list   Each regular expression on its own line, for "grep".
#   secret_mask_script  One "s/<regex>/****/g" command for each line, for "sed".
build_secret_lists() {
  secret_regex_list=""
  secret_mask_script=""
  while IFS='|' read -r _ pattern_regex; do
    if [ -n "$secret_regex_list" ]; then
      secret_regex_list="$secret_regex_list
$pattern_regex"
      secret_mask_script="$secret_mask_script
s/$pattern_regex/****/g"
    else
      secret_regex_list=$pattern_regex
      secret_mask_script="s/$pattern_regex/****/g"
    fi
  done << EOF
$secret_pattern_table
EOF
}
build_secret_lists

# Print one line for each possible secret in the files, as "possible-secret(<name>): <file>:<line>".
# The output has no value. Give at least one file.
find_possible_secrets() { # file... -> one line for each possible secret
  # One grep finds the rare hit. Only a hit starts the second pass, which names each pattern.
  # The file /dev/null makes grep print the file name, also for a single file.
  any_hit=$(grep -n -- "$secret_regex_list" "$@" /dev/null | cut -d: -f1,2 || true)
  [ -n "$any_hit" ] || return 0
  while IFS='|' read -r pattern_name pattern_regex; do
    grep -n -- "$pattern_regex" "$@" /dev/null | cut -d: -f1,2 | while IFS=: read -r hit_file hit_line; do
      printf 'possible-secret(%s): %s:%s\n' "$pattern_name" "${hit_file##*/}" "$hit_line"
    done
  done << EOF
$secret_pattern_table
EOF
}

mask_secrets() { # stdin -> stdout, with each possible secret replaced by ****
  sed "$secret_mask_script"
}
