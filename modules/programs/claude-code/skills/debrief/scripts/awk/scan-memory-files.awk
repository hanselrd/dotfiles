# Scan the memory files of one project in one pass. The shell gives the files as arguments.
# Load days-since-epoch.awk and frontmatter-value.awk before this file.
#
# Variables (-v):
#   all_file_names      " a.md b.md " with every memory file, so a link or an index line can be checked.
#   session_id          the id of the current session, or empty.
#   today               "YYYY-MM-DD".
#   in_git_repo         "yes" or "no".
#   current_slug        the slug of the current branch.
#   default_branch      the default branch, or empty.
#   local_branches      " main feat/a " with every local branch.
#   merged_branches     " feat/a " with the branches that the default branch contains.
#   active_slugs        " feat-a " with the branches that an active session works on.
#   find_problems       "yes" for the memory review: also look for dangling links and relative dates.
#   build_inventory     "yes" for the memory review: also list each memory with a number.
#   count_index_issues  "yes" to count the problems of the index in ISSUES.
#   count_file_problems "yes" to count the files with a format problem in ISSUES.
#
# Output: one line for each fact, as "TAG text".
#   INDEX_LINES n         the number of lines in MEMORY.md.
#   INDEX_PROBLEM text    a long index line, a link to a missing file, or a file with no index line.
#   FILE file=...         one line for each memory file.
#   FLAG text             a problem that the memory review reports.
#   INVENTORY n type file modified index-state description.
#   HANDOFF file=...      one line for each handoff, newest first.
#   ISSUES n              the problems that this scan found.

function base_name(path,   part_count, parts) {
  part_count = split(path, parts, "/")
  return parts[part_count]
}

function days_of_date(date_text) {
  return days_since_epoch(substr(date_text, 1, 4) + 0, substr(date_text, 6, 2) + 0, substr(date_text, 9, 2) + 0)
}

function is_handoff(file_name) {
  return substr(file_name, 1, 16) == "session-handoff-"
}

function reset_file_state(   key) {
  frontmatter_state = 0 # 0: not seen, 1: inside the block, 2: the block ended
  has_why = 0
  has_how_to_apply = 0
  as_of_line = ""
  dangling_links = ""
  relative_dates = ""
  for (key in field_seen) delete field_seen[key]
  for (key in field) delete field[key]
  for (key in link_seen) delete link_seen[key]
}

# Remember the frontmatter keys that the scan reports.
function read_frontmatter_line(line,   key_index, key, text) {
  text = line
  sub(/^[ \t]+/, "", text)
  for (key_index = 1; key_index <= frontmatter_key_count; key_index++) {
    key = frontmatter_keys[key_index]
    if (!(key in field_seen) && substr(text, 1, length(key) + 1) == key ":") {
      field_seen[key] = 1
      field[key] = frontmatter_value(text, length(key) + 1)
      return
    }
  }
}

# Look for the facts that the memory review reports: the Why and How lines, links to missing
# files, and a relative date in a project memory.
function read_audit_facts(line,   rest, link) {
  if (index(line, "**Why") > 0) has_why = 1
  if (index(line, "**How to apply") > 0) has_how_to_apply = 1
  rest = line
  while (match(rest, /\[\[[^]]*\]\]/)) {
    link = substr(rest, RSTART + 2, RLENGTH - 4)
    rest = substr(rest, RSTART + RLENGTH)
    if (!(link in link_seen)) {
      link_seen[link] = 1
      if (!((link ".md") in file_exists)) dangling_links = dangling_links "FLAG dangling-link: " current_file " -> [[" link "]]\n"
    }
  }
  if (field["type"] == "project" && tolower(line) ~ relative_date_pattern) relative_dates = relative_dates "FLAG relative-date: " current_file ":" FNR "\n"
}

# Read one line of MEMORY.md: count it, check its length, and note each link.
function read_index_line(line,   rest, target) {
  index_seen = 1
  index_line_count++
  if (length(line) > 150) long_lines = long_lines index_line_count "(" length(line) " chars) "
  rest = line
  while (match(rest, /\]\([^)]*\.md\)/)) {
    target = substr(rest, RSTART + 2, RLENGTH - 3)
    rest = substr(rest, RSTART + RLENGTH)
    if (index(target, "://") == 0) {
      indexed_file[target] = 1
      indexed_line_length[target] = length(line)
      if (!(target in file_exists)) missing_targets = missing_targets " " target
    }
  }
}

function format_problems(   problems, name_slug, type) {
  problems = ""
  type = field["type"]
  name_slug = substr(current_file, 1, length(current_file) - 3)
  if (field["name"] == "") problems = problems " missing-name"
  if (field["description"] == "") problems = problems " missing-description"
  if (type == "") problems = problems " missing-type"
  else if (type != "user" && type != "feedback" && type != "project" && type != "reference") problems = problems " bad-type(" type ")"
  if (field["name"] != "" && field["name"] != name_slug) problems = problems " name-differs-from-filename(" field["name"] ")"
  return problems
}

function print_file_line(problems,   line, from_this_session) {
  from_this_session = (session_id != "" && field["originSessionId"] == session_id) ? "yes" : "no"
  line = "FILE file=" current_file " type=" (field["type"] == "" ? "?" : field["type"])
  if (field["modified"] != "") line = line " modified=" field["modified"]
  if (field["originSessionId"] != "") line = line " originSessionId=" field["originSessionId"]
  line = line " this_session=" from_this_session
  if (problems != "") line = line " problems=" substr(problems, 2)
  print line
}

function remember_for_inventory() {
  inventory_count++
  inventory_type[inventory_count] = (field["type"] == "" ? "?" : field["type"])
  inventory_file[inventory_count] = current_file
  inventory_modified[inventory_count] = (field["modified"] == "" ? "-" : field["modified"])
  inventory_description[inventory_count] = (field["description"] == "" ? "-" : substr(field["description"], 1, 60))
}

function print_audit_flags() {
  printf "%s%s", dangling_links, relative_dates
  if ((field["type"] == "feedback" || field["type"] == "project") && !is_handoff(current_file)) {
    if (!has_why) print "FLAG missing-why: " current_file
    if (!has_how_to_apply) print "FLAG missing-how-to-apply: " current_file
  }
}

# The state of the branch that a handoff names, as seen from the current branch.
function handoff_branch_state(handoff_slug,   branch_count, branches, branch, branch_slug, branch_index) {
  if (in_git_repo != "yes") return "n/a"
  if (handoff_slug == current_slug) return "current"
  branch_count = split(local_branches, branches, " ")
  for (branch_index = 1; branch_index <= branch_count; branch_index++) {
    branch = branches[branch_index]
    branch_slug = branch
    gsub("/", "-", branch_slug)
    if (branch_slug != handoff_slug) continue
    if (branch == default_branch) return "default"
    if (default_branch != "" && index(merged_branches, " " branch " ") > 0) return "merged-into-" default_branch
    return "exists"
  }
  return "gone"
}

# Find the abbreviated commit id that the "As of" line names, or an empty text.
function handoff_commit(   after_head, parts) {
  after_head = index(as_of_line, "HEAD ")
  if (after_head == 0) return ""
  split(substr(as_of_line, after_head + 5), parts, /[^0-9a-f]/)
  if (length(parts[1]) >= 4 && length(parts[1]) <= 40) return parts[1]
  return ""
}

function remember_handoff(   handoff_slug, handoff_date, commit, age_days, branch_state, active) {
  handoff_slug = substr(current_file, 17, length(current_file) - 19)
  handoff_date = ""
  if (match(as_of_line, /^As of [0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]/)) handoff_date = substr(as_of_line, 7, 10)
  commit = handoff_commit()
  age_days = (handoff_date == "") ? "unknown" : days_of_date(today) - days_of_date(handoff_date)
  branch_state = handoff_branch_state(handoff_slug)
  active = (index(active_slugs, " " handoff_slug " ") > 0) ? "yes" : "no"
  # A handoff is stale when it is old, or its branch is gone or merged, and no session works on it.
  if (active == "no" && ((age_days != "unknown" && age_days > 14) || branch_state == "gone" || branch_state ~ /^merged-into-/)) stale_handoffs++
  handoff_count++
  handoff_sort_key[handoff_count] = (handoff_date == "") ? "0000-00-00" : handoff_date
  handoff_line[handoff_count] = "HANDOFF file=" current_file " date=" (handoff_date == "" ? "unknown" : handoff_date) " sha=" (commit == "" ? "unknown" : commit) " age_days=" age_days " branch=" branch_state " active_session=" active
}

# Finish the file that the scan has just read.
function finish_file(   problems) {
  if (current_file == "" || current_file == "MEMORY.md") return
  problems = format_problems()
  print_file_line(problems)
  if (problems != "") files_with_problems++
  if (build_inventory == "yes") remember_for_inventory()
  if (find_problems == "yes") print_audit_flags()
  if (is_handoff(current_file)) remember_handoff()
}

# Sort the inventory by "type/file", from small to large (insertion sort).
function print_sorted_inventory(   i, j, sort_key, type, file, modified, description) {
  for (i = 2; i <= inventory_count; i++) {
    sort_key = inventory_type[i] "/" inventory_file[i]
    type = inventory_type[i]; file = inventory_file[i]; modified = inventory_modified[i]; description = inventory_description[i]
    j = i - 1
    while (j >= 1 && (inventory_type[j] "/" inventory_file[j]) > sort_key) {
      inventory_type[j + 1] = inventory_type[j]; inventory_file[j + 1] = inventory_file[j]
      inventory_modified[j + 1] = inventory_modified[j]; inventory_description[j + 1] = inventory_description[j]
      j--
    }
    inventory_type[j + 1] = type; inventory_file[j + 1] = file; inventory_modified[j + 1] = modified; inventory_description[j + 1] = description
  }
  for (i = 1; i <= inventory_count; i++) {
    index_state = "missing"
    if (inventory_file[i] in indexed_file) index_state = (indexed_line_length[inventory_file[i]] > 150 ? "long" : "ok")
    print "INVENTORY " i " " inventory_type[i] " " inventory_file[i] " " inventory_modified[i] " " index_state " " inventory_description[i]
  }
}

# Sort the handoffs by date, newest first (insertion sort).
function print_sorted_handoffs(   i, j, sort_key, line) {
  for (i = 2; i <= handoff_count; i++) {
    sort_key = handoff_sort_key[i]; line = handoff_line[i]
    j = i - 1
    while (j >= 1 && handoff_sort_key[j] < sort_key) {
      handoff_sort_key[j + 1] = handoff_sort_key[j]; handoff_line[j + 1] = handoff_line[j]
      j--
    }
    handoff_sort_key[j + 1] = sort_key; handoff_line[j + 1] = line
  }
  for (i = 1; i <= handoff_count; i++) print handoff_line[i]
}

function print_index_report(   i, files_without_index_line) {
  if (!index_seen) return
  print "INDEX_LINES " index_line_count
  if (long_lines != "") print "INDEX_PROBLEM lines_over_150_chars: " long_lines
  if (missing_targets != "") print "INDEX_PROBLEM index_links_without_file:" missing_targets
  for (i = 1; i <= file_name_count; i++) {
    if (file_names[i] != "MEMORY.md" && !(file_names[i] in indexed_file)) files_without_index_line = files_without_index_line " " file_names[i]
  }
  if (files_without_index_line != "") print "INDEX_PROBLEM files_without_index_line:" files_without_index_line
  if (count_index_issues == "yes") {
    issue_count += (long_lines != "") + (missing_targets != "") + (files_without_index_line != "")
  }
}

BEGIN {
  file_name_count = split(all_file_names, file_names, " ")
  for (i = 1; i <= file_name_count; i++) file_exists[file_names[i]] = 1
  frontmatter_key_count = split("name description type modified originSessionId", frontmatter_keys, " ")
  relative_date_pattern = "(^|[^[:alnum:]])(yesterday|today|tomorrow|tonight|last night|this week|last week|next week|this month|last month|next month|this sprint|next sprint|recently)([^[:alnum:]]|$)"
}

FNR == 1 {
  finish_file()
  current_file = base_name(FILENAME)
  reset_file_state()
}

current_file == "MEMORY.md" {
  read_index_line($0)
  next
}

{
  if (FNR == 1) frontmatter_state = ($0 == "---") ? 1 : 0
  else if (frontmatter_state == 1 && $0 == "---") frontmatter_state = 2
  else if (frontmatter_state == 1) read_frontmatter_line($0)
  if (as_of_line == "" && substr($0, 1, 6) == "As of ") as_of_line = $0
  if (find_problems == "yes") read_audit_facts($0)
}

END {
  finish_file()
  print_index_report()
  print_sorted_inventory()
  print_sorted_handoffs()
  if (count_file_problems == "yes") issue_count += files_with_problems
  issue_count += stale_handoffs
  print "ISSUES " (issue_count + 0)
}
