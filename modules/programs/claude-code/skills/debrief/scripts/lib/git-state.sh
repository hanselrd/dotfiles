#!/bin/sh
# shellcheck disable=SC2154,SC2034 # the files in lib read and set variables across files
# detect_repository reads: PWD, CLAUDE_CODE_PROJECT_DIR_NAME, config_dir.
# detect_repository sets: in_git_repo (yes | no), git_toplevel, repo_root, project_key, project_dir.
# read_git_facts sets: current_branch, current_branch_slug, default_branch, local_branches,
#                      merged_branches.
# All worktrees of one repository share the project directory, so repo_root is the main worktree.
detect_repository() {
  in_git_repo=no
  repo_root="$PWD"
  git_toplevel=""
  if git_toplevel=$(git rev-parse --show-toplevel 2> /dev/null); then
    in_git_repo=yes
    repo_root="$git_toplevel"
    git_common_dir=$(git rev-parse --path-format=absolute --git-common-dir 2> /dev/null || true)
    case "$git_common_dir" in
    */.git) repo_root="${git_common_dir%/.git}" ;;
    esac
  fi
  project_key="${CLAUDE_CODE_PROJECT_DIR_NAME:-$(printf '%s' "$repo_root" | sed 's/[^A-Za-z0-9]/-/g')}"
  project_dir="$config_dir/projects/$project_key"
}

branch_slug() {
  printf '%s' "$1" | tr '/' '-'
}

read_current_branch() {
  current_branch=$(git symbolic-ref --short -q HEAD || true)
  if [ -n "$current_branch" ]; then
    current_branch_slug=$(branch_slug "$current_branch")
  else
    # Each worktree gets its own handoff, so two detached worktrees do not share one.
    current_branch="(detached)"
    current_branch_slug="detached-$(printf '%s' "${git_toplevel##*/}" | sed 's/[^A-Za-z0-9._-]/-/g')"
  fi
}

print_working_tree_status() {
  git status --short | awk '
    NR <= 15 { shown[NR] = $0 }
    END {
      if (NR == 0) { print "status: clean"; exit }
      print "status: " NR " changed paths" (NR > 15 ? " (first 15 shown)" : "")
      for (i = 1; i <= NR && i <= 15; i++) print "  " shown[i]
    }'
}

print_unpushed_commits() {
  if ! git rev-parse --abbrev-ref '@{u}' > /dev/null 2>&1; then
    echo "unpushed: (no upstream)"
    return 0
  fi
  unpushed_commits=$(git log '@{u}..' --oneline -n 10)
  if [ -n "$unpushed_commits" ]; then
    echo "unpushed:"
    printf '%s\n' "$unpushed_commits" | sed 's/^/  /'
  else
    echo "unpushed: none"
  fi
}

print_stash() {
  stash_entries=$(git stash list -n 5)
  if [ -n "$stash_entries" ]; then
    echo "stash:"
    printf '%s\n' "$stash_entries" | sed 's/^/  /'
  else
    echo "stash: none"
  fi
}

find_default_branch() {
  default_branch=$(git symbolic-ref --short -q refs/remotes/origin/HEAD 2> /dev/null || true)
  default_branch=${default_branch#origin/}
  [ -z "$default_branch" ] || return 0
  for candidate_branch in main master; do
    case "$local_branches" in
    *" $candidate_branch "*)
      default_branch=$candidate_branch
      return 0
      ;;
    esac
  done
}

read_branches() {
  # shellcheck disable=SC2046 # a ref name has no spaces and no glob characters
  set -- $(git for-each-ref --format='%(refname:short)' refs/heads)
  local_branches=" $* "
  find_default_branch
  merged_branches=" "
  if [ -n "$default_branch" ]; then
    # shellcheck disable=SC2046 # a ref name has no spaces and no glob characters
    set -- $(git branch --merged "$default_branch" --format='%(refname:short)' 2> /dev/null || true)
    merged_branches=" $* "
  fi
}

read_git_facts() {
  current_branch=""
  current_branch_slug="nobranch"
  default_branch=""
  local_branches=" "
  merged_branches=" "
  [ "$in_git_repo" = yes ] || return 0
  read_current_branch
  read_branches
}

print_git_section() {
  echo
  echo "== GIT =="
  if [ "$in_git_repo" != yes ]; then
    echo "branch: (not a git repository)"
    echo "slug: $current_branch_slug"
    return 0
  fi
  echo "branch: $current_branch"
  echo "slug: $current_branch_slug"
  echo "head: $(git rev-parse --short HEAD 2> /dev/null || echo none)"
  print_working_tree_status
  print_unpushed_commits
  print_stash
}
