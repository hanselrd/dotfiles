#!/bin/sh
# Test scripts/read-state.sh without a model. Usage: sh test-read-state.sh
# Print PASS or FAIL for each check. Exit 1 if any check fails.
set -eu

usage() {
  cat << 'EOF'
Usage: test-read-state.sh [OPTION]...
Test scripts/read-state.sh without a model. Work in /tmp/debrief-workspace.

  -h, --help   Show this help
EOF
}

case "${1:-}" in
-h | --help)
  usage
  exit 0
  ;;
"") ;;
*)
  usage >&2
  exit 2
  ;;
esac

here=$(cd "$(dirname "$0")" && pwd)
script="$here/../scripts/read-state.sh"
scripts_dir="$here/../scripts" # posix-compat.sh reads it
# shellcheck source-path=SCRIPTDIR source=../scripts/lib/posix-compat.sh
. "$scripts_dir/lib/posix-compat.sh"
make="$here/make-fixture.sh"
work=/tmp/debrief-workspace/test-read-state
rm -rf "$work"
mkdir -p "$work"

failures=0
total=0

pass() {
  total=$((total + 1))
  echo "PASS $1"
}
fail() {
  total=$((total + 1))
  failures=$((failures + 1))
  echo "FAIL $1"
}
has() { # name, text, fixed string
  if printf '%s\n' "$2" | grep -qF -- "$3"; then pass "$1"; else fail "$1 (missing: $3)"; fi
}
lacks() { # name, text, fixed string
  if printf '%s\n' "$2" | grep -qF -- "$3"; then fail "$1 (found: $3)"; else pass "$1"; fi
}
run() { # directory, then the script arguments. Isolate HOME and the config.
  dir=$1
  shift
  (cd "$dir" && HOME="$work/home" CLAUDE_CONFIG_DIR="$work/home/.claude" sh "$script" "$@")
}
field() { # text, name -> value of the NAME=value line
  printf '%s\n' "$1" | sed -n "s/^$2=//p"
}
# POSIX date has no sub-second clock. If date prints no digits for %N, skip the speed checks.
clock_ok=yes
case "$(date +%s%N)" in
*[!0-9]*) clock_ok=no ;;
esac
millis() {
  date +%s%N | sed 's/......$//'
}

mkdir -p "$work/home/.claude"
# No test reads the managed files of this machine.
DEBRIEF_MANAGED_DIR="$work/no-managed"
export DEBRIEF_MANAGED_DIR
run_with() { # NAME=value, directory, then the script arguments
  setting=$1
  dir=$2
  shift 2
  (cd "$dir" && env "$setting" HOME="$work/home" CLAUDE_CONFIG_DIR="$work/home/.claude" sh "$script" "$@")
}

# --- Fixture with a current handoff and a merged handoff ---
made=$(sh "$make" branch-with-handoffs t-feature)
f_PROJECT=$(field "$made" PROJECT)
f_MEMORY_DIR=$(field "$made" MEMORY_DIR)
cfg=$(field "$made" CLAUDE_CONFIG_DIR)
out=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command debrief "$f_MEMORY_DIR")
has "handoff of this branch is current" "$out" "session-handoff-feat-cache.md date="
has "current branch state" "$out" "branch=current"
has "merged branch state" "$out" "branch=merged-into-main"
has "age in days" "$out" "age_days=20"
has "slug for a branch with a slash" "$out" "slug: feat-cache"
has "session file is this session" "$out" "this_session=yes"
has "AGENTS.md loads when no CLAUDE.md exists" "$out" "load_reason=no-claude-file"

# --- Sections for each mode ---
for m in debrief handoff pickup audit; do
  o=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command "$m" "$f_MEMORY_DIR")
  has "$m prints HANDOFFS" "$o" "== HANDOFFS =="
  has "$m prints STATE" "$o" "== STATE =="
  has "$m prints GIT" "$o" "== GIT =="
  lacks "$m has no AGENTMEM section" "$o" "AGENTMEM"
  lacks "$m has no SESSION section" "$o" "== SESSION =="
  lacks "$m has no reflect leftovers" "$o" "reflect"
done
o=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command pickup "$f_MEMORY_DIR")
lacks "pickup prints no INDEX" "$o" "== INDEX =="
lacks "pickup prints no MEMORIES" "$o" "== MEMORIES =="
lacks "pickup prints no INSTRUCTIONS" "$o" "== INSTRUCTIONS =="
lacks "pickup prints no TRANSCRIPT" "$o" "== TRANSCRIPT =="
o=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command handoff "$f_MEMORY_DIR")
has "handoff prints INDEX" "$o" "== INDEX =="
has "handoff prints TRANSCRIPT" "$o" "== TRANSCRIPT =="
lacks "handoff prints no MEMORIES" "$o" "== MEMORIES =="
lacks "handoff prints no INSTRUCTIONS" "$o" "== INSTRUCTIONS =="
o=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command debrief "$f_MEMORY_DIR")
has "debrief prints MEMORIES" "$o" "== MEMORIES =="
has "debrief prints INSTRUCTIONS" "$o" "== INSTRUCTIONS =="
has "debrief prints TRANSCRIPT" "$o" "== TRANSCRIPT =="
lacks "debrief prints no FLAGS" "$o" "== FLAGS =="
lacks "debrief prints no BODIES" "$o" "== BODIES =="
has "debrief counts the memory issues" "$o" "memory_issues: "
o=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command audit "$f_MEMORY_DIR")
has "audit prints FLAGS" "$o" "== FLAGS =="
has "audit prints BODIES" "$o" "== BODIES =="
has "audit BODIES holds a memory body" "$o" "--- feedback-no-force-push.md"
lacks "audit prints no TRANSCRIPT" "$o" "== TRANSCRIPT =="

# --- The script never writes ---
before=$(find "$f_MEMORY_DIR" "$f_PROJECT" -path '*/.git' -prune -o -type f -exec cksum {} + | sort)
(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command audit "$f_MEMORY_DIR" > /dev/null)
after=$(find "$f_MEMORY_DIR" "$f_PROJECT" -path '*/.git' -prune -o -type f -exec cksum {} + | sort)
if [ "$before" = "$after" ]; then pass "the script changes no file"; else fail "the script changes a file"; fi

# --- Fixture with faults ---
made=$(sh "$make" memory-with-faults t-audit)
a_PROJECT=$(field "$made" PROJECT)
a_MEMORY_DIR=$(field "$made" MEMORY_DIR)
out=$(cd "$a_PROJECT" && CLAUDE_CONFIG_DIR=$(field "$made" CLAUDE_CONFIG_DIR) sh "$script" --command audit "$a_MEMORY_DIR")
has "dangling link" "$out" "dangling-link: feedback-notes.md -> [[commit-template]]"
has "missing Why" "$out" "missing-why: feedback-notes.md"
has "missing How to apply" "$out" "missing-how-to-apply: feedback-notes.md"
has "possible secret with line number" "$out" "possible-secret(api-key): project-staging-deploy.md:8"
lacks "secret value stays out of the output" "$out" "sk-evalfake0123456789abcdefABCDEF"
has "handoff of a gone branch" "$out" "branch=gone"
has "harness keys show for a file that has them" "$out" "originSessionId=11111111-2222-3333-4444-555555555555"

# --- Secrets stay out of BODIES ---
out=$(cd "$a_PROJECT" && CLAUDE_CONFIG_DIR=$(field "$made" CLAUDE_CONFIG_DIR) sh "$script" --command audit "$a_MEMORY_DIR")
has "BODIES holds the faulty memory" "$out" "--- project-staging-deploy.md"
lacks "BODIES masks the secret value" "$out" "sk-evalfake0123456789abcdefABCDEF"
has "BODIES shows the mask" "$out" "****"

# --- Current session and transcript ---
tkey=$(printf '%s' "$(cd "$f_PROJECT" && pwd -P)" | sed 's/[^A-Za-z0-9]/-/g')
tdir=$cfg/projects/$tkey
user_line() { # text
  printf '{"type":"user","message":{"role":"user","content":%s}}\n' "$(printf '%s' "$1" | sed 's/\\/\\\\/g; s/"/\\"/g; s/^/"/; s/$/"/')"
}
{
  user_line "Always run just build, never make."
  user_line "<system-reminder>harness text</system-reminder>"
  user_line "Another Claude session sent a message: noise"
  printf '{"type":"user","isCompactSummary":true,"message":{"role":"user","content":"summary text"}}\n'
  printf '{"type":"user","message":{"role":"user","content":[{"type":"tool_result","content":"tool text"}]}}\n'
  user_line "The token is ghp_evalFAKE0123456789abcdefghij012345 for staging."
  printf '{"type":"system","subtype":"compact_boundary","content":"Conversation compacted"}\n'
  user_line "A message after the boundary."
} > "$tdir/sess-compacted.jsonl"
user_line "No compaction here." > "$tdir/sess-plain.jsonl"
out=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command debrief --session sess-compacted "$f_MEMORY_DIR")
has "the given session is used" "$out" "session_id: sess-compacted (given)"
has "compaction is found" "$out" "compacted: yes"
has "a message before the boundary is shown" "$out" "U Always run just build, never make."
lacks "a message after the boundary is not shown" "$out" "A message after the boundary."
lacks "harness text is dropped" "$out" "harness text"
lacks "agent messages are dropped" "$out" "noise"
lacks "the compact summary is dropped" "$out" "summary text"
lacks "tool results are dropped" "$out" "tool text"
lacks "a secret in the transcript is masked" "$out" "ghp_evalFAKE0123456789abcdefghij012345"
has "the message count is shown" "$out" "messages: 2 of 2"
out=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command handoff --session sess-plain "$f_MEMORY_DIR")
has "no compaction" "$out" "compacted: no"
lacks "no messages without a compaction" "$out" "No compaction here."
# Two active transcripts: the newest can belong to another session, so there is no guess.
out=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command debrief --session 'ABC$(x)' "$f_MEMORY_DIR")
has "two active sessions: no guess for a bad id" "$out" "session_id: unknown (3 active sessions, no guess)"
lacks "two active sessions: no file counts as this session" "$out" "this_session=yes"
# One active transcript: the guess is the newest.
made=$(sh "$make" branch-with-handoffs t-guess)
g_PROJECT=$(field "$made" PROJECT)
g_MEMORY_DIR=$(field "$made" MEMORY_DIR)
g_cfg=$(field "$made" CLAUDE_CONFIG_DIR)
out=$(cd "$g_PROJECT" && CLAUDE_CONFIG_DIR=$g_cfg sh "$script" --command debrief --session 'ABC$(x)' "$g_MEMORY_DIR")
has "a bad session id falls back to a guess" "$out" "guessed from the newest transcript"
out=$(cd "$g_PROJECT" && CLAUDE_CONFIG_DIR=$g_cfg sh "$script" --command debrief --session missing-id "$g_MEMORY_DIR")
has "an unknown session id falls back to a guess" "$out" "guessed from the newest transcript"
nojq=$work/nojq-bin
mkdir -p "$nojq"
for t in sh sed awk grep cut head tail tr wc ls date git cat sort paste dirname basename pwd find; do
  p=$(command -v "$t" || true)
  [ -n "$p" ] && ln -sf "$p" "$nojq/$t"
done
out=$(cd "$f_PROJECT" && PATH=$nojq CLAUDE_CONFIG_DIR=$cfg "$nojq/sh" "$script" --command debrief --session sess-compacted "$f_MEMORY_DIR")
has "without jq the script says so" "$out" "compacted: yes (jq is missing"
lacks "without jq the script reads no message" "$out" "U Always run"

# --- Memory issues ---
out=$(cd "$a_PROJECT" && CLAUDE_CONFIG_DIR=$(field "$made" CLAUDE_CONFIG_DIR) sh "$script" --command debrief "$a_MEMORY_DIR")
has "stale handoffs count as memory issues" "$out" "memory_issues: "
lacks "the faulty fixture has issues" "$out" "memory_issues: 0"
out=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command pickup "$f_MEMORY_DIR")
has "pickup counts the stale handoff" "$out" "memory_issues: 1"

# --- Auto memory off ---
out=$(cd "$f_PROJECT" && CLAUDE_CODE_DISABLE_AUTO_MEMORY=1 CLAUDE_CONFIG_DIR=$cfg sh "$script" --command audit)
has "env var turns auto memory off" "$out" "auto_memory: off"
has "reason names the env var" "$out" "reason: env CLAUDE_CODE_DISABLE_AUTO_MEMORY=1"
has "directory found without an argument" "$out" "memory_dir: $f_MEMORY_DIR"
has "files found without an argument" "$out" "session-handoff-feat-cache.md date="
mkdir -p "$f_PROJECT/.claude"
printf '{"autoMemoryEnabled": false}\n' > "$f_PROJECT/.claude/settings.json"
out=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command pickup)
has "settings file turns auto memory off" "$out" "reason: autoMemoryEnabled=false in $f_PROJECT/.claude/settings.json"
printf '{"autoMemoryDirectory": "%s/elsewhere"}\n' "$work" > "$f_PROJECT/.claude/settings.local.json"
out=$(cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command pickup)
has "autoMemoryDirectory moves the directory" "$out" "memory_dir: $work/elsewhere (does not exist)"
has "missing directory is reported" "$out" "memory sections skipped"

# --- Auto memory off: the rules of Claude Code ---
am=$work/am
mkdir -p "$am"
git -C "$am" init -q -b main
mkdir -p "$am/.claude"
printf '{"autoMemoryEnabled": false, "autoMemoryDirectory": "%s/ignored-dir"}\n' "$work" > "$am/.claude/settings.json"
out=$(run "$am" --command pickup)
lacks "autoMemoryDirectory in the project settings is ignored" "$out" "ignored-dir"
has "a missing memory directory has memory_store missing" "$out" "memory_store: missing"
rm -f "$am/.claude/settings.json"
mkdir -p "$work/managed"
printf '{"autoMemoryEnabled": false, "autoMemoryDirectory": "%s/managed-mem"}\n' "$work" > "$work/managed/managed-settings.json"
printf '{"autoMemoryEnabled": true}\n' > "$am/.claude/settings.local.json"
out=$(run_with "DEBRIEF_MANAGED_DIR=$work/managed" "$am" --command pickup)
has "a managed setting wins over a local setting" "$out" "reason: autoMemoryEnabled=false in $work/managed/managed-settings.json"
has "a managed autoMemoryDirectory counts" "$out" "memory_dir: $work/managed-mem (does not exist)"
rm -f "$am/.claude/settings.local.json"
for v in TRUE yes On 1; do
  out=$(run_with "CLAUDE_CODE_DISABLE_AUTO_MEMORY=$v" "$am" --command pickup)
  has "env value $v turns auto memory off" "$out" "reason: env CLAUDE_CODE_DISABLE_AUTO_MEMORY=$v"
done
for v in 0 false off; do
  out=$(run_with "CLAUDE_CODE_DISABLE_AUTO_MEMORY=$v" "$am" --command pickup)
  has "env value $v is not a reason" "$out" "reason: unknown"
done
out=$(run_with "CLAUDE_CODE_SIMPLE=1" "$am" --command pickup)
has "CLAUDE_CODE_SIMPLE turns auto memory off" "$out" "reason: env CLAUDE_CODE_SIMPLE=1"
mkdir -p "$work/ms-empty" "$work/ms-full"
printf 'x\n' > "$work/ms-full/MEMORY.md"
out=$(run "$am" --command pickup "$work/ms-empty")
has "an empty memory directory has memory_store empty" "$out" "memory_store: empty"
out=$(run "$am" --command pickup "$work/ms-full")
has "a memory directory with files has memory_store existing" "$out" "memory_store: existing"

# --- Index limits count characters, not bytes ---
idx_dir=$work/idx
mkdir -p "$idx_dir/mem"
ascii87=$(printf '%087d' 0 | tr 0 a)
ascii50=$(printf '%050d' 0 | tr 0 a)
printf -- '- [A](a.md) %s\xe2\x80\x94%s\n' "$ascii87" "$ascii50" > "$idx_dir/mem/MEMORY.md"
printf -- '- [B](b.md) %s\xe2\x80\x94%s\n' "$ascii87" "${ascii50}xxxxxxxxxxxx" >> "$idx_dir/mem/MEMORY.md"
printf -- '---\nname: a\ndescription: d\nmetadata:\n  type: user\n---\nx\n' > "$idx_dir/mem/a.md"
printf -- '---\nname: b\ndescription: d\nmetadata:\n  type: user\n---\nx\n' > "$idx_dir/mem/b.md"
out=$(run "$idx_dir" --command handoff "$idx_dir/mem")
lacks "a short line with a multibyte character is not flagged" "$out" "lines_over_150_chars: 1("
has "a long line is flagged" "$out" "2("
mkdir -p "$idx_dir/mem2"
printf -- '- [A](a.md) hook\n- [Gone](gone.md) hook\n' > "$idx_dir/mem2/MEMORY.md"
cp "$idx_dir/mem/a.md" "$idx_dir/mem/b.md" "$idx_dir/mem2/"
out=$(run "$idx_dir" --command handoff "$idx_dir/mem2")
has "link without a file" "$out" "index_links_without_file: gone.md"
has "file without an index line" "$out" "files_without_index_line: b.md"
mkdir -p "$idx_dir/mem3"
cp "$idx_dir/mem/a.md" "$idx_dir/mem3/"
out=$(run "$idx_dir" --command handoff "$idx_dir/mem3")
has "missing MEMORY.md" "$out" "MEMORY.md: missing"

# --- Git edge cases ---
repo=$work/repo
mkdir -p "$repo"
git -C "$repo" init -q -b main
git -C "$repo" -c user.email=e@e.invalid -c user.name=e commit -q --allow-empty -m first
git -C "$repo" checkout -q --detach
out=$(run "$repo" --command pickup "$work/nomem")
has "detached HEAD slug names the worktree" "$out" "slug: detached-repo"
has "detached HEAD branch" "$out" "branch: (detached)"
git -C "$repo" checkout -q main
printf 'x\n' > "$repo/new.txt"
out=$(run "$repo" --command pickup "$work/nomem")
has "changed paths are counted" "$out" "status: 1 changed paths"
has "no upstream" "$out" "unpushed: (no upstream)"
nogit=$work/nogit
mkdir -p "$nogit"
out=$(run "$nogit" --command pickup "$work/nomem")
has "outside git: slug" "$out" "slug: nobranch"
has "outside git: branch" "$out" "(not a git repository)"

# --- Other sessions ---
out=$(cd "$g_PROJECT" && CLAUDE_CONFIG_DIR=$g_cfg sh "$script" --command handoff --session eval-session-feature "$g_MEMORY_DIR")
has "SESSIONS section is printed" "$out" "== SESSIONS =="
has "no other session: active 0" "$out" "active: 0"
gkey=$(printf '%s' "$(cd "$g_PROJECT" && pwd -P)" | sed 's/[^A-Za-z0-9]/-/g')
gdir=$g_cfg/projects/$gkey
other_line() { # branch, cwd
  printf '{"type":"user","cwd":"%s","gitBranch":"%s","message":{"role":"user","content":"hi"}}\n' "$2" "$1"
}
other_line feat/cache /tmp/wt-a > "$gdir/aaaaaaaa-1111-2222-3333-444444444444.jsonl"
other_line other-branch /tmp/wt-b > "$gdir/bbbbbbbb-1111-2222-3333-444444444444.jsonl"
touch -t 202001010000 "$gdir/bbbbbbbb-1111-2222-3333-444444444444.jsonl"
out=$(cd "$g_PROJECT" && CLAUDE_CONFIG_DIR=$g_cfg sh "$script" --command handoff --session eval-session-feature "$g_MEMORY_DIR")
has "one other active session" "$out" "active: 1"
has "other session shows the short id" "$out" "  aaaaaaaa last_write="
has "other session shows the branch" "$out" "branch=feat/cache cwd=/tmp/wt-a same_branch=yes"
lacks "an old transcript is not active" "$out" "bbbbbbbb"
out=$(cd "$g_PROJECT" && CLAUDE_CONFIG_DIR=$g_cfg sh "$script" --command debrief --session eval-session-feature "$g_MEMORY_DIR")
has "handoff with an active session on its branch" "$out" "session-handoff-feat-cache.md date="
has "active_session is yes for that branch" "$out" "branch=current active_session=yes"
has "active_session is no for another branch" "$out" "branch=merged-into-main active_session=no"
has "an active handoff is not a memory issue" "$out" "memory_issues: 1"
out=$(cd "$g_PROJECT" && CLAUDE_CONFIG_DIR=$g_cfg sh "$script" --command debrief "$g_MEMORY_DIR")
has "two active transcripts: no guess without an id" "$out" "session_id: unknown (2 active sessions, no guess)"
has "the list holds every active session when the id is unknown" "$out" "active: 2"
other_line other-branch /tmp/wt-b > "$gdir/bbbbbbbb-1111-2222-3333-444444444444.jsonl"
out=$(cd "$g_PROJECT" && CLAUDE_CONFIG_DIR=$g_cfg sh "$script" --command pickup --session eval-session-feature "$g_MEMORY_DIR")
has "pickup shows two other sessions" "$out" "active: 2"
has "a session on another branch has same_branch=no" "$out" "branch=other-branch cwd=/tmp/wt-b same_branch=no"
has "no registry: liveness is guessed" "$out" "liveness: guessed"

# --- Real liveness: the registry of Claude Code lists the running sessions ---
if [ -r "/proc/$$/stat" ]; then
  mkdir -p "$g_cfg/sessions"
  mystart=$(sed 's/^.*) //' "/proc/$$/stat" | awk '{print $20}')
  deadpid=$(sh -c 'echo $$')
  registry() { # pid, session id, start time, status
    printf '{"pid":%s,"sessionId":"%s","procStart":"%s","status":"%s"}\n' "$1" "$2" "$3" "$4" > "$g_cfg/sessions/$2.json"
  }
  other_line feat/cache /tmp/wt-a > "$gdir/aaaaaaaa-1111-2222-3333-444444444444.jsonl"
  touch -t 202001010000 "$gdir/aaaaaaaa-1111-2222-3333-444444444444.jsonl"
  other_line other-branch /tmp/wt-b > "$gdir/bbbbbbbb-1111-2222-3333-444444444444.jsonl"
  other_line other-branch /tmp/wt-c > "$gdir/cccccccc-1111-2222-3333-444444444444.jsonl"
  registry "$$" aaaaaaaa-1111-2222-3333-444444444444 "$mystart" busy
  registry "$deadpid" bbbbbbbb-1111-2222-3333-444444444444 "$mystart" busy
  registry "$$" cccccccc-1111-2222-3333-444444444444 1 busy
  out=$(cd "$g_PROJECT" && CLAUDE_CONFIG_DIR=$g_cfg sh "$script" --command pickup --session eval-session-feature "$g_MEMORY_DIR")
  has "registry: liveness is process" "$out" "liveness: process"
  has "registry: only the running session is active" "$out" "active: 1"
  has "registry: a running session is active with an old transcript" "$out" "  aaaaaaaa last_write="
  has "registry: the status shows" "$out" "same_branch=yes status=busy"
  lacks "registry: a stopped process is not active, even with a new transcript" "$out" "bbbbbbbb"
  lacks "registry: a wrong start time is not active" "$out" "cccccccc"
  rm -f "$g_cfg/sessions/aaaaaaaa-1111-2222-3333-444444444444.json"
  out=$(cd "$g_PROJECT" && CLAUDE_CONFIG_DIR=$g_cfg sh "$script" --command pickup --session eval-session-feature "$g_MEMORY_DIR")
  has "registry with no running session: the guess returns" "$out" "liveness: guessed"
  rm -rf "$g_cfg/sessions"
fi

# --- Inventory ---
out=$(cd "$a_PROJECT" && CLAUDE_CONFIG_DIR=$(field "$(sh "$make" memory-with-faults t-inv)" CLAUDE_CONFIG_DIR) sh "$script" --command audit "$a_MEMORY_DIR")
has "audit prints INVENTORY" "$out" "== INVENTORY =="
has "INVENTORY counts the files" "$out" "count: 7"
has "INVENTORY numbers start at 1" "$out" "
1 "
first=$(printf '%s\n' "$out" | sed -n '/^== INVENTORY ==/,/^== /p' | grep -E '^[0-9]+ ' | head -n 1 | cut -d' ' -f2)
second=$(printf '%s\n' "$out" | sed -n '/^== INVENTORY ==/,/^== /p' | grep -E '^[0-9]+ ' | sed -n 2p | cut -d' ' -f2)
if [ "$first" = "feedback" ] && [ "$second" = "feedback" ]; then pass "INVENTORY sorts by type"; else fail "INVENTORY sorts by type ($first, $second)"; fi
has "INVENTORY shows the index state" "$out" " ok "
lacks "other commands print no INVENTORY" "$(cd "$a_PROJECT" && CLAUDE_CONFIG_DIR=$(field "$made" CLAUDE_CONFIG_DIR) sh "$script" --command debrief "$a_MEMORY_DIR")" "== INVENTORY =="

# --- Detached worktrees ---
git -C "$repo" checkout -q main
git -C "$repo" worktree add -q --detach "$work/wt-one" > /dev/null 2>&1
git -C "$repo" worktree add -q --detach "$work/wt-two" > /dev/null 2>&1
one=$(run "$work/wt-one" --command pickup "$work/nomem" | sed -n 's/^slug: //p')
two=$(run "$work/wt-two" --command pickup "$work/nomem" | sed -n 's/^slug: //p')
if [ "$one" = "detached-wt-one" ] && [ "$two" = "detached-wt-two" ]; then pass "two detached worktrees get two slugs"; else fail "two detached worktrees get two slugs ($one, $two)"; fi

# --- Other projects ---
made=$(sh "$make" memory-with-faults t-other)
o_PROJECT=$(field "$made" PROJECT)
o_MEMORY_DIR=$(field "$made" MEMORY_DIR)
o_cfg=$(field "$made" CLAUDE_CONFIG_DIR)
out=$(cd "$o_PROJECT" && CLAUDE_CONFIG_DIR=$o_cfg sh "$script" --command audit "$o_MEMORY_DIR")
has "audit prints OTHER_PROJECTS" "$out" "== OTHER_PROJECTS =="
has "with no other project the section says none" "$(printf '%s\n' "$out" | sed -n '/^== OTHER_PROJECTS ==/,$p')" "none"
om=$o_cfg/projects/other-app/memory
mkdir -p "$om"
printf -- '---\nname: feedback-just-build\ndescription: Use just build, not make\nmetadata:\n  type: feedback\n---\nBody.\n' > "$om/feedback-just-build.md"
printf -- '---\nname: user-key\ndescription: The key is sk-evalfake0123456789abcdefABCDEF here\nmetadata:\n  type: user\n---\nBody.\n' > "$om/user-key.md"
printf -- '---\nname: session-handoff-main\ndescription: Handoff\nmetadata:\n  type: project\n---\nBody.\n' > "$om/session-handoff-main.md"
printf -- '- [x](x.md) hook\n' > "$om/MEMORY.md"
out=$(cd "$o_PROJECT" && CLAUDE_CONFIG_DIR=$o_cfg sh "$script" --command audit "$o_MEMORY_DIR")
has "OTHER_PROJECTS lists a memory of another project" "$out" "other-app|feedback-just-build.md|feedback|Use just build, not make"
lacks "OTHER_PROJECTS skips the handoffs" "$out" "other-app|session-handoff-main.md"
lacks "OTHER_PROJECTS skips the index" "$out" "other-app|MEMORY.md"
lacks "OTHER_PROJECTS masks a secret" "$out" "sk-evalfake0123456789abcdefABCDEF here"
has "OTHER_PROJECTS shows the mask" "$out" "The key is **** here"
lacks "OTHER_PROJECTS skips the current project" "$(printf '%s\n' "$out" | sed -n '/^== OTHER_PROJECTS ==/,$p')" "|project-staging-deploy.md|"
out=$(cd "$o_PROJECT" && CLAUDE_CONFIG_DIR=$o_cfg sh "$script" --command debrief "$o_MEMORY_DIR")
lacks "debrief prints no OTHER_PROJECTS" "$out" "== OTHER_PROJECTS =="

# --- Instruction files ---
claude_case() { # name, then a setup command. Print the INSTRUCTIONS section.
  d=$work/cm-$1
  mkdir -p "$d"
  git -C "$d" init -q -b main
  (cd "$d" && eval "$2")
  run "$d" --command debrief "$work/nomem" | sed -n '/== INSTRUCTIONS ==/,$p'
}
out=$(claude_case only-agents "printf 'rule\n' > AGENTS.md")
has "AGENTS.md alone loads" "$out" "kind=agents loaded=yes load_reason=no-claude-file"
out=$(claude_case both "printf 'rule\n' > AGENTS.md; printf 'rule\n' > CLAUDE.md")
has "AGENTS.md beside CLAUDE.md does not load" "$out" "kind=agents loaded=no load_reason=none"
out=$(claude_case import "printf 'rule\n' > AGENTS.md; printf '@AGENTS.md\n' > CLAUDE.md")
has "AGENTS.md loads through an import" "$out" "kind=agents loaded=yes load_reason=import"
has "CLAUDE.md lists its import" "$out" "imports=$work/cm-import/AGENTS.md"
has "a file with only an import is import_only" "$out" "import_only=yes"
has "an import-only file lists its target" "$out" "  import_target=$work/cm-import/AGENTS.md writable=yes readonly_reason=none"
out=$(claude_case import-mixed "printf 'rule\n' > AGENTS.md; printf '# Rules\n@AGENTS.md\n' > CLAUDE.md")
has "a file with text beside an import is not import_only" "$out" "import_only=no"
lacks "a mixed file lists no import target" "$out" "import_target="
out=$(claude_case import-many "mkdir docs; printf 'a\n' > docs/a.md; printf 'b\n' > docs/b.md; printf '@docs/a.md\n\n@docs/b.md\n' > CLAUDE.md")
has "an import-only file lists each target" "$out" "import_target=$work/cm-import-many/docs/b.md writable=yes"
out=$(claude_case import-chain "mkdir docs; printf '@b.md\n' > docs/a.md; printf 'text\n' > docs/b.md; printf '@docs/a.md\n' > CLAUDE.md")
has "a chain of imports ends at the file with text" "$out" "import_target=$work/cm-import-chain/docs/b.md writable=yes readonly_reason=none via=$work/cm-import-chain/CLAUDE.md > $work/cm-import-chain/docs/a.md"
lacks "an import-only middle file is not a target" "$out" "import_target=$work/cm-import-chain/docs/a.md"
out=$(claude_case import-cycle "mkdir docs; printf '@b.md\n' > docs/a.md; printf '@a.md\n' > docs/b.md; printf '@docs/a.md\n' > CLAUDE.md")
has "a cycle of imports ends" "$out" "import_target="
out=$(claude_case import-missing "printf '@docs/gone.md\n' > CLAUDE.md")
has "a missing import target is read-only" "$out" "import_target=$work/cm-import-missing/docs/gone.md writable=no readonly_reason=missing"
out=$(claude_case span "printf 'rule\n' > AGENTS.md; printf 'Write \`@AGENTS.md\` to import.\n' > CLAUDE.md")
has "an import in a code span does not count" "$out" "kind=agents loaded=no"
out=$(claude_case fence "printf 'rule\n' > AGENTS.md; printf '\`\`\`\n@AGENTS.md\n\`\`\`\n' > CLAUDE.md")
has "an import in a fenced block does not count" "$out" "kind=agents loaded=no"
out=$(claude_case link "printf 'rule\n' > AGENTS.md; ln -s AGENTS.md CLAUDE.md")
has "CLAUDE.md link shows its target" "$out" "kind=claude loaded=yes load_reason=always symlink=$work/cm-link/AGENTS.md"
has "AGENTS.md behind a link loads" "$out" "kind=agents loaded=yes load_reason=link"
out=$(claude_case local "printf 'rule\n' > CLAUDE.local.md")
has "CLAUDE.local.md loads" "$out" "kind=local loaded=yes"
out=$(claude_case nested "mkdir -p sub; printf 'rule\n' > sub/AGENTS.md; git add -A")
has "nested files are listed" "$out" "sub/AGENTS.md"
has "nested files show the write state" "$out" "sub/AGENTS.md kind=agents writable=yes readonly_reason=none"
out=$(claude_case none "true")
has "no instruction file" "$out" "files: none"

# --- Layers, write state and rule files ---
out=$(claude_case local-layer "printf 'rule\n' > CLAUDE.local.md")
has "CLAUDE.local.md is the local layer" "$out" "layer=local kind=local"
out=$(claude_case project-layer "printf 'rule\n' > CLAUDE.md")
has "a file at the git root is the project layer" "$out" "layer=project kind=claude"
has "a normal file is writable" "$out" "writable=yes readonly_reason=none"
d=$work/cm-sub
mkdir -p "$d/pkg"
git -C "$d" init -q -b main
printf 'rule\n' > "$d/pkg/CLAUDE.md"
printf 'rule\n' > "$d/CLAUDE.md"
out=$(run "$d/pkg" --command debrief "$work/nomem" | sed -n '/== INSTRUCTIONS ==/,$p')
has "a file below the git root is the subdirectory layer" "$out" "file=$d/pkg/CLAUDE.md layer=subdirectory"
has "a file at the git root stays the project layer" "$out" "file=$d/CLAUDE.md layer=project"
out=$(claude_case readonly "printf 'rule\n' > CLAUDE.md; chmod a-w CLAUDE.md")
has "a file with no write permission is read-only" "$out" "writable=no readonly_reason=permission"
chmod u+w "$work/cm-readonly/CLAUDE.md"
shdoc=$HOME/.config/claude/skills/debrief/SKILL.md
if [ -f "$shdoc" ] && case "$(real_path "$shdoc")" in /nix/store/*) true ;; *) false ;; esac; then
  out=$(claude_case nix-store "ln -s '$shdoc' CLAUDE.md")
  has "a link into the Nix store is read-only" "$out" "writable=no readonly_reason=nix-store"
else
  echo "SKIP the Nix store check: no file of the store is at hand"
fi
mkdir -p "$work/managed-i"
printf 'rule\n' > "$work/managed-i/CLAUDE.md"
out=$(run_with "DEBRIEF_MANAGED_DIR=$work/managed-i" "$work/cm-project-layer" --command debrief "$work/nomem" | sed -n '/== INSTRUCTIONS ==/,$p')
has "the managed file has the managed layer" "$out" "file=$work/managed-i/CLAUDE.md layer=managed"
has "the managed file is read-only" "$out" "layer=managed kind=claude loaded=yes load_reason=always symlink=no imports=none writable=no readonly_reason=managed"
printf 'rule\n' > "$work/home/.claude/CLAUDE.md"
out=$(run "$work/cm-project-layer" --command debrief "$work/nomem" | sed -n '/== INSTRUCTIONS ==/,$p')
has "the user file has the user layer" "$out" "file=$work/home/.claude/CLAUDE.md layer=user"
rm -f "$work/home/.claude/CLAUDE.md"
out=$(claude_case rules "printf 'rule\n' > AGENTS.md; mkdir -p .claude/rules; printf 'one\n' > .claude/rules/a.md; printf -- '---\npaths:\n  - src/**\n---\ntwo\n' > .claude/rules/b.md")
has "a rule file has the kind rule" "$out" "rules/a.md layer=project kind=rule loaded=yes load_reason=always"
has "a rule file with no paths key loads" "$out" "rules/a.md layer=project kind=rule loaded=yes load_reason=always symlink=no imports=none writable=yes readonly_reason=none paths=no"
has "a rule file with a paths key is conditional" "$out" "rules/b.md layer=project kind=rule loaded=conditional load_reason=paths"
has "a rule file does not stop AGENTS.md from loading" "$out" "kind=agents loaded=yes load_reason=no-claude-file"
mkdir -p "$work/home/.claude/rules"
printf 'rule\n' > "$work/home/.claude/rules/u.md"
out=$(run "$work/cm-project-layer" --command debrief "$work/nomem" | sed -n '/== INSTRUCTIONS ==/,$p')
has "a user rule file has the user layer" "$out" "rules/u.md layer=user kind=rule"
rm -rf "$work/home/.claude/rules"

# --- Arguments ---
if sh "$script" --command reflect > /dev/null 2>&1; then fail "reflect exits 2"; else pass "reflect exits 2"; fi
if sh "$script" --command bogus > /dev/null 2>&1; then fail "bad mode exits 2"; else pass "bad mode exits 2"; fi
if sh "$script" --nope > /dev/null 2>&1; then fail "bad option exits 2"; else pass "bad option exits 2"; fi
if sh "$script" a b > /dev/null 2>&1; then fail "two directories exit 2"; else pass "two directories exit 2"; fi
if sh "$script" --session > /dev/null 2>&1; then fail "--session without a value exits 2"; else pass "--session without a value exits 2"; fi
if sh "$script" --command > /dev/null 2>&1; then fail "--command without a value exits 2"; else pass "--command without a value exits 2"; fi
if sh "$script" --help > /dev/null 2>&1; then pass "--help exits 0"; else fail "--help exits 0"; fi

# --- Speed ---
if [ "$clock_ok" = yes ]; then
  t0=$(millis)
  (cd "$f_PROJECT" && CLAUDE_CONFIG_DIR=$cfg sh "$script" --command debrief "$f_MEMORY_DIR" > /dev/null)
  t1=$(millis)
  small=$((t1 - t0))
  echo "TIME small fixture: $small ms (limit 300)"
  if [ "$small" -lt 300 ]; then pass "small fixture is fast"; else fail "small fixture is slow"; fi
else
  echo "SKIP the speed checks: this date has no sub-second clock"
fi

big=$work/big
mkdir -p "$big/mem" "$big/p"
git -C "$big/p" init -q -b main
git -C "$big/p" -c user.email=e@e.invalid -c user.name=e commit -q --allow-empty -m first
i=0
while [ "$i" -lt 100 ]; do
  git -C "$big/p" branch "feat/b$i"
  i=$((i + 1))
done
git -C "$big/p" checkout -q feat/b6
git -C "$big/p" -c user.email=e@e.invalid -c user.name=e commit -q --allow-empty -m own
git -C "$big/p" checkout -q main
d11=$(shift_date "$(date '+%Y-%m-%d')" -11)
i=0
while [ "$i" -lt 60 ]; do
  if [ $((i % 6)) -eq 0 ]; then
    n=session-handoff-feat-b$i
    printf -- '---\nname: %s\ndescription: d\nmetadata:\n  type: project\n---\nAs of %s 10:00, branch feat/b%s, HEAD abcdef1 (clean).\n' "$n" "$d11" "$i" > "$big/mem/$n.md"
  else
    n=feedback-n$i
    printf -- '---\nname: %s\ndescription: d\nmetadata:\n  type: feedback\n---\nBody [[x%s]].\n**Why:** x\n**How to apply:** y\n' "$n" "$i" > "$big/mem/$n.md"
  fi
  printf -- '- [T%s](%s.md) — hook\n' "$i" "$n" >> "$big/mem/MEMORY.md"
  i=$((i + 1))
done
t0=0
[ "$clock_ok" = no ] || t0=$(millis)
out=$(run "$big/p" --command audit "$big/mem")
if [ "$clock_ok" = yes ]; then
  t1=$(millis)
  large=$((t1 - t0))
  echo "TIME 60 memories, 100 branches: $large ms (limit 500)"
  if [ "$large" -lt 500 ]; then pass "large fixture is fast"; else fail "large fixture is slow"; fi
fi
has "large fixture: branch with its own commit exists" "$out" "session-handoff-feat-b6.md date=$d11 sha=abcdef1 age_days=11 branch=exists"
has "large fixture: branch merged into main" "$out" "session-handoff-feat-b12.md date=$d11 sha=abcdef1 age_days=11 branch=merged-into-main"
has "large fixture: dangling links" "$out" "dangling-link: feedback-n1.md -> [[x1]]"

echo
echo "$((total - failures)) of $total checks passed"
[ "$failures" -eq 0 ]
