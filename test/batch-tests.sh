#!/bin/bash
# batch-tests.sh - run test files in batch Emacs, several at once, bounded.
#
# Usage: test/batch-tests.sh run [-t SECONDS] [-m KB] -o LOG -n NAME COMMAND...
#        test/batch-tests.sh report [-b SECONDS -l LIST] [-f FAILED] DIRECTORY JOBS SECONDS [TIMES]
#        test/batch-tests.sh promote LIST NAME...
#
# The Makefile's test-all target runs one `run' per test file, or per
# shard of a file (batch-tests.el), as many at once as `make -j' allows,
# each logging to DIRECTORY, then `report'; its test target runs one per
# share of the local list, LIST.
#
# `run' runs COMMAND, a batch Emacs, with its standard input closed and
# SIGPIPE ignored, its output going to LOG.  It is killed once it runs
# past SECONDS (600), or once its resident memory passes KB (2097152,
# 2 GB), as test/gui-emacs.sh does a graphical Emacs; its status, 124
# and 137 then, goes to LOG.status.  It prints one line, NAME and the
# count ERT gave, and exits 0 whatever happened: `report' tells.
#
# `report' prints the log of each Emacs that failed, the tests that
# passed left out, then the counts of the run, which took SECONDS with
# JOBS Emacs at most at once; it exits 1 when an Emacs failed, and
# removes DIRECTORY otherwise.  The times of tests the Emacs wrote to
# DIRECTORY, NAME.times or NAME.I.times for the I-th share of a file,
# go to TIMES/NAME.times, replacing those of the same tests there:
# batch-tests.el shares a file's tests by them.  FAILED gets the names
# of the tests that failed, one a line, none when every test passed.
# With a budget of SECONDS, a run that passed fails still when its
# slowest Emacs used more processor time than that, as each wrote it to
# NAME.cpu: it then names tests of LIST to move out, enough to come
# back under the budget.
#
# `promote' puts each NAME first in LIST, after its comments, with
# today's date: a test that failed in the full run joins the local list
# so, and the tests leaving it first are those that never failed there.

set -u

usage() {
  echo "Usage: $0 run [-t SECONDS] [-m KB] -o LOG -n NAME COMMAND..." >&2
  echo "       $0 report [-b SECONDS -l LIST] [-f FAILED] DIRECTORY JOBS SECONDS [TIMES]" >&2
  echo "       $0 promote LIST NAME..." >&2
  exit 2
}

# ERT's summary, "Ran N tests, ... (DATE, SECONDS sec)", without the date.
ran() {
  grep '^Ran [0-9]* test' "$1" 2> /dev/null | tail -1 \
    | sed -E 's/ \([^,]*, ([0-9.]+) sec\)$/ (\1 s)/'
}

# Set rss to the resident memory of process $1 in kB, or to nothing once
# it is gone.  /proc, where there is one, as on Linux and MSYS2, gives it
# without starting a process; MSYS2's ps cannot, having no -o.
resident() {
  rss=
  if [ -d /proc ]; then
    local key value rest
    [ -r "/proc/$1/status" ] || return 0
    while read -r key value rest; do
      if [ "$key" = VmRSS: ]; then
        rss=$value
        return 0
      fi
    done < "/proc/$1/status"
  else
    rss=$(ps -o rss= -p "$1" 2> /dev/null | tr -d ' ')
  fi
}

run() {
  local limit=600 rss_limit=2097152 log='' name='' option OPTIND=1
  while getopts t:m:o:n: option; do
    case $option in
      t) limit=$OPTARG ;;
      m) rss_limit=$OPTARG ;;
      o) log=$OPTARG ;;
      n) name=$OPTARG ;;
      *) usage ;;
    esac
  done
  shift $((OPTIND - 1))
  [ $# -ge 1 ] && [ -n "$log" ] || usage
  [ -n "$name" ] || name=$log
  rm -f "$log.status" "$log.killed"
  # A batch Emacs keeps SIGPIPE's default action, which kills it when it
  # writes to a peer that just closed; ignored signals stay ignored
  # across exec.
  trap '' PIPE
  "$@" < /dev/null > "$log" 2>&1 &
  local pid=$!
  (
    # The watcher looks each half second without starting a process
    # where bash can wait on its own, 4.4 and later: on MSYS2 a process
    # costs tens of milliseconds and an antivirus scan, and eight
    # watchers starting four a second took two of eight processors.  It
    # reads a pipe from a sleep outlasting the limit, which never writes,
    # until the read times out.
    sleeper=
    trap '[ -z "$sleeper" ] || kill "$sleeper" 2> /dev/null; exit' TERM
    if [ "${BASH_VERSINFO[0]}" -gt 4 ] \
         || { [ "${BASH_VERSINFO[0]}" -eq 4 ] && [ "${BASH_VERSINFO[1]}" -ge 4 ]; }; then
      exec 3< <(exec sleep $((limit + 10)))
      sleeper=$!
    fi
    start=$SECONDS
    while kill -0 "$pid" 2> /dev/null; do
      reason=
      if [ $((SECONDS - start)) -ge "$limit" ]; then
        reason="still running after $limit s"
        echo 124 > "$log.killed"
      else
        resident "$pid"
        if [ -n "$rss" ] && [ "$rss" -gt "$rss_limit" ] 2> /dev/null; then
          reason="resident memory past $rss_limit kB"
          echo 137 > "$log.killed"
        fi
      fi
      if [ -n "$reason" ]; then
        echo "batch-tests: $reason: killed" >> "$log"
        # Emacs ends the processes it started as it exits on SIGTERM.
        kill "$pid" 2> /dev/null
        for _ in 1 2 3 4 5 6 7 8 9 10; do
          kill -0 "$pid" 2> /dev/null || break
          sleep 0.2
        done
        kill -9 "$pid" 2> /dev/null
        break
      fi
      if [ -n "$sleeper" ]; then
        read -r -t 0.5 -u 3 _
        # Past 128 the read timed out; else the sleep is gone.
        [ $? -gt 128 ] && continue
        sleeper=
      fi
      sleep 0.5
    done
    [ -z "$sleeper" ] || kill "$sleeper" 2> /dev/null
  ) &
  local watcher=$!
  wait "$pid"
  local status=$?
  kill "$watcher" 2> /dev/null
  wait "$watcher" 2> /dev/null
  if [ -s "$log.killed" ]; then
    status=$(cat "$log.killed")
  fi
  rm -f "$log.killed"
  echo "$status" > "$log.status"
  local summary
  summary=$(ran "$log")
  if [ "$status" -eq 0 ]; then
    echo "$name: ${summary:-no test ran}"
  else
    echo "$name: FAILED, status $status: ${summary:-no count}"
  fi
  return 0
}

# Merge the times of tests in DIRECTORY into those of the directory TIMES.
keep_times() {
  local directory=$1 times=$2 file name base bases=() old=()
  mkdir -p "$times" || return
  for file in "$directory"/*.times; do
    [ -e "$file" ] || continue
    name=${file##*/}
    name=${name%.times}
    base=${name%.[0-9]*}
    case " ${bases[*]-} " in
      *" $base "*) ;;
      *)
        bases+=("$base")
        [ ! -f "$times/$base.times" ] || old+=("$times/$base.times")
        ;;
    esac
  done
  [ ${#bases[@]} -gt 0 ] || return 0
  # The times kept first, then this run's, which replace them.  The
  # directory comes through the environment: awk -v reads the
  # backslashes of a Windows path, such as TEMP's, as escapes.
  TIMES="$times" awk '
    BEGIN { directory = ENVIRON["TIMES"] }
    NF == 2 {
      base = FILENAME
      sub(/^.*\//, "", base)
      sub(/\.times$/, "", base)
      sub(/\.[0-9]+$/, "", base)
      time[base " " $1] = $2
    }
    END {
      for (key in time) {
        split(key, part, " ")
        print part[2], time[key] > (directory "/" part[1] ".times.new")
      }
    }' ${old[@]+"${old[@]}"} "$directory"/*.times
  for base in "${bases[@]}"; do
    mv "$times/$base.times.new" "$times/$base.times"
  done
}

# Print the tests of the local list LIST to move out so that the tests
# left take about NEED seconds less, by the times the Emacs of DIRECTORY
# wrote: those that never failed in the full run first, then those that
# failed longest ago, the slowest first.
move_out() {
    local directory=$1 list=$2 need=$3
    awk '
    FNR == NR {
      if ($0 !~ /^[ \t]*(#|$)/)
        listed[$1] = (NF > 1 ? $2 : "-")
      next
    }
    NF == 2 && ($1 in listed) { time[$1] = $2 }
    END {
      for (name in time)
        print (listed[name] == "-" ? 0 : 1), listed[name], time[name], name
    }' "$list" "$directory"/*.times \
        | sort -k1,1n -k2,2 -k3,3gr \
        | awk -v need="$need" '{ if (sum >= need) exit; sum += $3; printf "  %s (%s s)\n", $4, $3 }'
}

report() {
    local budget='' list='' failed_out='' option OPTIND=1
    while getopts b:l:f: option; do
        case $option in
            b) budget=$OPTARG ;;
            l) list=$OPTARG ;;
            f) failed_out=$OPTARG ;;
            *) usage ;;
        esac
    done
    shift $((OPTIND - 1))
  [ $# -eq 3 ] || [ $# -eq 4 ] || usage
  [ -z "$budget" ] || [ -n "$list" ] || usage
  local directory=$1 jobs=$2 seconds=$3 times=${4-}
  local file name status count bad skip emacs=0 tests=0 unexpected=0 skipped=0
  local failed=() files=()
  for file in "$directory"/*.log "$directory"/*.log.status; do
    [ ! -e "$file" ] || files+=("$file")
  done
  [ ${#files[@]} -gt 0 ] || files=(/dev/null)
  # A line an Emacs: its name, status, and ERT's last count of tests,
  # unexpected results and skipped ones, "Ran N tests, N results as
  # expected, N unexpected[, N skipped] (...)".
  while read -r name status count bad skip; do
    emacs=$((emacs + 1))
    tests=$((tests + count))
    unexpected=$((unexpected + bad))
    skipped=$((skipped + skip))
    if [ "$status" != 0 ]; then
      failed+=("$name")
      echo
      echo "==== $name: status $status ===="
      grep -v '^ *passed ' "$directory/$name.log"
    fi
  done < <(
    # shellcheck disable=SC2016
    awk '
      FNR == 1 {
        file = FILENAME
        sub(/^.*\//, "", file)
        name = file
        sub(/\.log(\.status)?$/, "", name)
        seen[name] = 1
      }
      file ~ /\.status$/ { status[name] = $1; next }
      /^Ran [0-9]+ tests?, [0-9]+ results? as expected, [0-9]+ unexpected/ {
        count[name] = $2
        bad[name] = $8
        skip[name] = ($11 ~ /^skipped/) ? $10 : 0
      }
      END {
        for (name in seen)
          print name, (name in status) ? status[name] : "unknown", count[name] + 0, bad[name] + 0, skip[name] + 0
      }' "${files[@]}" | sort)
  [ -z "$times" ] || keep_times "$directory" "$times"
  if [ -n "$failed_out" ]; then
      awk '/^ +FAILED +[0-9]+\/[0-9]+ /{ print $3 }' "$directory"/*.log 2> /dev/null | sort -u > "$failed_out"
  fi
  echo
  echo "Ran $tests tests in $emacs batch Emacs, $jobs at once, in $seconds s:" \
    "$unexpected unexpected, $skipped skipped."
  if [ ${#failed[@]} -gt 0 ]; then
    echo "Failed: ${failed[*]}"
    echo "Logs: $directory"
    return 1
  fi
  if [ -n "$budget" ]; then
      local processor need
      processor=$(cat "$directory"/*.cpu 2> /dev/null | sort -g | tail -1)
      echo "The slowest Emacs used ${processor:-?} s of processor time, of a budget of $budget s."
      need=$(awk -v used="${processor:-0}" -v budget="$budget" -v jobs="$jobs" \
                 'BEGIN { if (used > budget) printf "%.3f", (used - budget) * jobs * 1.1 }')
      if [ -n "$need" ]; then
          echo "Past the budget: move these tests out of $list, which make test-all still runs:"
          move_out "$directory" "$list" "$need"
          rm -rf "$directory"
          return 1
      fi
  fi
  rm -rf "$directory"
}

promote() {
    [ $# -ge 2 ] || usage
    local list=$1 today
    shift
    today=$(date +%Y-%m-%d)
    awk -v today="$today" -v names="$*" '
    BEGIN {
      count = split(names, given, " ")
      for (i = 1; i <= count; i++)
        if (!(given[i] in adding)) { adding[given[i]] = 1; order[++added] = given[i] }
    }
    !done && /^[ \t]*(#|$)/ { print; next }
    !done { for (i = 1; i <= added; i++) print order[i], today; done = 1 }
    !($1 in adding) { print }
    END { if (!done) for (i = 1; i <= added; i++) print order[i], today }' "$list" > "$list.new" \
        && mv "$list.new" "$list" && echo "First in $list now, dated $today: $*"
}

[ $# -ge 1 ] || usage
command=$1
shift
case $command in
  run) run "$@" ;;
  report) report "$@" ;;
  promote) promote "$@" ;;
  *) usage ;;
esac
