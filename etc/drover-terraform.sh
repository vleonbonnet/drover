#!/bin/sh
# drover's runs of Terraform: a plan saved for the user to approve, and
# the apply of that plan alone (see drover-drafts-terraform.el).
#
# Usage, on drover's host:
#
#   sh drover-terraform.sh run HOST OUT SPEC [NAME ENTRY]...
#
# It runs itself on HOST, through ssh, or here when HOST is -, given on
# the standard input of a shell: first the variables NAME, each the
# first line of the pass entry ENTRY, read here and written nowhere;
# then SPEC, a file of shell lines exporting the other variables and
# setting drover_command, one of those below, and its arguments; then
# this file.  OUT is a directory of this host for what the command tells.
#
#   plan ID DAYS PROGRAM DIRECTORY [ARGUMENT]...
#     Plans and saves the plan in the run directory of ID.  OUT gets the
#     plan, its text (plan.txt) and its JSON (plan.json).  Run
#     directories older than DAYS days go first.
#   apply ID DIGEST PROGRAM DIRECTORY
#     Starts the apply of the saved plan, once, on its own: it outlives
#     this shell and the connection.
#   wait ID SECONDS
#     Tells on the first line of OUT/told where the apply stands, once it
#     ended or after SECONDS, then the end of its log: "ended STATUS",
#     "running", "died", "unstarted" or "gone".
#   discard ID
#     Deletes the run directory, unless its apply runs.
#
# Exit status: 0; 10, the plan changes nothing; 11, Terraform failed to
# plan; 12, refused, the plan as good as before; 13, the apply started
# already; 14, refused, the plan can never be applied; 255, ssh failed.
# What went wrong is told on the standard error.

refuse() {
    status=$1
    shift
    printf '%s\n' "$*" >&2
    exit "$status"
}

# Print $1 as one word of a shell.
quote() {
    printf "'%s'" "$(printf '%s' "$1" | sed "s/'/'\\\\''/g")"
}

digest() {
    if command -v sha256sum >/dev/null 2>&1; then
        sha256sum <"$1"
    elif command -v shasum >/dev/null 2>&1; then
        shasum -a 256 <"$1"
    else
        openssl dgst -sha256 -r <"$1"
    fi | cut -d ' ' -f 1
}

run() {
    host=$1 out=$2 spec=$3
    shift 3
    umask 077
    secrets=
    while [ $# -ge 2 ]; do
        value=$(pass show "$2" 2>/dev/null </dev/null) || refuse 12 "pass shows no entry $2"
        value=$(printf '%s\n' "$value" | sed -n 1p)
        [ -n "$value" ] || refuse 12 "the first line of the pass entry $2 is empty"
        secrets="${secrets}export $1=$(quote "$value")
"
        shift 2
    done
    {
        printf '%s' "$secrets"
        cat "$spec" "$0"
    } | if [ "$host" = - ]; then
        sh -s
    else
        ssh -T -o BatchMode=yes -o ConnectTimeout=15 -o ServerAliveInterval=15 -o ServerAliveCountMax=4 "$host" sh -s
    fi >"$out/told"
    status=$?
    if [ "$status" -eq 0 ] && grep -q '^drover_command=.plan.$' "$spec"; then
        (cd "$out" && tar -xf - <told) || refuse 12 "the plan did not arrive whole"
        rm -f "$out/told"
    fi
    return "$status"
}

# Set run, the directory of the run $1.
find_run() {
    case $1 in
        '' | *[!A-Za-z0-9-]*) refuse 12 "no run is named $1" ;;
    esac
    root=${XDG_STATE_HOME:-$HOME/.local/state}/drover/terraform
    # A native Terraform of Windows does not read MSYS2's paths.
    if command -v cygpath >/dev/null 2>&1; then root=$(cygpath -m "$root"); fi
    run=$root/$1
}

# Set path to $1, a leading ~ of it this host's home.
expand() {
    case $1 in
        '~') path=$HOME ;;
        \~/*) path=$HOME/${1#??} ;;
        *) path=$1 ;;
    esac
}

# Enter the directory $2 and set program to $1, or refuse.
enter() {
    expand "$1"
    program=$path
    expand "$2"
    cd "$path" 2>/dev/null || refuse 12 "no directory $path to enter"
    command -v "$program" >/dev/null 2>&1 || refuse 12 "no $program here: name its path"
}

plan() {
    id=$1 days=$2
    find_run "$id"
    enter "$3" "$4"
    shift 4
    umask 077
    if ! { mkdir -p "$root" && chmod 700 "$root"; }; then refuse 12 "$root cannot be made"; fi
    find "$root" -mindepth 1 -maxdepth 1 -type d -mtime "+$days" -exec rm -rf {} +
    mkdir "$run" || refuse 12 "$run cannot be made"
    "$program" plan -input=false -no-color -lock-timeout=60s "$@" -detailed-exitcode -out="$run/plan" >"$run/log" 2>&1
    case $? in
        0)
            rm -rf "$run"
            exit 10
            ;;
        2) ;;
        *)
            tail -n 80 "$run/log" >&2
            rm -rf "$run"
            exit 11
            ;;
    esac
    if ! { "$program" show -no-color "$run/plan" >"$run/plan.txt" &&
               "$program" show -json "$run/plan" >"$run/plan.json"; } 2>"$run/log"; then
        tail -n 80 "$run/log" >&2
        rm -rf "$run"
        exit 11
    fi
    (cd "$run" && tar -cf - plan plan.txt plan.json)
    status=$?
    rm -f "$run/plan.txt" "$run/plan.json" "$run/log"
    [ "$status" -eq 0 ] || rm -rf "$run"
    return "$status"
}

apply() {
    find_run "$1"
    [ ! -d "$run/started" ] || refuse 13 "its apply started already"
    [ -f "$run/plan" ] || refuse 14 "its file is gone from $(hostname)"
    [ "$(digest "$run/plan")" = "$2" ] || refuse 14 "its file changed since the plan was shown"
    enter "$3" "$4"
    umask 077
    cat >"$run/apply.sh" <<'END'
trap '' HUP
echo $$ >"$DROVER_RUN/pid"
"$DROVER_PROGRAM" apply -input=false -no-color -lock-timeout=60s "$DROVER_RUN/plan" >"$DROVER_RUN/log" 2>&1
status=$?
rm -f "$DROVER_RUN/plan"
echo "$status" >"$DROVER_RUN/ended.new"
mv "$DROVER_RUN/ended.new" "$DROVER_RUN/ended"
END
    # Made by one shell alone, however many try: the plan is applied once.
    mkdir "$run/started" 2>/dev/null || refuse 13 "its apply started already"
    DROVER_RUN=$run DROVER_PROGRAM=$program
    export DROVER_RUN DROVER_PROGRAM
    if [ -n "${SSH_CONNECTION-}" ] && command -v cygpath >/dev/null 2>&1; then
        start_outside || {
            rmdir "$run/started"
            refuse 12 "Windows did not start it"
        }
    # In a process group of its own, which stopping this one leaves alone.
    elif command -v setsid >/dev/null 2>&1; then
        setsid sh "$run/apply.sh" >/dev/null 2>&1 </dev/null &
    else
        set -m
        sh "$run/apply.sh" >/dev/null 2>&1 </dev/null &
    fi
}

# Start the apply out of the connection: the ssh server of Windows ends
# all its connection started, whatever its group, as it closes.  Windows
# itself starts it, with the variables of this shell.
start_outside() {
    # shellcheck disable=SC2089 # The quotes are for Windows to read.
    DROVER_START="\"$(cygpath -w "$(command -v sh)")\" \"$run/apply.sh\""
    DROVER_IN=$(cygpath -w "$PWD")
    # shellcheck disable=SC2090
    export DROVER_START DROVER_IN
    # shellcheck disable=SC2016 # The variables are PowerShell's.
    powershell.exe -NoProfile -NonInteractive -Command '
$ErrorActionPreference = "Stop"
$variables = [string[]](Get-ChildItem Env: | ForEach-Object { $_.Name + "=" + $_.Value })
$startup = New-CimInstance -ClassName Win32_ProcessStartup -ClientOnly -Property @{
  EnvironmentVariables = $variables; ShowWindow = [uint16]0 }
$made = Invoke-CimMethod -ClassName Win32_Process -MethodName Create -Arguments @{
  CommandLine = $env:DROVER_START; CurrentDirectory = $env:DROVER_IN; ProcessStartupInformation = $startup }
exit $made.ReturnValue' </dev/null >&2
}

# Tell $1, where the apply stands, and the end of its log.
tell() {
    printf '%s\n' "$1"
    [ ! -f "$run/log" ] || tail -c 60000 "$run/log"
    exit 0
}

wait_for() {
    find_run "$1"
    if [ ! -d "$run/started" ]; then
        if [ -f "$run/plan" ]; then tell unstarted; else tell gone; fi
    fi
    left=$2
    while [ "$left" -gt 0 ]; do
        [ ! -f "$run/ended" ] || tell "ended $(cat "$run/ended")"
        if [ -f "$run/pid" ] && ! kill -0 "$(cat "$run/pid")" 2>/dev/null; then
            # It may have ended between the two looks.
            if [ -f "$run/ended" ]; then tell "ended $(cat "$run/ended")"; else tell died; fi
        fi
        sleep 1
        left=$((left - 1))
    done
    if [ -f "$run/pid" ]; then tell running; else tell died; fi
}

discard() {
    find_run "$1"
    if [ ! -f "$run/ended" ] && [ -f "$run/pid" ] && kill -0 "$(cat "$run/pid")" 2>/dev/null; then
        refuse 12 "its apply runs"
    fi
    rm -rf "$run"
}

drover_command=${drover_command-}
if [ -z "$drover_command" ]; then
    [ "${1-}" = run ] || refuse 12 "usage: drover-terraform.sh run HOST OUT SPEC [NAME ENTRY]..."
    shift
    run "$@"
else
    # Read whole before it runs, as the shell reads it from its input.
    {
        case $drover_command in
            plan) plan "$@" ;;
            apply) apply "$@" ;;
            wait) wait_for "$@" ;;
            discard) discard "$@" ;;
            *) refuse 12 "no command $drover_command" ;;
        esac
        exit $?
    } </dev/null
fi
