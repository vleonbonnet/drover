#!/usr/bin/env bash
# cpu-share.sh jobs|command [PRIORITY]
#
# How drover's tests share this machine's processors with what the user
# does.  `jobs' prints how many test Emacs run at once, `command' the
# command that runs each at PRIORITY: nice, below the normal priority;
# utility, macOS's utility service class, elsewhere as nice; background,
# the lowest priority the system has, which Apple silicon runs on its
# efficiency cores only.
#
# The jobs leave cores to what the user does.  On Apple silicon, a
# third of its performance cores, or of its efficiency cores in the
# background: each job of the remote layer starts a peer Emacs or two
# besides, and 24 processes beside 12 performance cores slowed a
# computation of normal priority by 70%, where 8 slowed it none.
# Elsewhere, half the physical cores: on Core's 4 cores and 8 threads,
# the class of priority made no difference, as a test on a core's second
# thread slows what runs on the first, and 8, 4 and 2 jobs slowed that
# computation by 72%, 63% and 22%.  At least one job.
set -u
what=${1:?jobs or command}
priority=${2:-nice}
system=$(uname -s)

case $what in
    jobs)
        jobs=
        if [ "$system" = Darwin ]; then
            level=0
            [ "$priority" = background ] && level=1
            cores=$(sysctl -n "hw.perflevel$level.physicalcpu" 2> /dev/null)
            [ -n "$cores" ] && jobs=$((cores / 3))
        fi
        if [ -z "$jobs" ]; then
            cores=
            if [ -r /proc/cpuinfo ]; then
                cores=$(awk -F': *' '/^physical id/ {p = $2} /^core id/ {print p ":" $2}' /proc/cpuinfo | sort -u | wc -l)
            fi
            if [ -z "$cores" ] || [ "$cores" -eq 0 ]; then
                cores=$(getconf _NPROCESSORS_ONLN 2> /dev/null || echo 4)
            fi
            jobs=$((cores / 2))
        fi
        echo $((jobs > 0 ? jobs : 1))
        ;;
    command)
        case $system:$priority in
            Darwin:nice) echo "nice -n 10" ;;
            Darwin:utility) echo "taskpolicy -c utility" ;;
            Darwin:background) echo "taskpolicy -b" ;;
            # MSYS2 and Cygwin map nice 5 to 14 to Windows's BelowNormal,
            # 15 to 19 to Idle.
            *:nice | *:utility) echo "nice -n 10" ;;
            *:background) echo "nice -n 19" ;;
            *)
                echo "cpu-share.sh: PRIORITY is nice, utility or background, not $priority" >&2
                exit 2
                ;;
        esac
        ;;
    *)
        echo "usage: $0 jobs|command [PRIORITY]" >&2
        exit 2
        ;;
esac
