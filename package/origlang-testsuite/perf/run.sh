#!/usr/bin/env bash
set -euo pipefail

if [[ $# -lt 2 || $# -gt 4 ]]; then
    echo "Usage: bash $0 <measure_compile binary> <output directory> [timeout] [stack bytes]" >&2
    exit 2
fi

binary=$1
output=$2
limit=${3:-30s}
stack=${4:-67108864}
if [[ ! -x $binary || ! $stack =~ ^[1-9][0-9]*$ ]]; then
    echo "Provide an executable compiler measurement binary and a positive stack size." >&2
    exit 2
fi

script_dir=$(cd -- "$(dirname -- "$0")" && pwd)
corpus="$script_dir/../../../compile/positive/perf"
shopt -s nullglob
inputs=("$corpus"/*.origlang)
if [[ ${#inputs[@]} -eq 0 ]]; then
    echo "No performance inputs found in $corpus" >&2
    exit 2
fi

mkdir -p -- "$output"
printf 'input\tstatus\texit_code\tstack_bytes\tpeak_rss_kib\tlex_ms\tparse_ms\ttypecheck_ms\tir_ms\toptimize_ir1_ms\tlower_ms\toptimize_ir2_ms\n' > "$output/results.tsv"

for input in "${inputs[@]}"; do
    name=${input##*/}
    timings="$output/$name.timings.tsv"
    errors="$output/$name.stderr"
    memory="$output/$name.rss"
    exit_code=0
    # Signal only the compiler so timeout can reap it and retain its resource usage.
    LC_ALL=C /usr/bin/time -q -f '%M' -o "$memory" \
        timeout --foreground --verbose --kill-after=5s "$limit" "$binary" "$input" "$stack" \
        > "$timings" 2> "$errors" || exit_code=$?

    case $exit_code in
        0) status=success ;;
        124) status=timeout ;;
        137)
            if [[ $(<"$errors") == *"timeout: sending signal KILL"* ]]; then
                status=timeout
            else
                status=failure
            fi
            ;;
        *) status=failure ;;
    esac

    rss=$(cat -- "$memory")
    printf '%s\t%s\t%s\t%s\t%s' "$name" "$status" "$exit_code" "$stack" "${rss:-NA}" >> "$output/results.tsv"
    awk -F '\t' '
        { elapsed[$1] = $2 }
        END {
            count = split("lex parse typecheck ir optimize_ir1 lower optimize_ir2", phases, " ")
            for (i = 1; i <= count; i++) {
                printf "\t%s", (phases[i] in elapsed ? elapsed[phases[i]] : "NA")
            }
            print ""
        }
    ' "$timings" >> "$output/results.tsv"
done
