#!/bin/bash
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
output_dir="${1:-$here/output}"
workers="${2:-4}"
film_list="${3:-1,2,3,4,5}"
input_dir="${4:-$here/inputs}"
[[ "$workers" =~ ^[1-9][0-9]*$ ]] || { printf 'Worker count must be positive.\n' >&2; exit 2; }
[[ "$film_list" =~ ^([1-5],)*[1-5]$ ]] || { printf 'Film IDs must be a comma-separated selection from 1 to 5.\n' >&2; exit 2; }
Rscript --vanilla "$here/R/check_requirements.R"
mkdir -p "$output_dir/.work/logs"
IFS=, read -r -a movies <<< "$film_list"
for film in "${movies[@]}"; do
    printf 'Rendering movie %s with %s workers\n' "$film" "$workers"
    render_pids=()
    for ((shard=1; shard<=workers; shard++)); do
        Rscript --vanilla "$here/render_movies.R" "$input_dir" "$output_dir" "$workers" "$film" worker "$shard" \
            > "$output_dir/.work/logs/film-${film}-render-${shard}.log" 2>&1 &
        render_pids+=("$!")
    done
    failed=0
    for render_pid in "${render_pids[@]}"; do
        if ! wait "$render_pid"; then failed=1; fi
    done
    if [[ "$failed" -ne 0 ]]; then
        printf 'Frame workers failed for movie %s. See %s/.work/logs.\n' "$film" "$output_dir" >&2
        exit 1
    fi
    Rscript --vanilla "$here/render_movies.R" "$input_dir" "$output_dir" 1 "$film" encode
done
printf 'All requested movies encoded.\n'
