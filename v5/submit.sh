#!/bin/bash
set -euo pipefail
umask 077
wave=$1
[[ $wave =~ ^[a-z0-9]+$ ]]
batch=state/$wave
submit(){
 local stage=$1 count=$2 dep=${3:-} spec
 read -r name partition cpus limit mem minutes exclude < <(awk -v mode="$stage" '$1==mode' v5/resources.tsv)
 test "$name" = "$stage"
 local args=()
 if [[ -n "$exclude" && "$exclude" != none ]]; then args+=(--exclude="$exclude"); fi
 if ((count>0)); then args+=(--array="0-$((count-1))%$limit"); fi
 if [[ -n "$dep" ]]; then args+=(--dependency=afterok:"$dep" --kill-on-invalid-dep=yes); fi
 spec=$(sbatch --parsable -p "$partition" -c "$cpus" --mem="${mem}G" -t "$minutes" -J "lf-$stage" -o logs/%x-%A_%a.log "${args[@]}" v5/job.sh "$stage" "$wave")
 echo "$stage $spec" >> "$batch/jobs"
 echo "$stage $spec" >&2
 echo "$spec"
}
case "$2" in
 design)
  mkdir "$batch"
  for f in raw/*.tsv.gz; do
    k=${f##*/}
    k=${k%.tsv.gz}
    if [[ ! -d "design/$k" ]]; then echo "$k"; fi
  done | sort > "$batch/requested"
  test -s "$batch/requested"
  cat "$batch/requested"
  submit design 0 "${3:-}" ;;
 archive)
  shift 2
  test "$#" -gt 0
  read -r name partition cpus limit mem minutes exclude < <(awk '$1=="archive"' v5/resources.tsv)
  sbatch --parsable -p "$partition" -c "$cpus" --mem="${mem}G" -t "$minutes" -J lf-archive -o logs/lf-archive-%j.log v5/bundle.sh "$wave" "$@" ;;
 extract|fit)
  test -s "$batch/tasks.tsv"
  n=$(wc -l < "$batch/requested")
  if [[ $2 = extract ]]; then
    while read -r k; do mkdir -p "results/$k/results" "checks/$k"; done < "$batch/requested"
    e=$(submit extract $(($(wc -l < "$batch/tasks.tsv")-1)))
    b=$(submit pack $(((n+1)/2)) "$e")
  else b=${3:-}; fi
  if test -f v5/run.R; then
    p=$(submit prepare "$n" "$b")
    submit linear $(((n*5+1)/2)) "$p"
    submit tree $(((n*5+1)/2)) "$p"
  fi ;;
 *) exit 1 ;;
esac
