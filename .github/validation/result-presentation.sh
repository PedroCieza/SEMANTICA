#!/usr/bin/env bash
set -euo pipefail

production=da442bb5683e52520687b28f599749afc171f583
candidate=$(git rev-parse HEAD^)
baseline=c3442b8b4eef61105671ac507af5a34d7f0eb709
test "$(git rev-parse "$production^{tree}")" = 8005b21087c2039386b501682da475c543ceca1c
git diff --exit-code "$production" "$candidate" -- . ':(exclude)tests' ':(exclude).github'
git diff --exit-code "$candidate" HEAD -- . ':(exclude).github'
root="$RUNNER_TEMP/result-presentation"
mkdir -p "$root"/{baseline,candidate,base-lib,candidate-lib,evidence}
git archive "$baseline" | tar -x -C "$root/baseline"
git archive "$candidate" | tar -x -C "$root/candidate"
script="$PWD/.github/validation/result-presentation.R"
parity="$PWD/.github/validation/residual-parity.R"
documentation="$PWD/.github/validation/compare-documentation.sh"
workspace="$PWD"
git log -6 --format='%H %T %P' > "$root/evidence/source-identities.txt"
cd "$root"
export SEMANTICA_LIVE_TESTS=false SEMANTICA_RUN_LIVE_TESTS=false SEMANTICA_RUN_LOCAL_SERVICE_TESTS=false
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1

R CMD build candidate 2>&1 | tee evidence/build.log
sha256sum SEMANTICA_0.2.1.tar.gz > evidence/archive-sha256.txt
cp SEMANTICA_0.2.1.tar.gz evidence/
R CMD INSTALL --library="$root/candidate-lib" SEMANTICA_0.2.1.tar.gz 2>&1 | tee evidence/install-candidate.log
R CMD INSTALL --library="$root/base-lib" "$root/baseline" 2>&1 | tee evidence/install-baseline.log
printf 'stage,status\n' > evidence/stages.csv
run_stage() {
  local stage="$1"
  shift
  if "$@" 2>&1 | tee "evidence/$stage.log"; then
    printf '%s,PASS\n' "$stage" >> evidence/stages.csv
  else
    printf '%s,FAIL\n' "$stage" >> evidence/stages.csv
    return 1
  fi
}
status=0
run_stage focused Rscript --vanilla "$script" focused || status=1
run_stage documentation bash -c 'cd "$1"; bash "$2" --strict' _ "$workspace" "$documentation" || status=1
if run_stage harness-preflight Rscript --vanilla "$parity" preflight; then
  run_stage baseline Rscript --vanilla "$parity" baseline || status=1
  run_stage candidate Rscript --vanilla "$parity" candidate || status=1
  if [[ -f evidence/parity-projection-baseline.rds.sha256 && -f evidence/parity-projection-candidate.rds.sha256 ]]; then
    run_stage compare Rscript --vanilla "$parity" compare || status=1
  else
    printf 'compare,NOT_RUN\n' >> evidence/stages.csv
  fi
  if [[ -f evidence/parity-projection-candidate.rds.sha256 ]]; then
    run_stage render Rscript --vanilla "$parity" render || status=1
  else
    printf 'render,NOT_RUN\n' >> evidence/stages.csv
  fi
else
  printf 'baseline,NOT_RUN\ncandidate,NOT_RUN\ncompare,NOT_RUN\nrender,NOT_RUN\n' >> evidence/stages.csv
  status=1
fi
exit "$status"
