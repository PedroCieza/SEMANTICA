#!/usr/bin/env bash
set -euo pipefail

candidate=18bd415678200543e3edfbd1c57a420b3932f66a
baseline=c3442b8b4eef61105671ac507af5a34d7f0eb709
test "$(git rev-parse HEAD^)" = "$candidate"
test "$(git rev-parse "$candidate^{tree}")" = 33bbfa26c9798788dc139c9c5afaca83e95af4ec
test "$(git rev-parse "$candidate^")" = "$baseline"
root="$RUNNER_TEMP/result-presentation"
mkdir -p "$root"/{baseline,candidate,base-lib,candidate-lib,evidence}
git archive "$baseline" | tar -x -C "$root/baseline"
git archive "$candidate" | tar -x -C "$root/candidate"
script="$PWD/.github/validation/result-presentation.R"
git log -3 --format='%H %T %P' > "$root/evidence/source-identities.txt"
cd "$root"
export SEMANTICA_LIVE_TESTS=false SEMANTICA_RUN_LIVE_TESTS=false SEMANTICA_RUN_LOCAL_SERVICE_TESTS=false
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1

R CMD build candidate 2>&1 | tee evidence/build.log
sha256sum SEMANTICA_0.2.1.tar.gz > evidence/archive-sha256.txt
cp SEMANTICA_0.2.1.tar.gz evidence/
R CMD INSTALL --library="$root/candidate-lib" SEMANTICA_0.2.1.tar.gz 2>&1 | tee evidence/install-candidate.log
R CMD INSTALL --library="$root/base-lib" "$root/baseline" 2>&1 | tee evidence/install-baseline.log
status=0
run_stage() {
  local stage="$1"
  if Rscript --vanilla "$script" "$stage" 2>&1 | tee "evidence/$stage.log"; then
    printf '%s,PASS\n' "$stage" >> evidence/stages.csv
  else
    printf '%s,FAIL\n' "$stage" >> evidence/stages.csv
    status=1
  fi
}
printf 'stage,status\n' > evidence/stages.csv
run_stage focused
run_stage baseline
if [[ -f baseline.rds ]]; then
  run_stage candidate
  if [[ -f plot-input.rds ]]; then
    run_stage presentation
  fi
fi
exit "$status"
