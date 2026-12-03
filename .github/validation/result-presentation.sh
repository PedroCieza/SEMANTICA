#!/usr/bin/env bash
set -euo pipefail

candidate=1e6bf1456e5263febdad7ab4bc2517f8c0188759
baseline=c3442b8b4eef61105671ac507af5a34d7f0eb709
test "$(git rev-parse "$candidate^{tree}")" = 5cda5faaf6fe802b4607c42ceb65f4b9f2383da2
git diff --exit-code "$candidate" HEAD -- . ':(exclude).github'
root="$RUNNER_TEMP/result-presentation"
mkdir -p "$root"/{baseline/tests/testthat,candidate,candidate-lib,evidence}
git show "$baseline:tests/testthat/helper-next-version-fixtures.R" > "$root/baseline/tests/testthat/helper-next-version-fixtures.R"
git archive "$candidate" | tar -x -C "$root/candidate"
script="$PWD/.github/validation/result-presentation.R"
parity="$PWD/.github/validation/residual-parity.R"
cd "$root"
curl --fail --silent --show-error --location --max-time 90 \
  --header "Authorization: Bearer $VALIDATION_ARTIFACT_TOKEN" \
  --output saved.zip https://api.github.com/repos/PedroCieza/SEMANTICA/actions/artifacts/15688069215/zip
unset VALIDATION_ARTIFACT_TOKEN
printf '%s  saved.zip\n' ab1306e957c49f903e4bea91c97d68f39cf7f5c7fbade03385cd7d47f5b28a2a | sha256sum --check
unzip -q saved.zip 'result-presentation/evidence/SEMANTICA_0.2.1.tar.gz' 'result-presentation/evidence/*-candidate.rds' 'result-presentation/evidence/*-candidate.rds.sha256'
input="$root/result-presentation/evidence"
saved_archive="$input/SEMANTICA_0.2.1.tar.gz"
printf '%s  %s\n' d5a1641b870068ef6977c1a264f4d1857062be43599e357e055ac0fb0dd1df76 "$saved_archive" | sha256sum --check > evidence/verified-source-artifact.txt
R CMD build candidate 2>&1 | tee evidence/build.log
archive="SEMANTICA_0.2.1.tar.gz"
cp "$archive" evidence/
sha256sum "$archive" > evidence/archive-sha256.txt
R CMD INSTALL --library="$root/candidate-lib" "$archive" 2>&1 | tee evidence/install-candidate.log
export SEMANTICA_EVIDENCE_INPUT="$input"
export SEMANTICA_LIVE_TESTS=false SEMANTICA_RUN_LIVE_TESTS=false SEMANTICA_RUN_LOCAL_SERVICE_TESTS=false
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
status=0
printf 'stage,status\n' > evidence/stages.csv
run_stage() {
  local stage="$1"
  shift
  if "$@" 2>&1 | tee "evidence/$stage.log"; then
    printf '%s,PASS\n' "$stage" >> evidence/stages.csv
  else
    printf '%s,FAIL\n' "$stage" >> evidence/stages.csv
    status=1
  fi
}
case "${1:-}" in
  --remaining) run_stage remaining env SEMANTICA_RENDER_CHECK=remaining Rscript --vanilla "$parity" render ;;
  --focused) run_stage focused Rscript --vanilla "$script" focused ;;
  "")
    run_stage focused Rscript --vanilla "$script" focused
    for kind in default long reports paths; do
      run_stage "$kind" env "SEMANTICA_RENDER_CHECK=$kind" Rscript --vanilla "$parity" render
    done
    ;;
  *) printf 'Unknown validation mode: %s\n' "$1" >&2; exit 2 ;;
esac
exit "$status"
