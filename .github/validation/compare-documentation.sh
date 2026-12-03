#!/usr/bin/env bash
set -euo pipefail

base=c3442b8b4eef61105671ac507af5a34d7f0eb709
candidate=27c56b92851a9ac0eb389ae80d9bad0626ba8f8c
root="$RUNNER_TEMP/presentation-documentation"
mkdir -p "$root/receipts"
printf 'baseline=%s\ncandidate=%s\ncommand=Rscript --vanilla -e devtools::document()\n' \
  "$base" "$candidate" > "$root/receipts/identity.txt"
Rscript --vanilla -e 'sessionInfo(); for (p in c("devtools", "roxygen2", "pkgload")) print(packageVersion(p))' \
  > "$root/receipts/tools.txt"
for pair in "baseline:$base" "candidate:$candidate"; do
  name=${pair%%:*}
  commit=${pair#*:}
  git worktree add --detach "$root/$name" "$commit"
  (
    cd "$root/$name"
    Rscript --vanilla -e 'devtools::document()' > "$root/receipts/$name.log" 2>&1
    git diff -- DESCRIPTION NAMESPACE man/ > "$root/receipts/$name.patch"
    git diff --name-status -- DESCRIPTION NAMESPACE man/ > "$root/receipts/$name-paths.txt"
    git ls-files --others --exclude-standard -- man/ >> "$root/receipts/$name-paths.txt"
  )
done

if [[ "${1:-}" == "--strict" ]]; then
  test ! -s "$root/receipts/candidate.patch"
  (
    cd "$root/candidate"
    Rscript --vanilla -e 'devtools::document()' > "$root/receipts/candidate-second.log" 2>&1
    git diff --exit-code -- DESCRIPTION NAMESPACE man/
    git ls-files --others --exclude-standard -- man/ > "$root/receipts/candidate-second-untracked.txt"
  )
fi
