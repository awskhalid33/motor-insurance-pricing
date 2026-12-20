#!/usr/bin/env bash
# Validate committed publications in a separate checkout without a targets store.
set -euo pipefail
mode=${1:-reports}
case "$mode" in
  reports|tests) ;;
  *) echo "Usage: bash scripts/check_clean_clone.sh [reports|tests]" >&2; exit 2 ;;
esac
root=$(git rev-parse --show-toplevel)
rev=$(git -C "$root" rev-parse HEAD)
work=$(mktemp -d "${TMPDIR:-/tmp}/motor-review.XXXXXXXX")
trap 'rm -rf -- "$work"' EXIT
git clone --quiet --no-local -- "$root" "$work/review"
cd "$work/review"
test "$(git rev-parse HEAD)" = "$rev"
printf 'Checking commit %s\n' "$rev"
if git ls-files -- data/raw data/processed _targets | grep .; then
  echo "Local inputs or cache tracked by Git." >&2
  exit 1
fi
for path in data/raw data/processed _targets; do test ! -e "$path"; done
Rscript --vanilla - <<'RS'
links <- readLines("README.md",encoding="UTF-8")
refs <- unlist(regmatches(links,gregexpr("\\]\\([^)]+\\)",links)))
paths <- sub(".$","",substring(refs,3L))
paths <- paths[!grepl("^(https?://|#|mailto:)",paths)]
missing <- paths[!file.exists(paths)]
if (length(missing)) stop("Missing paths: ",paste(missing,collapse=", "))
stopifnot(length(paths)>0, file.info("quote/index.html")$size>0)
cat(length(paths),"relative README links resolved.\n")
RS
for report in pricing_committee pricing_review; do
  mv "reports/$report.html" "$work/$report.html"
done
Rscript --vanilla scripts/render_publications.R
for report in pricing_committee pricing_review; do
  cmp "$work/$report.html" "reports/$report.html"
  echo "$report.html reproduced byte for byte."
done
git diff --exit-code --stat
if [[ "$mode" == tests ]]; then
  Rscript -e 'renv::restore(prompt=FALSE)'
  Rscript scripts/run_tests.R
  Rscript -e 'renv::status()'
  git diff --exit-code --stat
fi
echo "Clean-clone check passed ($mode). No pipeline rebuild or final test scoring."
