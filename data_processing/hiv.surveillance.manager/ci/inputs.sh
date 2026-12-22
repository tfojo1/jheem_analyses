#!/usr/bin/env bash
# HIV build inputs beyond the sections and the baseline: county-to-county movement from
# the raw data, the Full Census Manager from CIPHER-Epi/jheem-data (where the census is
# built and promoted; the promoted one by default), and the promoted syphilis manager for
# the consumer check. A step of the shared manager build
# (.github/workflows/manager-build.yml), run from the repository root.
set -euo pipefail
source scripts/ci/manager_build.sh
[[ "$RAW_RELEASE" =~ ^data-raw-[a-zA-Z0-9._-]+$ ]]
[[ "$CENSUS_RELEASE" =~ ^full-census-manager-[a-zA-Z0-9._-]+$ ]]
CENSUS_REPO=CIPHER-Epi/jheem-data

# Each alias is resolved once, to the dated release it names, and that dated release is what
# is downloaded and recorded: a promotion during the build can't give the recorded tag and the
# downloaded bytes different dates.
RAW_EXACT=$(dated_release "$RAW_RELEASE" "Points to")
CENSUS_EXACT=$(REPO=$CENSUS_REPO; dated_release "$CENSUS_RELEASE" "Promoted from")
# The syphilis manager's source registry is used by the adult-population import.
SYPHILIS=$(dated_release syphilis-manager-latest "Promoted from")
[[ "$RAW_EXACT" =~ ^data-raw-v[0-9][0-9.]*$ ]] || { echo "$RAW_RELEASE names no dated raw data release"; exit 1; }
[[ "$CENSUS_EXACT" =~ ^full-census-manager-v[0-9][0-9.]*$ ]] || { echo "$CENSUS_RELEASE names no dated full census release"; exit 1; }
[[ "$SYPHILIS" =~ ^syphilis-manager-v[0-9][0-9.]*$ ]] || { echo "syphilis-manager-latest names no dated release"; exit 1; }

download_verified "$RAW_EXACT" data-raw-movement.tar.gz _ci_inputs/raw
tar -xzf _ci_inputs/raw/data-raw-movement.tar.gz -C _ci_inputs/raw \
  --no-same-owner --no-same-permissions \
  data_raw/movement/county.to.county
# The full file, under the name the merge reads (ci/merge.sh).
(REPO=$CENSUS_REPO; download_verified "$CENSUS_EXACT" full.census.manager.rdata _ci_inputs/census)
mv _ci_inputs/census/full.census.manager.rdata _ci_inputs/census/census.manager.rdata
download_verified "$SYPHILIS" syphilis.manager.rdata _ci_inputs/consumer

record_input raw_data_release "$RAW_RELEASE"
record_input raw_data_exact "$RAW_EXACT"
record_input census_repository "$CENSUS_REPO"
record_input census_release "$CENSUS_RELEASE"
record_input census_exact "$CENSUS_EXACT"
record_input syphilis_consumer_release "$SYPHILIS"
record_digests _ci_inputs/raw/data-raw-movement.tar.gz _ci_inputs/census/census.manager.rdata \
  _ci_inputs/consumer/syphilis.manager.rdata

digest12() { sha256sum "$1" | cut -c1-12; }
build_info_row "Raw data" "\`$RAW_RELEASE\`" \
  "\`${RAW_EXACT:-unknown}\`, movement \`$(digest12 _ci_inputs/raw/data-raw-movement.tar.gz)\`"
build_info_row "Census" "\`$CENSUS_RELEASE\` ($CENSUS_REPO)" \
  "\`${CENSUS_EXACT:-unknown}\`, \`$(digest12 _ci_inputs/census/census.manager.rdata)\`"
build_info_row "Consumer check syphilis" '`syphilis-manager-latest`' "\`$SYPHILIS\`"
