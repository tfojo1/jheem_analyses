# Data managers: where they are built

## Where the managers are built

**The census, HIV surveillance and syphilis managers are built and promoted in
[CIPHER-Epi/jheem-data](https://github.com/CIPHER-Epi/jheem-data), not here** (the census and HIV
since 2026-12-22, syphilis since 2026-12-23). How to upload sections, build and promote:
[its README](https://github.com/CIPHER-Epi/jheem-data#readme).

Here, the Build and Promote workflows and the scheduled jheem2 check are turned off, and the
upload scripts stop with the command to run in a jheem-data checkout. The section scripts in
`data_processing/` stay until the analysis code moves; edit them in jheem-data.

**Loads work as before.** `load.data.manager.from.cache()` follows each manager's promoted release
in jheem-data (`commoncode/data_manager_sources.json`). Releases made here before the move stay here
and still load by tag; that file lists them under `legacy_releases`.

**The shared copy of the HIV manager for the syphilis section scripts** comes from jheem-data:

```bash
gh release download hiv-surveillance-manager-latest --repo CIPHER-Epi/jheem-data \
  --pattern surveillance.manager.rdata --dir Q:/data_managers --clobber
```

## Copies of OneDrive Managers

Managers published through the OneDrive cache (Ryan White, Medicaid) are replaced
in place by each update. The **Snapshot OneDrive Managers** workflow keeps a copy of each
version: whenever `commoncode/data_manager_cache_metadata.Rdata` changes on master, it
downloads each manager the metadata names, checks it is the version the metadata describes,
and publishes it as an immutable release named after the file and its last-modified date,
e.g. `census-manager-onedrive-v2026.10.26`. Versions already kept are skipped. Nothing
changes in how managers are published or loaded.

Census was published this way until 2026-11-04; it is now published by promotion
([above](#where-the-managers-are-built)). Its kept OneDrive versions still load by tag:

```r
CENSUS.MANAGER <- load.data.manager.from.cache(
  "census.manager.rdata", release.tag = "census-manager-onedrive-v2026.10.26")
```

The workflow can also be run by hand (**Actions > Snapshot OneDrive Managers**), and the
script directly: `Rscript scripts/snapshot_onedrive_managers.R [--dry-run] [file ...]`.
