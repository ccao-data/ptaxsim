# QC

Quality control documents for new releases of the PTAXSIM database.

## `qc_db.qmd`

Compares a new release of the database against the previous one. It checks:

1. The newest year of data in the new DB against the prior year, looking for
   large shifts, missing/new keys, and broken relationships between tables
2. All prior years of data in the new DB against the same years in the
   previous DB release, to ensure that nothing unexpectedly changed

### Running

Download and decompress both database versions (corresponding to the
`old_version` and `new_version` params) into the root of the repository:

```bash
base=https://ccao-data-public-us-east-1.s3.amazonaws.com/ptaxsim
for v in 2024.0.0 2025.0.0; do
  curl -O $base/ptaxsim-$v.db.bz2
  bzip2 -d ptaxsim-$v.db.bz2
done
```

Then render the document from the root of the repository, optionally passing
the database versions as parameters:

```bash
quarto render qc/qc_db.qmd \
  -P old_version:2024.0.0 \
  -P new_version:2025.0.0
```

Rendering takes ~3-5 minutes, mostly due to the PIN-level comparisons. Use
`quarto preview` instead of `quarto render` if you want to make edits and see
the doc change in real time.

### Caching

Chunk results are cached in `qc/qc_db_cache/`, so subsequent renders only
re-run chunks whose code changed. The cache is automatically invalidated when
the parameters, the DB files, the setup chunk, or the package code in `R/`
change. To force a full re-run, pass `--cache-refresh` to `quarto render`.

### Output

Rendering produces the self-contained `qc/qc_db.html` doc, along with artifacts
in `qc/qc_db_cache/` and `qc/qc_db_files/`.
