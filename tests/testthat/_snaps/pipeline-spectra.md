# spectra() prints its banner, with the sorting line only when it sorts, and scans under ids when they repeat

    Code
      invisible(spectra(test_data, verbose = TRUE))
    Output
      ── horizons pipeline ──────────────────────────────────────────────
      ├─ Loading spectra...
      │  └─ 3 samples × 3 predictors
      │
    Code
      invisible(spectra(test_data[, c("Sample_ID", "2000", "4000", "3000")], verbose = TRUE))
    Output
      ── horizons pipeline ──────────────────────────────────────────────
      ├─ Loading spectra...
      │  ├─ 3 samples × 3 predictors
      │  └─ Sorting: wavenumber columns put in decreasing order
      │
    Code
      invisible(spectra(scans, verbose = TRUE))
    Output
      ── horizons pipeline ──────────────────────────────────────────────
      ├─ Loading spectra...
      │  ├─ 5 scans under 2 sample ids × 2 predictors
      │  └─ 1 scan with no sample id (`NA`)
      │

# spectra() aborts with every file's failure when none can be read, naming the blocks a file holds

    Code
      spectra(files)
    Condition
      Error in `spectra()`:
      ! None of the 2 OPUS files in `source` could be read.
      x File read failed: corrupt header (a.0)
      x Block extraction failed: The file holds no absorbance block ("ab" or "ab_no_atm_comp"). Its blocks: "sc_sample". (b.0)
      i The failures are on this condition as results: `rlang::last_error()$results`.

# spectra() refuses wavelength columns of numbers carrying a class, naming them and the class

    Code
      spectra(src, id_col = "sample_id")
    Condition
      Error in `spectra()`:
      ! Wavelength columns must hold plain numbers, not numbers carrying a class.
      x Carrying a class: wn_2000 (measurement) and wn_1990 (measurement).
      i Convert them to plain numbers first, as `as.numeric()` does for most classes, and check the values they give.

# a CSV file whose columns cannot be read fails as a file, each cause keeping its remedy

    Code
      spectra(noid, verbose = FALSE)
    Condition
      Error in `spectra()`:
      ! The CSV file in `source` could not be read.
      x Column check failed: Could not identify sample ID column. Checked aliases: "sample_id", "Sample_ID", "SampleID", "sampleid", "id", "ID", "Id", "sample", "Sample", "filename", "Filename", "name", and "Name". Available columns: "label" and "4000". Specify it with `id_col`. (<dir>/noid.csv)
      i The failures are on this condition as results: `rlang::last_error()$results`.

