# LCQC example data

Synthetic chromatograms to try LCQC with: no customer data. They are ANDI/AIA netCDF files (`.cdf`, the
vendor-neutral format every chromatography data system exports), made by `data-raw/examples.R` with the internal
generator of `R/examples.R` (exponentially modified gaussian peaks with realistic retention, plate numbers and
tailing, baseline noise and a slight drift, sampled at 5 Hz). Every file names its column in the **Sample ID**, so a
batch finds the serial numbers by itself, and carries its injection time.

They belong to the **demo database** (`lcqc_db_demo()`, or *Database > Open the demo database...* in the app): its
lots and columns are the ones named here.

| Set | Files | What it shows |
|---|---|---|
| `srm870-lot-A` | `DC18-0101.cdf` ... `DC18-0110.cdf` | NIST SRM 870 on the 10 columns of the new lot DEMO-A, one file per column. DC18-0107 fails on the tailing of amitriptyline (As above 1.80); the other nine pass. With the demo database: *Database > Lots > DEMO-A > Test columns of this lot...* |
| `srm870-replicates` | `DC18-0025-inj1.cdf` ... `-inj5.cdf` | Five injections of column DC18-0025 (lot DEMO-3): the mean and %RSD of every parameter of a replicate group. |
| `tanaka` | `DC18-0004-tanaka-run1.cdf` ... | The four Tanaka runs (hydrophobicity and shape selectivity; hydrogen bonding; ion exchange at pH 7.6 and 2.7) of columns DC18-0004, DC18-0012 and DC18-0020, one per lot DEMO-1, DEMO-2 and DEMO-3. The demo database holds these analyses: open a column card, *Test-mix profile*. |

The SRM 870 runs: methanol/phosphate buffer pH 7.0 (80:20), 1 mL/min, UV 254 nm, a 150 x 4.6 mm, 5 um C18 column,
uracil as the void marker (t0 = 1.42 min), then toluene, ethylbenzene, quinizarin and amitriptyline.

In R:

```r
lcqc_examples()                                  # the sets, with what they show
f <- lcqc_example_path("srm870-lot-A")           # the installed folder
x <- read_chrom(list.files(f, full.names = TRUE)[1])
lcqc_example_path("srm870-lot-A", copy_to = tempdir())   # a copy you can write to
d <- lcqc_db_demo(file.path(tempdir(), "LCQC demo"))     # the demo database (under a minute)
```

To change the data, edit `.lcqc_ex_design()` in `R/examples.R` and run `Rscript data-raw/examples.R` from the package
root, then the tests `tests/testthat/test-examples.R`.
