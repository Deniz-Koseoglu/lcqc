### The demo database and the example files

LCQC comes with example data to try the whole Database tab without touching your own database: a **demo database**
and **example files** that belong to it. Everything is synthetic, made by LCQC: no real columns, lots or customers.

#### What the demo database holds

* Product **DEMO-C18-150** (C18, 150 x 4.6 mm, 5 µm) of the product line *Demo C18* (serial numbers DC18-####).
* Test method **NIST SRM 870 column performance test**, made from the test-mix preset. Version 1 has the parameters of
  the mix as information specifications without limits. Version 2, the approved one, has release limits on four of
  them, as if set from measured data: k of ethylbenzene 2.85-3.25, methylene selectivity α 1.470-1.540, plates N of
  ethylbenzene ≥ 9000 and asymmetry As of amitriptyline ≤ 1.80.
* The four **Tanaka** methods (characterisation: information parameters only, never a verdict).
* An approved certificate template (company "LCQC demo columns"), made the default, and **you** as signatory, so you can
  approve the certificates yourself.
* Lots **DEMO-1**, **DEMO-2** and **DEMO-3**, 8 columns each tested as batches in July, September and November 2026
  (DEMO-3 also holds DC18-0025, untested: the column of the replicate example).
  DC18-0013 failed on plates. The passed columns have certificates, except two of DEMO-3, which wait on the
  **Approvals** page. Five columns of DEMO-1 are shipped (order SO-DEMO-1001).
* Lot DEMO-3 **drifts**: its retention is higher. On the saved control chart of k (ethylbenzene), whose limits are
  frozen on DEMO-1 and DEMO-2, its points are out of control although they are still within specification.
* The Tanaka runs of DC18-0004, DC18-0012 and DC18-0020 (one column of each lot).
* Lot **DEMO-A**: 10 columns, DC18-0101 to DC18-0110, registered and not tested yet. The example files test them.

#### The example files

ANDI files (.cdf), the vendor-neutral format of chromatography data systems. Each names its column in the Sample ID.

* **srm870-lot-A**: SRM 870 on the 10 columns of lot DEMO-A, one file per column. DC18-0107 tails on amitriptyline
  (As above 1.80) and fails; the other nine pass.
* **srm870-replicates**: five injections of DC18-0025 (lot DEMO-3), for the mean and %RSD of a replicate group.
* **tanaka**: the four Tanaka runs of DC18-0004, DC18-0012 and DC18-0020.

In tab 1, *Load Example Data* (data source *Instrument File*) also offers SRM 870 and Tanaka files.

#### Walkthrough

1. **Open the demo database.** On the Database tab without a database: *Open the demo database...* (with a database
   open: *Settings* > *Disconnect* first; your database is not changed). The folder is *Documents\LCQC demo* unless
   you choose another, new or empty one; *Build and open* takes about a minute. When a demo database is already there:
   *Open it*, or *Build again* to start afresh (only the demo's own files are replaced).
2. **Test the new lot.** *Lots* > DEMO-A > *Test columns of this lot...*. In the first step keep the example set *SRM 870 test
   mix: a new lot of 10 columns (lot DEMO-A)* and choose *Use the example files*: LCQC copies its 10 files to a folder of
   yours and chooses the lot; the method version (SRM 870 v2) comes from the product. *Next*: every file has found its
   column by the Sample ID. *Next* again, check the run settings, then *Run*.
3. **Review.** Nine columns pass; DC18-0107 fails on the asymmetry of amitriptyline. Open a row for its chromatogram,
   values and flags. The *Batch report* is the PDF of the batch.
4. **Save and request certificates.** The batch is saved and a certificate is requested for each passed column.
5. **Approve.** On the *Approvals* page select the requests and *Approve*: you are the signatory. The column card then
   shows the certificate; *Trace* > *Verify a certificate PDF* checks a certificate PDF against the database.
6. **Trends.** *Trends* > DEMO-C18-150. The chart of k (ethylbenzene) shows lot DEMO-3 out of control and DEMO-A back
   at the centre. The chart of As (amitriptyline) shows DC18-0107 out of specification. *Propose specification
   limits...* proposes limits from the data (for example for an information parameter).
7. **Export for LIMS.** *Export for LIMS...* on the Batches, Lots or Analyses page writes CSV, JSON or ANDI files.
8. **Test-mix profile.** Search for DC18-0020 and open its column card: *Test-mix profile* shows its Tanaka parameters
   and the radar. Compare it with DC18-0004 of the first lot.
9. **A replicate group.** *Batches* > *New batch...*: choose the example set *SRM 870 test mix: 5 injections of one
   column* and *Use the example files* (lot DEMO-3 is chosen). Its five files of DC18-0025 form one replicate group,
   judged on the mean of the injections. Saved, select the five analyses on the Analyses page: *Replicate statistics*
   shows the mean and %RSD of each value.

To go back to your own database: *Settings* > *Change...* and choose it (or *Disconnect*, then open it on the setup
card). The demo database stays in its folder: delete the folder when you no longer need it.

#### In R

```r
lcqc_examples()                                             # the example sets
lcqc_example_path("srm870-replicates", copy_to = tempdir())  # a copy to run as a batch
d <- lcqc_db_demo(file.path(tempdir(), "LCQC demo"))         # the demo database
```
