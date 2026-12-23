# LCQC peak editor (tab 4): move peak limits and baselines, delete and merge peaks — specification

## For you: what the peak editor gives you (one page)

**What you get.** Tab 4 gets an **Edit peaks** button next to *Manual Peak Filtering*. It opens a large window with
the chromatogram, the detected peaks filled and numbered, and the baselines drawn **as tab 5 will integrate them**
(with tab 5's current method, skim and critical width; the figure says which). Beside the figure a small table shows
every peak's retention time, area, area % and height, updated as you edit, with changed values highlighted against
the automatic result. In this window you can:
* **move a peak's start or end** by dragging its handle (a short upright bar on the trace). For a group of fused
  peaks, the group's start and end handles move the baseline under the whole group. Baseline ends always lie on the
  trace ("Baseline ends follow the trace; move them sideways");
* **move the drop line** between two fused peaks (the valley they share) sideways;
* **separate two fused peaks** (each gets its own baseline, valley to valley), or **join two neighbouring groups**
  (drag an end onto the next group, or use the menu): one common baseline;
* **merge** a peak with its left or right neighbour (the taller top always survives, whichever peak you clicked);
* **delete** a peak that is not a peak. A peak standing alone on the baseline becomes baseline. For a fused peak LCQC
  asks what you want and shows what happens to the neighbours: merge it, leave it as baseline (the neighbours'
  baselines change), or keep the baseline and leave the peak out of the results (this is *Exclude*);
* right-click a peak for the same commands; switch on **Show automatic integration** to see the original in grey;
* **undo, redo, reset** (back to the automatic detection, itself undoable), with your edits listed in words;
* press **Apply** (with a short reason) to use the edits, or **Cancel** to leave everything as it was.

LCQC never lets an edit break the analysis: a limit cannot enter the upper part of a peak, cannot run into the next
group unless you join them, and a peak keeps at least 5 data points. A limit dragged too far stops at the edge
("held at 6,31 min") and says why; an edit that is not allowed is refused with a message in your language. Merging
a peak that may be half of a split peak (a classic sign of a damaged column) gives a warning.

**What happens next.** After *Apply*, tabs 5-9 see the edited peaks exactly as if the detection had found them.
Fields that hold peak numbers (dead-time peak, reference peak, the report's peaks with their names and
concentrations, pairs) follow the renumbering; a field whose peak was deleted is emptied with a notice. LCQC offers
to recompute the integration and the later steps at once. Your edits are saved in the complete-analysis file (.lcqc)
and come back when it is opened. They are never saved in a method file: they belong to this one chromatogram. If you
run the detection again, LCQC offers to re-apply your edits for you to review, or to discard them.

**Honesty of the record.** An edited analysis is marked everywhere: the tab 4 badge "Edited by hand: 3 peaks", a
column in the peak table, "4*" on the plot, lines in the detection information, edited peaks marked in the tab 9 PDF
report with a short "Manual peak edits" block, and (from 1.4.0) the database record and a review flag that must be
acknowledged before a certificate can be requested. The flag also shows the **automatic verdict** (what the
unedited result would have given), so a reviewer sees when edits turned a fail into a pass. The headless engine
(`lcqc_process()`) replays the same edits, so a hand-edited analysis reproduces exactly.

**Not in this version** (possible later, 2.2): adding a peak the detection missed, splitting a peak in two, a
baseline that leaves the trace (drawn below a valley), and editing in tabs 5-8.

**Questions for you** (section 12; each has a default and nothing waits for the answers):
1. **Release.** Default: 1.4.0, together with Phase 3.
2. **Certificate.** Default: the certificate does not mention hand edits; the PDF analysis report does.
3. **Exclusions.** Default: an excluded peak raises an information flag only; it blocks only when it is large (at
   least the method's unassigned-peak limit) and no method window claims it.
4. **Reason.** Default: one short reason per *Apply*, required when a database is connected.
5. **Edits that turn a fail into a pass.** Default: shown in the flag; a second person only when "always a second
   person" is on.
6. **Re-detection.** Default: re-apply the edits and open the editor to review them before they count.

**Decisions of 2026-12-23 (they override the text below where it differs).**
* The user wants the **full version built right away and thoroughly checked**.
* **Q2:** hand edits are marked inside LCQC only; the tab 9 PDF report and the certificate never mention them (no marks,
  footnote, block or overlay figure).
* **Q9:** splitting a peak (E1) and adding a peak (E2) are in v1.
* Other questions: the defaults below.

---

Status: design for review, **revised 2026-12-23 after two critiques** (dispositions at the end). Nothing is built.
Target release: **LCQC 1.4.0** (Q1). Inputs: the user's request (2026-12-23: "move the detected baselines of peaks
and delete peaks that have been detected in Tab 4 (in rare cases where automatic detection is not perfect) …
similar to simdisR … careful implementation to not break anything"); a read-only study of the simdisR peak editor
(`R/app_peak_editor.R`, `inst/app/www/peak_editor.js`, its tests and git history; simdisR was only read); a map of
the LCQC data flow from tab 4 to tabs 5-9, the bundle, the digest, the database and the Phase 3 design
(`design/phase3_certificates_spec.md`, `design/phase3_engine_inventory.md`). R was not run for this document. Line
references are to the working tree of 2026-12-23 (T1, T4-T9 = `inst/shiny-app/server_modules/tab<n>_*_server.R`,
ST = `inst/shiny-app/utils/session_state.R`, AS = `R/analysis_summary.R`, MS = `R/method_spec.R`).

---

## Design decisions

### Choices made (with reasons)

| Question | Decision | Why |
|---|---|---|
| Where an edit is applied | A **pure package function** `lcqc_peak_edit(det, edits)` takes an unedited `chrom_detect()` result and an edit log and returns a valid `chrom_detect()` result of the same shape | Every later step reads only `sync$peak_detection$outputs` (tabs 5-9, bundle, digest, export, DB chip). Publishing an edited result through the same value needs no change in the `chrom_*` functions. The engine calls the same function, so the app and `lcqc_process()` agree (Phase 3, 3.3) |
| When tab 4 publishes | **Imperatively, at two moments only**: a new value of the detection eventReactive (T4:1119) publishes that (unedited) result; the editor's **Apply** publishes `lcqc_peak_edit(base, log)`. No reactive that recomputes the published result. A NULL set from outside (tabs 1-3) is never answered by publishing again | A reactive publisher would republish an old base when the log is reset (critique 1, blocker 1). Two explicit moments are easy to reason about and to test |
| One source for the applied edits | `results$Peak_Edits` **inside the published result** is the only source of the applied log, the map and the counts. The badge, the bundle, the flags and the DB columns derive from it | Copies in `sync` and in a reactiveVal can disagree (e.g. after an older LCQC re-saves the file) |
| How edits are kept | An **edit log** (one row per gesture), replayed from the unedited result; undo = an earlier log; compacted on Apply | The simdisR model (`R/app_peak_editor.R:930`): undo, reset, refusal and engine replay come free; the edited result is never stored as the only truth |
| How a peak is identified in the log | By its **apex retention time** (`rt_finmax` at full precision), not its number; plus the **kind of limit** (`start`, `end`, `drop`) | Numbers change when a peak is deleted or the detection reruns; an edit never moves an apex. The kind stops an edit from changing meaning on a new detection (critique 2, 11) |
| Baseline model | **Limits move along the trace; baseline ends lie on the trace.** No free-y baseline in v1 | The whole integration chain anchors baselines on the signal at the limits: `.grp_base()` for heights (`R/peakfind_helpers.R:1586`) and FastChrom in `dtprep()` (`R/dtprep.R:85-86`, `R/fastchrom_bline.R`). A free-y baseline touches every downstream step (E4) |
| What can be edited in v1 | Move a group's start or end; move a drop line; **separate** two fused peaks (valley to valley); **join** two neighbouring groups; **merge** a peak into a neighbour (taller survives); **delete** a peak (leave baseline). No add, no split | The user asked for moving baselines and deleting peaks; in a fused cluster "moving the baseline" means valley-to-valley or a common baseline, the two standard manual-integration fixes in CDS software (critique 2, 3). All of these only move limits or remove peaks; none invents an apex, inflection points or a type |
| Delete vs merge vs exclude | Three separate commands, named differently. *Delete* = "this is not a peak". *Merge* = "these are one peak". *Exclude* (Manual Peak Filtering) = keep the integration, leave the peak out of the results. Deleting a fused peak asks which of the three is meant | Deleting inside a cluster silently changes the neighbours' baselines (critique 2, 9); CDS users look for "merge" as a pair command (critique 2, 4) |
| Clamp or refuse | The **editor clamps** a dragged limit to the allowed range and says where it held; the **package refuses** anything invalid. Both use one bounds helper | simdisR's split (`.pe_clamp`). The log always holds valid values; the engine never guesses |
| Which values are recomputed | `group`, `ptype`, `lb_type`, `rb_type` (via `grp_pks()`), the peak numbers, `rt_*`, and `pk_ht`, `top_pa`, `sn_ratio` of **every peak in a changed group** (any member's start or end changed, or the member set changed), with the detection's own measuring code (factored out of `peakfind()`); `Peak_ID`, `Peak_IDsec`, `Peaks`, the plot, the information. Other groups are copied as they are | Same shape and same code as a detection; untouched groups keep their detection values bit-identical. Integration (tab 5) is recomputed downstream, and **can** change for untouched groups when the automatic critical width changes (4.5, 5.2) |
| Filters after an edit | The height/S/N/width/area filters and the target number of peaks are **not** applied again | The analyst's decision wins; re-filtering could silently undo it. Said in the information text |
| The editor UI | A **modal window** with its own plotly figure, a live peak table and a JS editor ported from simdisR (copied into LCQC, own namespace). Changes take effect on **Apply** | The tab 4 plot is a `ggplotly()` of a ggplot (T4:2034); its traces cannot be addressed reliably. A modal keeps the editing state apart and publishes once per round of edits |
| What the editor draws | The baselines, skim lines and areas of **tab 5's current integration settings** (method, skim, Dyson, critical width; the config defaults if tab 5 has not run), from `chrom_skim()` itself | What is seen is what tab 5 integrates (critiques 1, 7 and 2, 1) |
| Handles | All handles move **sideways only**, with LCQC's own pointer drag (no plotly shape editing) | The y of a limit is always the trace. simdisR needed its own drag for vertical lines (simdisR c13519d) |
| Method files | The edit log **never** enters `get_current_settings()` | It would change `lcqc_settings_hash()` and leak one chromatogram's edits into a reusable method |
| Marker in the database and Phase 3 | `method_match` stays **settings-only**. An edited analysis gets `analysis.n_peaks_edited`, the log's hash in the manifest, and a **blocking review flag `peak_edit`** whose detail includes the automatic verdict. Exclusions get a separate flag `peaks_excluded`, **non-blocking** unless large and unclaimed (Q3) | `method_match` answers "were the method's settings used"; a dedicated flag shows *what* was changed. Routine exclusions (solvent front, system peaks) must not cause flag fatigue (critiques 1, 10 and 2, 10) |
| PDF report | Edited peaks marked in the peak table ("4 M", footnote) and a short "Manual peak edits" block. Not switchable | QC records must be honest about manual integration, as CDS reports are (critique 2, 8) |
| Re-detection | Asks: re-apply the edits for review, discard them, or cancel. Re-applied rows open in the editor as unapplied changes | Edits are tied to a detection result; the analyst confirms what they mean on the new one |
| New dependencies | None | plotly and htmlwidgets are already used |

### Facts checked in the repository (working tree, 2026-12-23)

* `chrom_detect()` returns `list(results, plots)`; `results` holds `Chromatogram`, `Derivative_Noise`, `Peaks`,
  `Peak_Extents`, `Amplitude_Limit`, `Derivative_Limits`, `Zscore_Limits`, `information`, `call` and, in Target mode,
  `Target_Peaks` (`R/chrom_detect.R:765-769`). `chkdt()` (`R/helpers.R:200-207`) checks the names only for a list of
  length 9 (bare results) or 2 (`results`, `plots`); a longer bare list passes unchecked, as Target results already
  do. An extra element is therefore safe.
* The plot is built only when `plotset != "none"` (`R/chrom_detect.R:778-787`).
* `peakfind()` measures the final peaks with the closure `pk_meas()` (called at `R/peakfind.R:597`): height =
  unsmoothed baseline-corrected signal at the apex minus the group baseline `.grp_base()` of the smoothed signal;
  `top_pa` = area between the inflection points above it; values ≤ 0 become NA (:599-600); `sn_ratio = 2H/h` (:603)
  with h the scalar `snoise` of `noise_calc()` (:410) or, with a blank, per peak from `blank_noise()` with W½ from the
  inflection points or, when they are missing, the extent (:601-602, `whalf_t()` :415). **h is not stored in the
  result.**
* The detection's merge rule `minor()` (`R/peakfind.R:527-530`) requires the absorbed peak to be lower **and no
  wider** than the survivor; the take-over (:535-540) also requires the absorbed outer limit to lie lower than the
  shared one.
* The information's peak count line "a total of N peaks were detected" is at `R/peakfind.R:666`. Target candidates
  with too few points are recorded as "< 5 points" (:622). `Target_Peaks$summary` holds `npeaks` and `n_kept`
  (:654-656).
* `grp_pks()` (`R/peakfind_helpers.R:1532-1572`) rebuilds groups and boundary types from starts and ends alone.
* `dtprep()` indexes rows by peak number and groups by group number, computes baselines with FastChrom on
  `Signal_<bl>`, with the automatic critical width = the **smallest inflection-point width over all peaks**
  (`R/dtprep.R:85-86`); it is cached by `identical()` of its input. FastChrom treats `ends[i] == starts[i+1]` as fused
  (`R/fastchrom_bline.R:68`).
* Tab 5 integrates with `chrom_skim()` (`pdrop`, `tskim`, `exskim`, `gskim`; T5:52-56, :147-160), crit_w `"auto"`
  when the checkbox "Determine critical width automatically" is on, else the manual value (T5:329). The config key
  `integ.manual_crit = true` (`default_settings.json:130`) sets **that checkbox** (T5:74, `settings_server.R:299`), so
  the default is the automatic width. Tab 5 integrates all peaks and then hides the excluded ones, so excluding a
  peak never changes the others' areas (T5:175-195, :320-322).
* The digest takes every numeric or logical `Peak_Extents` column except `ind_*` (AS:489-500).
* Tab 1 (`reset_later_steps`, T1:1983-1990) and tabs 2-3 (`lcqc_clear_later_steps`, T2:23-38) set
  `sync$peak_detection$outputs <- NULL` directly; the T4 eventReactive keeps its old value. Today the only publisher is
  the observer at T4:1320-1324.
* `peak_detect_rst$register(peak_detection_outputs)` (T4:1332) saves the **eventReactive's** value under
  `peak_detect.outputs`; `peak_detect.state` (T4:1333) holds `excluded_peaks`, `unfiltered_ranges`, `last_detect_key`.
* Saving takes every registered key and **every field of every `sync` reactiveValues** (ST:179-186); restoring sets
  the registered keys, then assigns the saved `sync` fields directly, with `session$userData$lcqc_restoring = TRUE`
  (ST:386-403). Tabs 5-8 skip their clear observers while restoring (T5:273, T6:608, T7:381, T8:1718).
* Inputs are saved unless their id matches the exclusion pattern of `lcqc_input_saved()` (ST:114-120; `^lcqc_` is
  anchored at the start of the full id); the database live check reads the same rule (`utils/db_link.R:756-761`).
* Peak-number fields: `LCQC_PEAK_NUMBER_FIELDS` (MS:31-41). In the app: tab 8's dead-time and void-marker peak
  inputs (T8:236-250), the RRT reference `retf_ref` (T8:920-935), the pair and peak lists refilled on every new
  detection (T8:1717-1726); tab 9's `peak_indices`, `pnms`, `pconcs` matched by position (T9:1455-1466).
* The tab 4 peak table shows times to 2 decimals (T4:2370-2371).
* Phase 3 has "always a second person" (`cert_four_eyes`, off by default; Phase 3 Q2) and *Run all steps*
  (Phase 3 3.3), which re-runs tabs 2-8 through their apply observers.

---

## 1. Concepts and words

* **Limit**: a peak's start (`ind_starts`) or end (`ind_ends`), an index into `results$Chromatogram`.
* **Group**: peaks whose limits touch (`ends[i] == starts[i+1]`). One baseline runs under a group, on the trace.
* **Drop line**: the boundary two fused peaks share.
* **Kind of limit**: `start` (a group's first start), `end` (a group's last end), `drop` (a shared boundary, named by
  its left peak).
* **Handle**: what the user drags: `start:<g>`, `end:<g>`, `drop:<p>`.
* **Base**: the unedited `chrom_detect()` result. **Published**: what tabs 5-9 see: the base, or
  `lcqc_peak_edit(base, log)` after Apply.
* **Changed peak**: a published peak whose start or end differs from its base peak's, or that absorbed another; a
  **changed group** contains a changed peak or lost a member.

## 2. Scope

### 2.1 Version 1

| Gesture | Log row | Effect |
|---|---|---|
| Drag a group's start handle | `set`, `limit = "start"`, target = the group's first peak | The group's baseline starts at the new point |
| Drag a group's end handle | `set`, `limit = "end"`, target = the group's last peak | The group's baseline ends at the new point |
| Drag a drop line | `set`, `limit = "drop"`, target = the left peak | The area split changes; the group baseline does not |
| Drag an end handle onto or past the next group's start, or *Join with the next group* | `join`, `limit = "end"`, target = the left group's last peak | Both groups fuse at the lowest point of the smoothed signal between them (within the bounds); one baseline |
| *Separate baselines (valley to valley)* on a drop line | `separate`, `limit = "drop"`, target = the left peak | The left peak ends at the drop index `v`, the right one starts at `v + 1`: two groups, two baselines |
| *Merge with left / right neighbour* | `merge`, target = the **lower** of the pair, `how` = side of the survivor | The taller peak takes over the lower one's range; it keeps its own apex and inflection points |
| *Delete* on a peak with two `"B"` limits | `delete` | Its range becomes baseline |
| *Delete* on a fused peak | asks (5.3): `merge`, `delete` (neighbours' baselines change; the dialog shows their area change) or *Exclude* (no log row; Manual Peak Filtering) | |
| Undo / Redo / Reset | — (the working log changes) | 5.4 |

### 2.2 Later options (not in v1), with what each needs

* **E1 Split a peak** (add a drop line inside a peak): inflection points and apex of both parts from the second
  derivative, as `peakfind()` finds them, and a type for each. Medium.
* **E2 Add a peak**: E1's measurements plus simdisR's noise test (`.pe_noise`, 3 × block MAD). Medium-large, and the
  most consequential edit in a QC record.
* **E4 Free-y baseline** (an end below the trace): baseline anchors read by `.grp_base()`, `dtprep()`/FastChrom and
  the skims. Large; touches every downstream step.
* **E5 Remove one edit from the middle of the list** (replay without it). Small.
* **E6 Edit in tab 5** (move a skim, change a peak's integration type). Out of scope.
* **E7 Overlay figure** of automatic against edited limits in the PDF report, if it is deferred from PE3 (10).

(E3, join and separate, moved into v1.)

## 3. Data model

### 3.1 The edit log

`lcqc_peak_edits(x = NULL)` returns an empty log or normalises one (types, column order, unknown actions or kinds
refused):

| Column | Type | Meaning |
|---|---|---|
| `action` | chr | `"set"`, `"join"`, `"separate"`, `"merge"`, `"delete"` |
| `rt_apex` | num | `rt_finmax` of the target peak **at full precision** (never a displayed, rounded time) |
| `limit` | chr | `"start"`, `"end"` or `"drop"` for `set`; `"end"` for `join`; `"drop"` for `separate`; NA for `merge` and `delete` |
| `rt_to` | num | `set`: the new time of that limit; `join`, `separate`: the resolved meeting/valley time; NA otherwise |
| `how` | chr | `merge`: `"left"` or `"right"`, the side of the surviving neighbour; NA otherwise |
| `rt_from` | num | record only: the limit's time before the row (for the text) |
| `rt_apex_was` | num | record only: the apex time when the row was made, when a re-apply rewrote `rt_apex` (3.2); NA otherwise |
| `at` | chr | UTC time of the gesture, ISO 8601 (record only) |
| `by` | chr | Windows login (record only) |
| `reason` | chr | the reason given at Apply (5.4), the same for the rows of one Apply |

Rules:
* Rows apply in order. Times snap to the nearest row of `results$Chromatogram` (the editor sends times of data
  points, so replay finds the same index).
* Everything that decides the result is stored resolved (`how`, `rt_to` of `join`/`separate`), so a later change of a
  rule never changes an old file's result.
* Record-only columns (`rt_from`, `rt_apex_was`, `at`, `by`, `reason`) never influence the computation; a test
  changes them and checks `identical()` `$results` apart from `Peak_Edits$log`.
* The log is a data.frame of atomic columns: it serialises into `.lcqc`, JSON and the database without conversion.

**Compaction on Apply** (critique 2, 7). The full working history stays in the editor (undo); the log that is
applied is compacted: consecutive `set` rows on the same limit of the same peak keep only the last; a `set` row
whose `rt_to` equals the limit's position before it is dropped. The compacted log must give `identical()` `$results`
(asserted at Apply; if not, the uncompacted log is used and a warning is written to the R console, never to the
record). A compacted log with zero rows means **not edited**: the base is published.

### 3.2 Matching a row to a peak

`match = "exact"` (default; the app inside one detection, the restore check, the engine): the peak whose
`rt_finmax` lies within half the median sampling interval of `rt_apex`, and whose limit of the row's kind exists
(e.g. a `drop` row needs a right neighbour sharing the boundary). Otherwise refused.

`match = "extent"` (only when re-applying a log to a **new** detection, 5.7): the peak whose `[rt_starts, rt_ends]`
contains `rt_apex`; if two (a shared boundary), the one with the nearer apex. The row is **skipped** (reported, never
forced) when no peak contains it, when the limit kind differs in the new result (`end` row but the peak is now fused
on its right, `drop` row but it is no longer fused, …), or when its value lies outside the new bounds (never clamped
silently). When a row matches, its `rt_apex` is **rewritten** to the matched peak's `rt_finmax` (full precision) and
the old value kept in `rt_apex_was`; the returned log therefore replays with `"exact"` (critique 1, blocker 2; test:
re-apply, then replay the returned log with `"exact"` and get `identical()` `$results`).

### 3.3 Where things live

| Place | What | Notes |
|---|---|---|
| `results$Peak_Edits` of the published result | `list(log, map, info, noise_h_source)` (4.5) | **the only source** of the applied edits; travels with the result into the file and to every reader |
| T4 `current_base` reactiveVal | the base the published result was made from | set by a new detection or a restore; set to NULL when `sync$peak_detection$outputs` goes NULL from outside |
| T4 `pending_edits` reactiveVal | a log set aside (5.7) | registered in `peak_detect.state` as `pending_edits`, **NULL when empty** |
| Editor module | working log, undo and redo stacks | not saved; on opening, history = every prefix of the applied log |
| `.lcqc` state keys | `peak_detect.outputs` = the **published** result (the getter changes, 3.4); new `peak_detect.unedited` = the base, **NULL unless the published result holds `Peak_Edits`** | 3.4 |
| Method file / `get_current_settings()` | **nothing** | a test asserts it |
| Results bundle | `bundle$peak_edits` (the log from `results$Peak_Edits`), `bundle$peaks_excluded` (count) | each **left out when empty** |
| Database (migration 0002) | `analysis.n_peaks_edited`, `analysis.n_peaks_excluded` (INTEGER; NULL = before 1.4.0, 0 = none); manifest v2 adds both and `peak_edits_sha256` | 6.2 |
| `session$userData$lcqc_pe_renumber` | the old → new peak numbers of the last Apply, with a sequence number | transient, never saved (userData is not in the snapshot); read by T8 and T9 (5.5) |
| `results$Noise_h` (new, PE0) | the scalar noise h of the detection (NA with a blank or when unknown) | in **every** new detection result; 4.5 step 4 |

No new `sync` field: every `sync` field is saved in every file (ST:179-186).

### 3.4 Files and restore

**Saving.** `peak_detect_rst$register()` (T4:1332) changes its getter from the eventReactive to the **published**
result (`isolate(sync$peak_detection$outputs)`), so `peak_detect.outputs` holds what tabs 5-9 used.
`peak_detect.unedited` = `current_base()` when the published result has `Peak_Edits`, else NULL. A test asserts both
(critique 1, 19).

**Older LCQC (1.3.0) opening an edited file.** It restores `peak_detect.outputs` into its eventReactive and
republishes it: the edited result, consistent with the restored integration and metrics. It ignores
`peak_detect.unedited`. If 1.3.0 saves the file again, the result keeps `Peak_Edits` and its `edit` column but loses
`peak_detect.unedited`; 1.4.0 then treats it as **edited, base not available** (below). 1.3.0 cannot write to a
0002 database (Phase 3 WP0).

**1.4.0 restore** (critique 1, 3 and 9):
1. The eventReactive's restore branch (T4:1120) returns the saved `peak_detect.outputs` (the published result), as
   today. The publish observer sees `lcqc_restoring()`: it sets `current_base(unedited %||% outputs)` when the saved
   outputs have no `Peak_Edits`, or `current_base(unedited)` (possibly NULL) when they do, and assigns the saved
   result to `sync` **unchanged**. ST assigns the same object; an `identical()` assignment invalidates nothing, so tabs
   5-9 keep their restored results.
2. After the restore has finished (stage 5), a **check** recomputes `lcqc_peak_edit(base, log, plot = FALSE)` once.
   If `$results` (without `Peak_Edits$log`'s record columns and without the plot) is not `identical()` to the saved
   one, a notice says "The manual edits give slightly different peaks in this LCQC version. Open the editor and press
   Apply to update the analysis." The saved result stays; the database **Save** is disabled with that reason until
   the user applies, re-detects or resets (the engine could not reproduce the record otherwise).
3. **Edited, base not available** (`Peak_Edits` present, `peak_detect.unedited` absent): the badge, flag and counts
   work from `results$Peak_Edits`; the editor opens read-only with the edits listed and offers only *Detect again*
   (5.7 dialog: re-apply for review or discard). The database Save is allowed: the record says edited.

**Files without edits** gain no key with a value: `peak_detect.unedited` and `pending_edits` are NULL, the bundle has
no `peak_edits` or `peaks_excluded` element, and the result has no `Peak_Edits` element. The one change to every
newly detected result is `results$Noise_h` (one number, PE0). Old files open byte-for-byte as before (nothing is
recomputed on opening without edits).

## 4. Package: `R/peak_edit.R`

### 4.1 Signatures

```
lcqc_peak_edit(det, edits, match = c("exact", "extent"), on_fail = c("error", "skip"), blank = "auto", plot = TRUE)
    # det: an unedited chrom_detect() result (list(results, plots) or its results); refused if it holds Peak_Edits
    # edits: an edit log (normalised by lcqc_peak_edits()); zero rows -> det returned unchanged (identical())
    # match: 3.2; on_fail: "error" stops at the first refused row (class lcqc_peak_edit_error);
    #        "skip" leaves it out and records why (re-application after a new detection, 5.7)
    # blank: "auto" = the blank in det$results$call when that is absent/NULL or a data.frame; a call whose blank is a
    #        symbol or another expression is refused ("Pass the blank explicitly"); or a data.frame, or NULL
    # plot: FALSE skips the plot (the editor previews without it); TRUE builds it only when det has a Chromatogram plot
    # -> the same structure; results$Peak_Edits = list(
    #      log  = <rows as applied; extent matching rewrites rt_apex, 3.2; + status, + resolved peak numbers>,
    #      map  = data.frame(old, new, fate = "kept" | "deleted" | "merged", into, area_share, ht_ratio, valley_ratio),
    #      info = <character lines>, noise_h_source = "stored" | "ratio" | "blank" | "none")

lcqc_peak_edits(x = NULL)                                # empty or normalised log (3.1)
lcqc_peak_edit_bounds(det, rt_apex, limit = c("start", "end", "drop"))
    # -> c(lo, hi): allowed retention-time range of that limit in the current result (4.3); the editor clamps with
    #    it, lcqc_peak_edit() validates with it (one rule, two users)
lcqc_peak_edit_text(log, lang = "en")                    # the log in words, one line per row
lcqc_peak_edit_summary(det)                              # counts from Peak_Edits$map against the base:
    # list(n_peaks = , moved = , merged = , deleted = , joined = , separated = ); n_peaks = 0 when not edited
lcqc_peak_renumber(x, old_to_new)                        # peak numbers through a map; NA for a peak that is gone
```

Internal helpers, factored out first (PE0) with the detection's output guarded bit-identical:
* `.pk_meas(sig, ht_sig, rtime, grp, bl, br, il, ir, apex)` from the closure in `peakfind()` (plus the ≤ 0 → NA rule
  at `R/peakfind.R:599-600`);
* `.detect_tables(data, peak_idres)` → `Peak_ID`, `Peak_IDsec`, `Peaks` (from `R/chrom_detect.R:746-764`);
* `.detect_plot(res, call)` → `plots$Chromatogram` (from `:774-781`); arguments missing from the call
  (`bline_method`, `sn_win`, `asprat`, `plot_corr`, `vars`) default from `formals(chrom_detect)`.

### 4.2 Validation and refusals

`lcqc_peak_edit()` checks the input once (`det` shape, no `Peak_Edits`, log columns and types, every time finite and
inside the Chromatogram's range) and then each row against the current state. A refusal is a condition of class
`c("lcqc_peak_edit_error", "lcqc_detect_error", "error", "condition")` with `key` (English template, also the i18n
key) and `args`, so the app translates it and formats the numbers. Keys:

| Key (English) | When |
|---|---|
| `No detected peak has its top at %s min.` | `rt_apex` matches no peak |
| `The peak at %s min has no %s here.` (start / end / boundary with the next peak) | the kind of limit does not exist for that peak |
| `The start of the peak at %s min must lie between %s and %s min.` (likewise end, boundary) | outside `lcqc_peak_edit_bounds()` |
| `A peak must keep at least 5 data points.` | safety net (covered by the bounds for changed peaks) |
| `The peak at %s min has no neighbour on the %s to merge with.` | `merge` without a shared boundary on that side |
| `The peak at %s min is not lower than its neighbour; merge from the other peak.` | `merge` row whose target is the taller one (only on replay; the editor always resolves the lower peak) |
| `There is no next group to join.` / `The groups cannot be joined here: %s.` | `join` at the last group, or no valid meeting point |
| `The last peak cannot be deleted.` | deleting or merging away the only peak |
| `These edits were made on another detection result. Run the detection again or discard the edits.` | `det` already has `Peak_Edits`, or the restored log fails its input checks |
| `Pass the blank explicitly.` | `blank = "auto"` and the call's blank is a symbol or expression |

### 4.3 Moving a limit: the bounds

Indices of the current result; `n` = rows of `Chromatogram`; `linf`, `rinf` may be NA (then only the apex rule
applies). For peak `P` with apex `a`:

| Limit | Lowest allowed index | Highest allowed index |
|---|---|---|
| `start` of `P` (first in its group) | previous group's end + 1 (or 1) | min(`linf_P` − 1, `a_P` − 2) |
| `end` of `P` (last in its group) | max(`rinf_P` + 1, `a_P` + 2) | next group's start − 1 (or `n`) |
| `drop` between `P` and `Q` | max(`rinf_P` + 1, `a_P` + 2) | min(`linf_Q` − 1, `a_Q` − 2) |
| `join` meeting point between `P` (end) and `Q` (next group's start) | max(`rinf_P` + 1, `a_P` + 2) | min(`linf_Q` − 1, `a_Q` − 2) |
| `separate` at drop `v` | needs `v + 1` ≤ min(`linf_Q` − 1, `a_Q` − 2) | |

Then, always: `lo = min(lo, cur)`, `hi = max(hi, cur)` with `cur` the limit's current index (critique 1, 4), so a
detection whose own peak violates the inflection rule never leaves a handle that cannot move or a `lo > hi`; the
editor may move the limit toward the allowed side only. Each peak keeps at least 5 points (`end − start ≥ 4`) after
the move. `ind_lups`, `ind_rups`, `ind_sigmax`, `ind_dermax` (plotting and diagnostics only) that fall outside the new
limits become NA instead of refusing the edit.

### 4.4 Delete, merge, join, separate

* **`delete`**: the row is removed; its range becomes baseline. When it shared a limit with a neighbour, the group
  splits there and the neighbour's old valley becomes its outer `"B"` limit, on the flank. The app never does this
  silently for a fused peak (5.3).
* **`merge`**: the target (the lower peak, by the smoothed signal at `ind_finmax`) is absorbed by its neighbour on the
  side `how`; the survivor takes the target's outer limit and that limit's type and keeps its own apex and inflection
  points. **Deliberately looser than the detection's `minor()`** (`R/peakfind.R:527-530`, :535-540): no width
  condition and no condition on which outer limit is lower, because the analyst decides and the flag records it; the
  only rule is that the taller top survives. `map` records for the absorbed peak `ht_ratio` (its height above the
  group baseline / the survivor's) and `valley_ratio` (the valley's height above that baseline / the survivor's
  height). **Possible split peak**: `ht_ratio ≥ 0.10` or `valley_ratio ≥ 0.50` (constants in the code, documented):
  the editor warns before committing and the flag text says it (critique 2, 5).
* **`join`**: the left group's end and the right group's start both move to the meeting point `m` (the lowest point
  of the smoothed signal within the join bounds of 4.3, resolved when the row is made and stored in `rt_to`). The two
  peaks fuse at `m`; both groups become one.
* **`separate`**: at the drop index `v`, the left peak keeps `ends = v`, the right one gets `starts = v + 1`; each
  limit becomes `"B"` and each peak gets its own baseline (valley to valley).
* Deleting or merging away the last remaining peak is refused. A `Compound` name leaves with its row (merge: the
  survivor keeps its own).
* The `edit` column (4.5 step 6) and `map` record every action.

### 4.5 Recomputation after the rows are applied

In this order, on the working `Peak_Extents` (indices only until the end):
1. `grp_pks(ind_starts, ind_ends, reclass = ptype/lb_type/rb_type)` → `group` and types. A merge survivor first takes
   the absorbed outer limit's type; `separate` sets both new outer limits to `"B"`; `grp_pks()` then promotes and
   demotes exactly as after detection.
2. Peak numbers = row positions 1..n; `map` records base → published number, `fate`, `into`.
3. **Changed groups** (1, definitions): every member's `pk_ht`, `top_pa`, `sn_ratio` by `.pk_meas()` on the same
   signals. Other groups are copied unchanged.
4. h for `sn_ratio`: without a blank, `results$Noise_h` when present (`noise_h_source = "stored"`); for results made
   before PE0, `2·pk_ht/sn_ratio` of the first base peak where both are finite (`"ratio"`; equal to h within
   floating-point error); if neither exists, h is NA, the S/N of changed peaks is NA, and the information says so
   (`"none"`; this is what `peakfind()` gives when its noise is NA). With a blank, `blank_noise()` per changed peak,
   with W½ from the inflection points or, when missing, the **new** extent, exactly as `R/peakfind.R:601-603`
   (`"blank"`).
5. `rt_*` from the indices.
6. A character column `edit`, added **only when edits exist**, as the last column: comma-joined values from
   `"moved"`, `"merged"`, `"joined"`, `"separated"`, `"recomputed"` (an unmoved member of a changed group whose height
   changed because the group baseline moved), or NA. Character, so the digest does not change for unedited
   analyses (AS:489-500).
7. `area_share` in `map` for every base peak (critique 1, 21): the trapezoid area of `Signal_<bl>` above the straight
   line between the group's start and end points (the `.grp_base()` line), clipped at 0, over the peak's base extent,
   divided by the sum over all base peaks. Used for deleted and merged peaks in the flag detail.
8. `Chromatogram$Peak_ID`, `$Peak_IDsec` and `Peaks` by `.detect_tables()`.
9. Target Peaks: `candidates$merged_into` remapped through `map`; a new character column `candidates$edit`
   (`"deleted"`, `"merged"` or NA) for kept candidates that the analyst removed; `summary` unchanged (it describes the
   automatic selection).
10. `information`: the base text, then the lines of 4.7, including "After manual edits: n peaks (B: x, F: y, S: z,
    R: w)."
11. `results$Peak_Edits`.
12. `plots$Chromatogram` by `.detect_plot()` when `plot = TRUE` and the base has that plot (critique 1, 22); other
    plots unchanged.

### 4.6 Invariants (checked by `.peak_edit_check(base, res)` at the end of every call, and by the tests)

For **every** peak:
1. `ind_starts`, `ind_ends`, `ind_finmax` whole, not NA, within `1..n`; rows sorted; `peak == row index`.
2. No overlap: `ends[i] == starts[i+1]` (same group, shared limit non-`"B"`) or `ends[i] < starts[i+1]` (different
   groups, both limits `"B"`); `group` = 1..G consecutive, equal to the runs of shared limits; types as `grp_pks()`
   leaves them.
3. `rt_x == Chromatogram[ind_x, 1]` for every index column; `Peak_ID`/`Peak_IDsec` agree with the limits;
   `length(Peaks) == nrow(Peak_Extents)`.
4. No numeric or logical column added to `Peak_Extents`; `edit` is character; extra columns (`Compound`) kept.
5. Kept peaks keep the base's `ind_finmax`, `ind_linf`, `ind_rinf`, `inf_wd` (through `map`).
6. `Target_Peaks$candidates$merged_into` is in 1..n or NA.

For **changed** peaks only (critique 1, 4):
7. `start < finmax < end`; `linf`, `rinf` (when not NA) inside `(start, end)` on the correct side of the apex — or,
   where the base peak already violated this, no worse than in the base.
8. At least 5 points.

For **untouched** peaks (not in a changed group):
9. Every column equal to the base, apart from `peak`, `group` and the types (which may change only through a
   neighbour's group).

A failed invariant is a bug, not a user error: it stops with a plain message; the editor shows it and does not
commit the row; Apply is refused.

**Before the rules are fixed** (PE1, first task): run the per-peak checks 7-8 on the **unedited** results of every
fixture, bundled example and `bench/target_peaks_bench.R`, and record which base peaks violate them (expected: some
drop lines at the valley minimum lie inside a shoulder's inflection point, `R/chrom_detect.R` docs :123-125; Target
peaks with < 5 points). The rules above are written so these peaks never block an edit elsewhere.

### 4.7 Information lines (EN keys; translated by `info_translator.R` and `www/i18n/info_lines.json`)

```
Manual peak edits: %s. They were applied after the detection; the peak filters and the target number of peaks were not applied again.
After manual edits: %s peaks (B: %s, F: %s, S: %s, R: %s).
Peak at %s min: start moved from %s to %s min.
Peak at %s min: end moved from %s to %s min.
Boundary between the peaks at %s and %s min moved from %s to %s min.
Peaks at %s and %s min given separate baselines at %s min.
Groups joined: the peaks at %s and %s min now share a baseline from %s min.
Peak at %s min merged into the peak at %s min.
Peak at %s min deleted; its range is now baseline.
The S/N ratio of %s edited peaks could not be measured (the noise of the detection is not known).
Deleting or merging peaks can change the automatic critical width of the integration (the smallest inflection-point width).
```
The base line "a total of N peaks were detected" (`R/peakfind.R:666`) is left as it was (it describes the
detection); the "After manual edits" line follows it. Times are written with `.info_num()`. The T9 S/N note regex
(T9:646-652) matches none of them (test).

### 4.8 Determinism and identity

* Zero rows → `det` returned unchanged (`identical()`).
* Same `det` and log → `identical()` `$results` (no time, randomness or environment; record columns copied).
* **Each prefix of a log, applied from the base, equals the editor's state after that many gestures** (the test of
  critique 1, 15; `lcqc_peak_edit()` refuses an already-edited result, so "row by row" means prefixes from the base).

### 4.9 Speed

Each gesture calls `lcqc_peak_edit(base, log, plot = FALSE)`; the live table and baselines call `chrom_skim(…,
plotset = "none")` with tab 5's settings, throttled (300 ms after the last commit). PE1 and PE2 measure both on the
largest bundled example (60 000 points). Targets: edit < 100 ms, skim < 500 ms; if the skim is slower, the table
updates on a *Refresh* button and the baselines come from `dtprep()` (pdrop) until refreshed, with the label saying so.

## 5. App: tab 4

### 5.1 Entry points

* **Edit peaks…** (pencil icon) beside *Manual Peak Filtering*; enabled when a detection result is published and no
  detection is running.
* Badge **"Edited by hand: N peaks"** (N from `lcqc_peak_edit_summary()`) beside the excluded-peaks badge; click
  opens the editor.
* The modal: `size = "xl"`, `easyClose = FALSE`, Bootstrap keyboard off (Esc must not close it). Title "Edit peaks —
  <file name>". A one-line hint: "Baseline ends follow the trace; move them sideways. *Delete* removes a peak;
  *Exclude* (Manual Peak Filtering) keeps the integration and leaves a peak out of the results." Footer: reason field
  (5.4), *Cancel*, *Apply (n changes)*; Apply is disabled while the compacted working log equals the applied one.
  Closing with unapplied changes asks "Discard your changes?". The same Delete/Exclude note goes into the Manual Peak
  Filtering modal.
* Code: `inst/shiny-app/utils/peak_editor.R` (`.pe_ui()`, `.pe_server()`, figure, payload; copied and adapted from
  simdisR `R/app_peak_editor.R`, not shared), `www/js/peak_editor.js`, `www/peak_editor.css`; dependency version
  includes the JS file's modification time (simdisR pitfall 12).
* **Editor inputs never enter saved state** (critique 1, 23): the module's id is `lcqc_pe`, and
  `lcqc_input_saved()` gains the pattern `(^|-)lcqc_pe-` beside `^lcqc_` (ST:117), so the snap toggle and any other
  atomic editor input are neither saved nor seen by the database live check.

### 5.2 Figure and live table

Built in R with `plotly::plot_ly()` (not ggplotly), fixed trace order addressed by index, every trace present even
when empty, each with `uid = "pe-<name>"` (simdisR `:695-726`):

| # | Trace | Content |
|---|---|---|
| 0 | signal | `Signal_<bl>` (what tab 5 integrates), `scattergl`, full resolution up to 60 000 points, min/max thinning above; sent once |
| 1 | baselines | per group, the baselines of `chrom_skim()` with **tab 5's current settings** (method, skim, Dyson, crit_w; the config defaults when tab 5 has not run), NA-separated |
| 2 | skim lines | the tangent, exponential or Gaussian skims of that `chrom_skim()` result, when the method skims |
| 3 | fills | one polygon trace for all peaks (`fill = "toself"`, NA-separated, ≤ 240 points per peak) |
| 4 | fill of the selected peak | |
| 5 | edited outline | peaks with `edit` set, in the "edited" colour |
| 6 | automatic integration | base limits and baselines in grey; visible only with **Show automatic integration** (computed once on opening) |
| 7 | apex markers + labels | peak numbers; edited peaks "4*"; label thinning by pixel spacing (simdisR 0e95e12), priority for selected, edited, Target and named peaks |
| — | handles | shapes `pe:start:<g>`, `pe:end:<g>`, `pe:drop:<p>`: upright bars at the limit, ≥ 8 % of the plot height (simdisR `:521-535`); drop lines from the baseline up to the trace |

A caption under the figure names the integration used, e.g. "Integration: Perpendicular drop, critical width
automatic (5 points) — tab 5 settings". The settings come from one helper `lcqc_integ_args(input, config)` in
`utils/` that builds method, skim, Dyson and crit_w from tab 5's inputs (`integration-*`); T5 (:322-336) is changed to
use the same helper, so the two cannot drift. The editor states: "Deleting or merging the narrowest peak can change
the automatic critical width, and so the baselines of other groups."

**Live table** (critique 2, 2), beside the figure: peak, RT, area, area %, height, edit; values that differ from the
automatic result highlighted; excluded peaks greyed (tab 5 hides them after integrating). From the same throttled
`chrom_skim()` call.

Axis titles and the legend in the app language; zoom kept across updates (`uirevision` keyed to the file and the
base; simdisR `js:384-393`); no `layout.transition` (simdisR 74ce94e).

### 5.3 Gestures

* **Drag a handle**: a capture-phase pointer-down within 6 px of a handle starts LCQC's drag (sideways only); other
  pointer-downs go to plotly. During the drag the bar follows the pointer and a dashed preview runs from the fixed end
  of the baseline to the trace under the pointer. Dragging an end handle onto or past the next group's start shows
  "Join with the next group" and, on release, commits a `join`. On release one `move` event is sent; the server
  clamps, snaps, commits or refuses, and answers with `pe-update`.
* **Snap** (critique 2, 12): every dropped time goes to the nearest data point. **Drop lines only** also snap to the
  lowest point of the smoothed signal within ± 6 px of the drop position (the JS sends the pixel span), inside the
  bounds; toolbar toggle *Snap drop lines to the valley*, on by default. Group starts and ends go to the trace point
  under the pointer.
* **Select**: a click (pointer moved < 3 px) inside a peak's range selects it (resolved on the server from x); on a
  handle it selects the handle's peak and makes that handle active; elsewhere it clears the selection (simdisR
  0c31345). Info line: "Peak 4 · 6,12 min · 5,98-6,31 min · type F · group 2 (peaks 3-5)".
* **Commands** (toolbar and right-click menu on a peak; items disabled when not possible): *Delete*, *Merge with left
  neighbour*, *Merge with right neighbour*, *Separate baselines (valley to valley)* (on a drop line or a fused peak:
  its right boundary; the menu offers left or right), *Join with the next group*.
* **Delete on a fused peak** (critique 2, 9; never resolved automatically to baseline): a small dialog shows the
  neighbours' area change for each choice (from the preview) and offers **Merge into <taller neighbour>** (default
  button), **Leave as baseline** ("the neighbours' baselines change"), **Keep the baseline, leave it out of the
  results** (adds the peak to Manual Peak Filtering's exclusions on Apply; no log row), *Cancel*.
* **Warnings before committing** (critique 2, 5): merging or deleting a peak that the Target mode kept, or that a
  linked Phase 3 method window claims (`lcqc_identify_peaks()` on the current result), asks for confirmation naming
  it; a merge with `ht_ratio ≥ 0.10` or `valley_ratio ≥ 0.50` warns "This may be a split peak (a sign of a column
  void or a damaged bed). Merging hides it from the plate count and asymmetry."
* **Messages** (critique 2, 13): clamps say "held at 6,31 min: the limit cannot enter the peak's upper part" (or "…
  the next peak"); the term "inflection point" is kept for the tooltip of that message.
* **Keys** (only while the modal is open and focus is not in a text field): Del (Delete, as above), Ctrl/Cmd+Z undo,
  Ctrl+Y and Ctrl/Cmd+Shift+Z redo, Esc clears the selection, ←/→ nudge the active handle by one point (Shift: 10).
  Consecutive nudges of the same handle within one second replace the last row. No Backspace (simdisR 0c31345).
* Toolbar: `role="toolbar"`, `aria-label`, translated `title`s naming the keys, `aria-pressed` on toggles;
  `:focus-visible` ring; cursor `ew-resize` over a handle.

### 5.4 Server module

`.pe_server(id = "lcqc_pe", base, applied_log, integ_args, excluded, lang, on_apply, read_only = FALSE)`:
* `apply(log)` = `lcqc_peak_edit(base, log, plot = FALSE)` → a **view** (`peaks`, `groups`, `handles`, `labels`) plus
  the throttled `chrom_skim()` preview (baselines, skims, table).
* `commit(log)`: replay; on success push the old log onto `undo`, clear `redo`, send `pe-update`; on
  `lcqc_peak_edit_error` keep the old log, translate the message, show it, send the old state back. A "held at …"
  notice only after a successful commit (simdisR `:963-966`), so a refused edit gives exactly one message.
* **Undo** / **Redo** / **Reset** (commits the empty log; undoable).
* On opening: working log = the applied log (or the re-applied log of 5.7, then marked unapplied); history = its
  prefixes. **Apply**: compacts (3.1), sets `reason` on the new rows, calls `on_apply(log, exclude = <peaks to
  exclude>)`. **Cancel** discards.
* **Reason** (critique 2, 16): one short text per Apply, prefilled with the last one; **required when a database is
  connected**, optional otherwise. Stored in the rows of that Apply; used as the default text of the `peak_edit`
  acknowledgement (6.1), which a reviewer may change.
* Protocol (simdisR 3): browser → one input `<ns>-ev` `{type, …, nonce}` with event priority (`move` {handle, x, px},
  `select`, `cmd` {name, side}, `undo`, `redo`, `reset`, `snap` {on}, `nudge` {dir, big}, `auto` {on}); server → one
  custom message `pe-update {plot, seq, traces, shapes, annotations, table, sel, snap}` applied with
  restyle/relayout; a `busy` counter; `pending` + `seq` for updates before the widget exists; old listeners detached
  before re-attaching (simdisR pitfalls 5-8).

### 5.5 Publishing (T4)

```
current_base  <- reactiveVal(NULL)                 # unedited result behind the published one
pending_edits <- reactiveVal(NULL)                 # a log set aside (5.7); NULL when none
publish <- function(out, renumber = NULL) {        # the only writer of sync$peak_detection$outputs in T4
  session$userData$lcqc_pe_renumber <- if (!is.null(renumber)) list(seq = <k+1>, map = renumber)
  sync$peak_detection$outputs <- out
  if (is.null(out)) sync$peak_detection$completed <- FALSE
}
observeEvent(peak_detection_outputs(), {           # replaces T4:1320-1324: a new detection value (or a restore)
  new <- peak_detection_outputs()
  if (lcqc_restoring()) { <3.4 step 1>; return() }
  current_base(new); publish(new)                  # always the unedited result first
  if (!is.null(new) && <a re-apply was chosen, 5.7>) <open the editor with the re-applied log>
}, ignoreNULL = FALSE)
observeEvent(sync$peak_detection$outputs, {        # NULL set from outside (tabs 1-3): never republish
  if (is.null(sync$peak_detection$outputs) && !is.null(current_base())) {
    <applied log of the old published result -> pending_edits(), with a notice, unless a new chromatogram>
    current_base(NULL)
  }
}, ignoreNULL = FALSE, ignoreInit = TRUE)
```

* **On Apply** (`on_apply(log, exclude)`): `res <- lcqc_peak_edit(current_base(), log)`. On error: keep the
  published result, keep the editor open with the message, commit nothing (critique 1, 8). On success, in one
  `isolate` block: build `renumber` (old published number → new published number, through the old and new maps,
  NA for a peak that is gone); remap `excluded_peaks` with it (deleted or absorbed peaks drop out of the exclusions,
  with a notice) and add `exclude`; then `publish(res, renumber)`. Tabs 5-8 clear as after a detection.
* **Peak-number fields** (critique 1, 5): T8's refill observer (T8:1717-1726) and T9 read
  `isolate(session$userData$lcqc_pe_renumber)`; when it is set for this publish, they **remap** instead of refilling
  or ignoring: every field of `LCQC_PEAK_NUMBER_FIELDS` that the app holds (T8 `tplate_t0_peak_index`,
  `retf_t0_peak_index`, `res_ks_peak_index`, `sepf_ks_peak_index`, `retf_ref`, `retf_peaks_manual`, the pair lists;
  T9 `peak_indices` together with `pnms`, `pconcs` and `which_pks`, position by position) through
  `lcqc_peak_renumber()`. A pair with a gone member is dropped; a single field whose peak is gone is **cleared**,
  with a notice naming it, and its step is marked not done. A new detection (renumber NULL) keeps today's refill,
  and T9 resets `peak_indices` to "all" (the existing gap of T9:1442-1468 closed).
* **No republish when the log goes away**: the log lives in the result; nothing reacts to an empty log.
* **Database Save** is disabled (with the reason) while the restore check of 3.4 step 2 failed.
* **After Apply** (critique 2, 2): a notice with a button *Recompute integration and the later steps now*, which runs
  Phase 3's *Run all steps* from tab 5 (PE4; before that exists the button is not shown).

### 5.6 Displays outside the editor

* tab 4 info text: the lines of 4.7;
* tab 4 peak table (T4:2314): column "Edited" (translated values) when edits exist;
* tab 4 plot: the published plot; edited peaks labelled "4*" (critique 2, 14): `.detect_plot()` passes a label column
  to `chrom_plot()`; if `chrom_plot()` cannot label from a character column, PE3 adds an argument `lab = NULL`
  (default: no change in any existing call);
* the filter modal's chromatogram (T4:1749) shows the published peaks;
* Target Peaks table (T4:2410): "After manual edits: n peaks (target N)" when the counts differ;
* export of `pks` (`export_server.R:193`): a sheet "Peak edits" with `lcqc_peak_edit_text()` and the log;
* **tab 9 PDF report** (critique 2, 8): in the peak table, edited peaks marked "4 M" with the footnote "M: peak
  limits edited by hand"; a "Manual peak edits" block with `lcqc_peak_edit_summary()` and the lines of
  `lcqc_peak_edit_text()` (before → after times), the reason(s), and "n peaks excluded from the results" when
  exclusions exist; a small overlay figure of automatic against edited limits (deferrable, E7). Not switchable;
* database live chip (`utils/db_link.R:755-788`): "Edited by hand (N)" beside the method-match chip.

### 5.7 Re-detection, other steps, Run all steps

* **Detect** pressed while edits exist (applied or pending) → a modal: "This chromatogram has N manual peak edits. A
  new detection replaces the peaks they were made on." **Detect and review the edits** (default), **Detect and
  discard the edits**, **Cancel**.
* Review: after the new base is published (unedited), `lcqc_peak_edit(new, log, match = "extent", on_fail = "skip")`;
  the editor opens with the returned log (rewritten `rt_apex`, 3.2) as **unapplied changes**, a list of applied and
  skipped rows in words, and fresh history. Nothing counts until Apply; Cancel leaves the new detection unedited and
  the log discarded (after "Discard the edits?").
* A detection that **fails** publishes NULL: the applied log moves to `pending_edits` with a notice ("The N manual
  edits are kept and offered again at the next detection"); nothing is lost (critique 2, 15).
* **Tabs 2-3** re-run (baseline or smoothing) on the same chromatogram: the result goes NULL from outside; the log
  moves to `pending_edits` and the notice names the edits (critique 1, 18). The next Detect shows the dialog.
* **Tab 1** loads another chromatogram (a new `sync$infile$chromatogram`): applied and pending edits are cleared, as
  exclusions are today (T4:1336-1343).
* Changing detection settings without Detect changes nothing.
* Apply method / method chip: the same as Detect when it triggers a detection.
* **Run all steps** (Phase 3 3.3; critique 1, 25): the dialog never opens inside the chain. Its confirmation lists "N
  manual peak edits" with two choices, **keep** (default) or **discard**. With *keep*, after the chain's detection
  the log is replayed with `match = "exact"`; if every row applies, the edited result is published and the chain
  continues; otherwise the chain **stops after tab 4** and the editor opens for review as above.

### 5.8 Target Peaks

Edits act on the kept peaks like any other (warning first, 5.3). Deleting below the target count is allowed
(notice: "Now n peaks; the target was N."). The Phase 3 flag `target_short` is computed on the **base** as
`summary$n_kept < summary$npeaks` (not from `nrow(Peak_Extents)`), so a deletion raises `peak_edit`, not a misleading
`target_short`. Re-detection re-runs the Target selection, then 5.7.

### 5.9 i18n

* New `www/i18n/peak_editor.json` (EN/RU/TR): toolbar and menu titles, hints, notices, warnings, the refusal keys of
  4.2, the dialogs of 5.3 and 5.7, the "Edited" values, the badge, the report block and footnote.
* `info_lines.json` and `info_translator.R` patterns for 4.7 (including "After manual edits").
* The JS has no words of its own (simdisR rule). Numbers in notices use the language's decimal mark.

## 6. Database and Phase 3

### 6.1 Flags

* `lcqc_method_match()` unchanged (settings only).
* **`peak_edit`** (blocking, stage `processing`): raised when the published result holds `Peak_Edits` with
  `lcqc_peak_edit_summary()$n_peaks > 0` (from the result, so it survives a re-save by 1.3.0). Detail:
  `lcqc_peak_edit_text()`; for each deleted or merged peak its `area_share`; for each merge `ht_ratio`,
  `valley_ratio` and "possible split peak" when over the thresholds of 4.4; the reasons given at Apply; and the
  **automatic verdict** (critique 2, 6): when an evaluation applies, the engine also evaluates the unedited analysis
  (`lcqc_process()` on the same file and settings with `peak_edits = NULL`) and the detail lists "automatic: fail
  (As 1,92 > 1,80) → edited: pass". When the verdict changes from fail to pass only through the edits, the detail says
  so in its first line, and **when `cert_four_eyes` is on, the acknowledgement must come from a login other than the
  analyst who applied the edits** (Q5). If the automatic evaluation cannot run, the detail says "automatic verdict not
  available". Acknowledged with a reason like every blocking flag (Phase 3 4.3); the Apply reason is its default
  text.
* **`peaks_excluded`** (critique 1, 10 and 2, 10; Q3): **non-blocking** information flag listing the excluded peaks
  with their area share from tab 5's integration; **blocking** only for an excluded peak whose area share is at least
  the method version's `unassigned_max_pct` and that no method window claims. Without a linked method: non-blocking.
* `.lcqc_flag_table()` (MS:103-118) gains both rows (`peaks_excluded` with its blocking decided per row by the rule
  above, as `unassigned_peak` is decided against `unassigned_max_pct`); labels and help in `lcqc_labels()`.

### 6.2 Bundle, record, manifest

* `lcqc_results_bundle_legacy()` adds `peak_edits` (the log from `results$Peak_Edits`) and `peaks_excluded`
  (count), **each only when non-empty**. The digest definition is unchanged; edits change `Peak_Extents`, so the
  digest changes on its own.
* Migration 0002 (unreleased, amended in place): `analysis.n_peaks_edited INTEGER` (from
  `lcqc_peak_edit_summary()`, not log rows) and `analysis.n_peaks_excluded INTEGER` (NULL = recorded before 1.4.0;
  0 = none). Manifest v2 includes both and **`peak_edits_sha256`** (SHA-256 of the canonical JSON of the log's
  computing columns), so the record hash covers the edits themselves (critique 1, 20).
* The Save dialog shows "Peaks edited by hand: N (limits moved a, merged b, deleted c)" and exclusions next to the
  method match; the Analyses list and the column card show an "edited" mark.

### 6.3 Engine

```
lcqc_process(file, settings, method = NULL, column = list(), conditions = list(), blank = NULL, steps = NULL,
             format = "auto", progress = NULL, peak_edits = NULL)
```
After `chrom_detect()`: when `peak_edits` has rows, `lcqc_peak_edit(det, peak_edits, match = "exact", on_fail =
"error", blank = <the engine's evaluated blank>)`; `target_short` from the base; flag `peak_edit`; one run-log line per
row. Per-run input, never part of the settings or `settings_sha256`. Replaying an app file reads the log from the
file's **results bundle** (`bundle$peak_edits`), not from Shiny state (critique 1, 22). Batches never edit: a
hand-edited row is an app row (Phase 3 4.3, "processed by hand").

### 6.4 Certificates

Default (Q2): the certificate does not mention hand edits; it prints the values of the analysis as recorded. The
flag with its automatic verdict and acknowledged reason is the internal record; the PDF analysis report states the
edits (5.6).

### 6.5 Amendments to `design/phase3_certificates_spec.md` (to be made when this design is accepted)

1.2 DDL (two columns); 1.4 codes (two flags, `peaks_excluded` blocking rule); 1.5 manifest v2 fields (two counts,
`peak_edits_sha256`); 3.2 `lcqc_process(peak_edits = )`; 3.3 Run all steps confirmation (keep/discard, stop after
tab 4) and the equivalence test on an edited file; 4.3 flag table; 4.5 "what the record keeps"; 5.5 the four-eyes
rule for fail → pass through edits; 7.1 API list; 9 tests; `phase3_engine_inventory.md` 0.3 (tab 4 publishes the
edited result) and 13.8 (excluded peaks and edits).

## 7. API summary

Package (exported): `lcqc_peak_edit()`, `lcqc_peak_edits()`, `lcqc_peak_edit_bounds()`, `lcqc_peak_edit_text()`,
`lcqc_peak_edit_summary()`, `lcqc_peak_renumber()`. Internal: `.pk_meas()`, `.detect_tables()`, `.detect_plot()`,
`.peak_edit_check()`, `.peak_edit_match()`, `.peak_edit_compact()`. Changed: `chrom_detect()` (adds `Noise_h`),
possibly `chrom_plot()` (`lab = NULL`). App: `utils/peak_editor.R` (`.pe_ui()`, `.pe_server()`, `.pe_figure()`,
`.pe_payload()`, `.pe_view()`), `utils/lcqc_integ_args()`, `www/js/peak_editor.js`, `www/peak_editor.css`,
`www/i18n/peak_editor.json`; T4 wiring; T5 helper use; T8 and T9 remap; `lcqc_input_saved()` pattern;
`export_server.R` sheet; `utils/db_link.R` chip; Save dialog line; tab 9 report block.

## 8. Tests

**`test-peak-edit.R` (package):**
* no edits → `identical(det)`; an empty log after normalising → the same;
* every invariant of 4.6 after: start, end and drop moves, `join`, `separate`, `merge` both sides (clicked on the
  lower and on the taller peak, both resolve to the same row), `delete`, at the first and the last peak, on a
  single-peak result, on a 3-peak group (middle deleted, merged both ways), with `Compound` names, and on a Target
  result (`merged_into` remapped, `candidates$edit` set);
* the base survey of 4.6 (results recorded; no assertion that they pass);
* each refusal of 4.2, with class, key and args; a refused row leaves no partial change;
* bounds: `lcqc_peak_edit_bounds()` agrees with validation at the edges (lo and hi accepted, lo − 1 and hi + 1
  refused); a base peak violating the inflection rule still yields `lo ≤ cur ≤ hi`;
* recomputation: heights, areas and S/N of a moved peak equal those of `peakfind()` measuring the same limits (a
  synthetic two-Gaussian chromatogram with known values; `expect_equal()` with tolerance for the `"ratio"` path,
  `identical()` for `"stored"`); untouched groups bit-identical; `"recomputed"` set on unmoved members of a changed
  group; blank S/N per peak with W½ from the new extent when inflection points are missing;
* re-apply: `match = "extent"`, `on_fail = "skip"` on a re-detection with other smoothing; rows of another kind
  skipped; the returned log replayed with `"exact"` gives `identical()` `$results`;
* prefixes: each prefix of a log equals the editor's incremental state (module test drives the same gestures);
* compaction: compacted and full logs give `identical()` `$results`; move-and-back gives the empty log and the base;
* record columns: changing `at`, `by`, `reason`, `rt_from`, `rt_apex_was` changes nothing but the log;
* determinism: two calls give `identical()` `$results`;
* downstream: `chrom_skim()` (every method), `chrom_icf()`, `chrom_asym()`, `chrom_tplate()`, `chrom_res()`,
  `chrom_retf()`, `chrom_sepf()`, `chrom_pv()`, `dtprep()` and `chrom_plot()` run on edited results;
* **automatic critical width**: deleting the narrowest peak changes `dtprep()`'s auto width; the test records the
  area of an untouched peak before and after (and asserts it equals `chrom_skim()` on the edited result, i.e. the
  editor preview is right);
* `plot = TRUE` on a base made with `plotset = "none"` builds no plot; `blank = "auto"` with a symbol in the call is
  refused;
* digest: an unedited analysis keeps its digest; an edited one changes it; the `edit` column is not in it;
* `lcqc_peak_renumber()` and `lcqc_peak_edit_summary()` on each action.

**Refactor guard (PE0):** `chrom_detect()` output `identical()` before and after factoring out `.pk_meas()`,
`.detect_tables()`, `.detect_plot()` (`$results` without the new `Noise_h`, and `names()` = old names + `Noise_h`;
the plot's layers and data) on every bundled example, the fixtures and `bench/target_peaks_bench.R`; the Target
snapshot unchanged; `Noise_h` equals `2·pk_ht/sn_ratio` within tolerance where both are finite.

**Module (`shiny::testServer(.pe_server, …)`)**, with `session$setInputs(ev = list(type = …, nonce = k))` and a notify
stub (simdisR pattern): drag with clamp and its single notice; join by dragging past the next group; separate; merge
from either peak; delete of a fused peak opens the choice and each choice gives its result (exclude adds to the
exclusions, no log row); split-peak and Target warnings; snap on drop lines only; refusal with one message and the
state sent back; undo, redo, reset and undoing the reset; nudge coalescing; opening with a saved log rebuilds the
history; read-only mode; Apply compacts, sets the reason, refuses without a reason when a database is connected;
Cancel returns nothing; **the preview baselines equal `chrom_skim()` with the settings passed** (pdrop auto, pdrop
manual width, tskim).

**App (`test-session-state.R`, `test-shiny-modules.R`):**
* **blocker 1**: edit, then re-run tab 3 (smoothing) → `sync$peak_detection$outputs` stays NULL and the edits are
  pending; edit, then load another file in tab 1 → outputs stay NULL and the edits are cleared;
* a failed detection keeps the edits pending;
* saving and opening an edited analysis: `peak_detect.outputs` is the published result, `peak_detect.unedited` the
  base; opening clears nothing in tabs 5-9 and assigns nothing new; a restore whose recompute differs (simulated by
  a changed saved log record) keeps the saved result, shows the notice and disables the DB Save;
* a file without edits has no new key with a value and opens as before;
* a 1.3.0-style read (only `peak_detect.outputs`) gives the edited result; a 1.3.0-style re-save (no
  `peak_detect.unedited`) opens as "edited, base not available";
* pressing Detect again with the same settings and no edits behaves as today (tabs 5-8 cleared, 7-8 refilled);
* exclusions remapped after a delete; every peak-number field of T8 and T9 remapped, and cleared with a notice when
  its peak was deleted;
* editor inputs not in `lcqc_input_snapshot()`; the edit log not in `get_current_settings()` and
  `lcqc_settings_hash()` unchanged;
* the re-detection dialog's three choices; Run all steps with keep (exact replay passes, and a case where it stops
  after tab 4).

**Engine (Phase 3 WP2 equivalence):** `lcqc_process(peak_edits = )` on an app file with edits gives the file's
digest; reading the log from the bundle.

**Browser (guarded by `LCQC_BROWSER_TESTS`, `helper-browser.R`):** open the editor, drag a start handle with
synthetic pointer events, check the server log and the redrawn baseline; zoom kept after the update; click to select,
right-click menu, Del opens the fused-peak choice, Ctrl+Z undoes; Esc does not close the modal; keys ignored while
typing in the reason field. Each Chrome process closed in `on.exit()` (the leak noted in LCQC's memory).

## 9. Regressions to guard (nothing may change without edits)

* `chrom_detect()` output bit-identical apart from the added `Noise_h` (the refactor guard).
* With no edits: the published result is the eventReactive's own object; the `.lcqc` file has no new key with a
  value; the bundle has no new element; digest unchanged; `dtprep()` cache hits as before.
* Tabs 5-9 invalidation unchanged on a detection, including pressing Detect again with the same settings.
* *Manual Peak Filtering* behaves as today; T5 integrates with the same arguments (through `lcqc_integ_args()`).
* Opening every existing `.lcqc` fixture gives the same results as before (nothing recomputed).
* Method files unchanged (no new key).
* `R CMD check` clean; the shiny syntax test covers the new files.

## 10. Work packages

**Order:** PE0 → PE1 → PE2 → PE3 → PE4 → PE5. Each needs only the packages before it, except PE4, which also needs
Phase 3 M1 (DDL, flags), WP2 (engine) and WP5 (dialogs, Run all steps); PE0-PE3 do not depend on Phase 3. If Phase 3
is late, PE0-PE3 can be finished and held on the branch (Q1).

### PE0 — Refactor guard and noise — about 0.5-1 session
`.pk_meas()`, `.detect_tables()`, `.detect_plot()` factored out; `results$Noise_h` added; refactor guard green.
**Acceptance:** the guard tests; no other change.

### PE1 — `R/peak_edit.R` — about 2 sessions
First the base survey of 4.6 (report what violates checks 7-8); then `lcqc_peak_edit()` with all five actions,
`lcqc_peak_edits()`, bounds, text, summary, renumber, compaction, the invariant check, information lines, roxygen
with examples; `test-peak-edit.R`. **Acceptance:** the package tests of 8 green; speed of 4.9 measured.

### PE2 — Editor module and JS — about 3 sessions
Port and adapt simdisR's module and JS (5.1-5.4): own drag, join by drag, select, commands and right-click menu,
fused-peak delete dialog, warnings, undo/redo/reset, nudge, drop-line snap, labels, zoom keeping, live table and
`chrom_skim()` preview with `lcqc_integ_args()`, automatic-integration toggle, reason field, read-only mode;
`testServer` tests. **Acceptance:** module tests green; a manual check in the browser on two real chromatograms (one
fused group, one Target result).

### PE3 — Tab 4 wiring and app follow-ups — about 2 sessions
Publishing (5.5), state keys, register getter and restore with its check (3.4), pending edits and the tabs 1-3 cases,
re-detection dialog (5.7), exclusions and peak-number remaps in T8/T9, `lcqc_input_saved()` pattern, T5 on
`lcqc_integ_args()`, displays (5.6) including the "4*" labels, the tab 9 report block and footnote (overlay figure
deferrable), export sheet, i18n (5.9). **Acceptance:** app tests of 8; existing app tests unchanged.

### PE4 — Database and Phase 3 hooks — about 1-1.5 sessions
Bundle fields, 0002 columns, manifest v2 fields with `peak_edits_sha256`, the two flags with labels and the
`peaks_excluded` rule, automatic verdict in the `peak_edit` detail and the four-eyes rule, `lcqc_process(peak_edits =
)`, Save dialog line, chip, Run all steps keep/discard and the "Recompute now" button; the spec amendments of 6.5.
**Acceptance:** DB tests (record, migration, manifest, flags), the equivalence test on an edited file.

### PE5 — Browser check and review — about 0.5 session
The guarded browser test; a review pass over the diff.

**Total:** about 9-10 sessions. Deferrable without harming safety: nudge keys, redo, the snap toggle (keep snap on),
the automatic-integration toggle, the export sheet, the report overlay figure (E7), the "Recompute now" button.

## 11. Risks

1. **A hand edit hides a problem** (an impurity deleted, a split peak merged, a limit moved to pass a spec).
   Mitigation: `peak_edit` blocking with area shares, split-peak warnings and the automatic verdict; four-eyes for
   fail → pass when the setting is on; report block and marks; edits in the file, the record and the manifest hash;
   `method_match` stays honest about settings.
2. **Edited result drifts between app and engine, or between LCQC versions.** Mitigation: one pure function,
   determinism and prefix tests, the equivalence test; the restore check (3.4) never silently replaces a saved result
   and blocks the DB Save until resolved.
3. **Publishing an outdated result** (the blocker of critique 1). Mitigation: two explicit publish moments, an
   outside NULL never answered, the blocker test.
4. **Renumbering breaks peak-number fields.** Mitigation: every field of `LCQC_PEAK_NUMBER_FIELDS` remapped or cleared
   with a notice; tests per field; Phase 3 named peaks avoid numbers.
5. **Integration of untouched peaks changes** (automatic critical width). Mitigation: preview with tab 5's own
   settings and `chrom_skim()`; stated in the editor and the information; test.
6. **Detection results that already break the inflection rule.** Mitigation: the base survey in PE1, strict rules on
   changed peaks only, widened bounds.
7. **Older LCQC opening or re-saving an edited file.** Mitigation: the published result under the old key; "edited,
   base not available" in 1.4.0; markers derived from the result itself.
8. **Browser-side fragility** (plotly events, zoom loss, keys to the wrong place). Mitigation: simdisR's fixes taken
   over deliberately (pitfalls 1-12), own drag, modal scope for keys, the guarded browser test.
9. **Preview speed** (`chrom_skim()` on every gesture). Mitigation: throttling, the fallback of 4.9.
10. **File size**: an edited analysis stores the base too. Acceptable; only edited files.
11. **Size**: about 9-10 sessions against tight usage limits; the deferrable parts are listed in 10.

## 12. Questions for the user (each has the default this design uses; none blocks a work package)

* **Q1. Release.** Default: 1.4.0, with Phase 3 (the columns and flags go into migration 0002, not yet released).
  Alternative: the package function and editor in a 1.3.x with the marker only in the file and the report; a 1.3.x
  analysis saved to a 1.3 database then carries no edit marker. Affects PE4.
* **Q2. Certificate and report.** DECIDED 2026-12-23 (the user: "Do NOT include that in the report"): hand edits are
  marked **inside LCQC only** (tab 4 badge, peak-table column, "4*" on the app's plots, information lines, export
  sheet, database record and flag). Neither the certificate nor the tab 9 PDF report mentions them: no "M" marks, no
  footnote, no "Manual peak edits" block, no overlay figure (E7 dropped). Affects PE3 and Phase 3 WP4.
* **Q3. Exclusions.** Default: `peaks_excluded` is an information flag; blocking only for an excluded peak at or above
  the method's `unassigned_max_pct` that no method window claims. Alternatives: never flagged; always blocking.
  Asked separately from the editor. Affects PE4.
* **Q4. Reason.** Default: one reason per Apply, prefilled with the last, required when a database is connected; the
  default text of the flag acknowledgement. Alternative: optional always. Affects PE2.
* **Q5. Fail → pass through edits.** Default: stated in the flag detail; the acknowledgement must come from another
  login only when "always a second person" (`cert_four_eyes`) is on (consistent with Phase 3 Q2). Alternative: always
  a second person in this case. Affects PE4.
* **Q6. Re-detection.** Default: re-apply and open the editor to review (nothing counts until Apply). Alternative:
  discard by default. Affects PE3.
* **Q7. Delete of a fused peak.** Default: always ask (merge / leave as baseline / exclude), merge preselected.
  Alternative: merge without asking, with undo. Affects PE2.
* **Q8. Split-peak warning thresholds.** Default: absorbed height ≥ 10 % of the survivor, or valley ≥ 50 % of its
  height; constants in the code. Alternative: a setting per method. Affects PE1/PE2.
* **Q9. Scope.** DECIDED 2026-12-23 (the user wants a full-fledged version built right away and thoroughly checked,
  and: "Do it now"): **E1 split a peak and E2 add a peak are part of v1** (PE1 actions, PE2 gestures as in simdisR:
  add by a click near the top or by drawing its baseline; split by placing a drop line inside a peak). E4-E6 stay
  later options; E7 is dropped (Q2).

## Critique dispositions

Code claims were checked in the working tree (2026-12-23) before each disposition.

**Critique 1**

| # | Finding | Disposition |
|---|---|---|
| 1 | Clearing edits republishes an old detection | **Accepted** (confirmed: T1:1983-1990 and T2:23-38 set `sync` to NULL directly). Publishing is now imperative at two moments; `current_base`; an outside NULL is never answered (5.5); blocker test (8) |
| 2 | Re-applied rows fail the next exact replay | **Accepted**: extent matching rewrites `rt_apex`, keeps `rt_apex_was` (3.1, 3.2); test |
| 3 | Restore recomputes and can replace saved results | **Accepted**: saved result published unchanged; one check afterwards with a notice and DB Save disabled (3.4) |
| 4 | Invariants on all peaks; base may violate them | **Accepted**: base survey first in PE1; strict rules for changed peaks, "same as base" for untouched; bounds widened to include the current position (4.3, 4.6) |
| 5 | Peak-number fields keep old numbers | **Accepted** (confirmed T8:236-250, :920-935, :1717-1726, T9:1455-1466, MS:31-41): every field remapped through `lcqc_peak_renumber()`, cleared with a notice when gone (5.5); tests per field |
| 6 | Three copies of the log | **Accepted**: `results$Peak_Edits` is the only source; "edited, base not available" (3.3, 3.4, 6.1) |
| 7 | Editor baseline is not tab 5's; deletions change auto crit_w | **Accepted** (confirmed `R/dtprep.R:85-86`): preview from `chrom_skim()` with tab 5's settings via a shared helper; stated in the editor and information; test (5.2, 4.7, 8) |
| 8 | Fallback after an apply error inconsistent | **Accepted**: on error nothing is published or committed; restore-check failure disables the DB Save (5.5, 3.4) |
| 9 | Identity shortcut changes behaviour | **Accepted**: no shortcut; restores rely on `identical()` assignment only while restoring; test that Detect again behaves as today (3.4, 8) |
| 10 | Blocking `peaks_excluded` is a regression | **Accepted**: non-blocking by default, blocking only when large and unclaimed; Q3 |
| 11 | Changed-group definition, S/N with blank, `edit` only on target | **Accepted**: changed = any member's start/end or member set; W½ from the new extent; `"recomputed"` (1, 4.5) |
| 12 | Recovered h off in the last bits | **Accepted**: `results$Noise_h` in PE0 (outside the guard's identity, checked by names); ratio fallback tested with tolerance (4.5, 8) |
| 13 | Merge rule does not match `minor()` | **Accepted** as "deliberately looser", stated with the reason (4.4) |
| 14 | Target: deleted kept peak, `target_short` | **Accepted**: `candidates$edit`; `target_short = n_kept < npeaks` on the base (4.5, 5.8) |
| 15 | Row-by-row test cannot run | **Accepted**: restated as prefixes from the base (4.8) |
| 16 | Files without edits not unchanged | **Accepted**: new keys and bundle elements NULL/absent when empty; the one exception (`Noise_h` in new detections) stated (3.4, 9) |
| 17 | `rt_apex` "as shown" ambiguous | **Accepted**: full-precision `rt_finmax` (3.1) |
| 18 | Tabs 1-3 drop edits silently | **Accepted**: tabs 2-3 and failed detections keep the log pending with a notice; tab 1 clears (5.7) |
| 19 | Register getter must change | **Accepted**: stated and tested (3.4) |
| 20 | Hash covers only the count | **Accepted**: `peak_edits_sha256` in manifest v2; counts renamed `n_peaks_edited`, `n_peaks_excluded` (6.2) |
| 21 | Area share undefined | **Accepted**: defined and computed into `map` (4.5 step 7) |
| 22 | Engine gaps | **Accepted**: plot only if the base has one; symbol blank refused; missing arguments from `formals(chrom_detect)`; log read from the bundle (4.1, 6.3) |
| 23 | Editor inputs leak into saved state | **Accepted**, with a correction: the module's inputs carry the tab namespace, so `^lcqc_` alone does not match; `lcqc_input_saved()` gains `(^|-)lcqc_pe-` (5.1) |
| 24 | Information keeps the old count | **Accepted**: "After manual edits: n peaks (B/F/S/R)" (4.7) |
| 25 | Run all steps blocked by the dialog | **Accepted**: choice in the chain's confirmation; exact replay or stop after tab 4 (5.7) |
| 26 | More invariants | **Accepted**: all added (4.6) |

**Critique 2**

| # | Finding | Disposition |
|---|---|---|
| 1 | Editor baselines not tab 5's (skims, crit_w) | **Accepted**, with a factual correction: the default is the **automatic** width (`integ.manual_crit = true` sets the checkbox "Determine critical width automatically", T5:74, `settings_server.R:299`). The fix holds regardless: `chrom_skim()` preview with tab 5's settings, skim trace, caption, module test (5.2) |
| 2 | No feedback; every Apply wipes tabs 5-8 | **Accepted**: live table in the modal; "Recompute integration and the later steps now" after Apply via Run all steps (5.2, 5.5; PE4) |
| 3 | Join/separate missing | **Accepted**: `join` and `separate` in v1 (2.1, 4.3, 4.4) |
| 4 | Merge hidden under Delete, depends on click | **Accepted**: separate merge commands; the taller top survives; the row is resolved to the lower peak (2.1, 4.4, 5.3) |
| 5 | Merging can hide a split peak | **Accepted**: `ht_ratio`, `valley_ratio`, warnings at 10 %/50 % (Q8); warnings for Target and method-window peaks (4.4, 5.3, 6.1) |
| 6 | Record does not show the automatic verdict | **Accepted**: automatic verdict in the flag detail; fail → pass stated; four-eyes when `cert_four_eyes` is on (Q5, consistent with Phase 3 Q2) (6.1) |
| 7 | Log rows overstate the edit count | **Accepted**: compaction on Apply; counts from the map; zero net change = not edited (3.1, 4.1, 6.2) |
| 8 | PDF report too thin | **Accepted**: "4 M" marks, footnote, a "Manual peak edits" block; overlay figure deferrable (E7) (5.6) |
| 9 | Delete inside a group changes neighbours | **Accepted**: never automatic; a dialog with merge / baseline / exclude and the neighbours' area change (5.3) |
| 10 | Blocking exclusions cause flag fatigue | **Accepted** (same as critique 1, 10); asked separately as Q3 (6.1) |
| 11 | Re-apply can change an edit's meaning | **Accepted**: `limit` column; rows of another kind skipped; re-applied rows open in the editor as unapplied changes (3.1, 3.2, 5.7) |
| 12 | Snap biases group limits | **Accepted**: snap only for drop lines, ±6 px (5.3) |
| 13 | Baseline ends on the trace not explained; jargon | **Accepted**: hint line; clamp wording; "inflection point" only in the tooltip (5.1, 5.3) |
| 14 | CDS interaction habits | **Accepted**: right-click menu, automatic-integration toggle, "4*" in the tab 4 plot, Delete/Exclude note in both modals (5.1-5.3, 5.6) |
| 15 | Edits lost when a detection fails | **Accepted**: kept as pending with a notice (5.7) |
| 16 | Reason and acknowledgement merged | **Accepted**: reason per Apply, required with a database; used as the acknowledgement's default text (5.4, Q4) |
| 17 | S/N recovery fragile | **Accepted in part**: h is stored, but in `results$Noise_h` at detection (PE0), not computed later with `noise_calc()`: its inputs (candidate bounds and inflection widths, `R/peakfind.R:410`) are internal to `peakfind()` and not in the result. An all-NA base S/N means the detection's h was NA, so NA for edited peaks is the correct value. Tests use a tolerance on the ratio path (4.5, 8) |
