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
* **split** a peak in two (*Split* tool: click inside the peak where the drop line should go; it snaps to the valley).
  Both parts get their top, inflection points and type worked out as the detection does; the part with the original
  top keeps its number;
* **add** a peak the detection missed: with *Add a peak*, click near its top (its start and end go to the valleys
  either side), or with *Draw a baseline*, drag from where it starts to where it ends. LCQC refuses noise ("does not
  rise clearly above the noise, S/N 1,8; at least 3 is needed") and a top that already belongs to a peak (use *Split*);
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

**Honesty of the record.** An edited analysis is marked **inside LCQC only**: the tab 4 badge "Edited by hand: 3
peaks", a column in the peak table, "4*" on the app's plot, lines in the detection information, a "Peak edits" sheet in
the exported results, and (from 1.4.0) the database record and a review flag that must be acknowledged before a
certificate can be requested. Edits are **not on the PDF report or certificate** (your decision). The flag also shows
the **automatic verdict** (what the unedited result would have given), so a reviewer sees when edits turned a fail
into a pass. The headless engine (`lcqc_process()`) replays the same edits, so a hand-edited analysis reproduces
exactly.

**Not in this version** (possible later, 2.2): a baseline that leaves the trace (drawn below a valley), removing one
edit from the middle of the list, and editing in tabs 5-8.

**Questions for you** (section 12; each has a default and nothing waits for the answers):
1. **Release.** Default: 1.4.0, together with Phase 3.
2. **Certificate and report.** DECIDED: not on the PDF report or certificate; marked inside LCQC only.
3. **Exclusions.** Default: an excluded peak raises an information flag only; it blocks only when it is large (at
   least the method's unassigned-peak limit) and no method window claims it.
4. **Reason.** Default: one short reason per *Apply*, required when a database is connected.
5. **Edits that turn a fail into a pass.** Default: shown in the flag; a second person only when "always a second
   person" is on.
6. **Re-detection.** Default: re-apply the edits and open the editor to review them before they count.
10. **Noise test for an added peak.** Default: its own S/N at least 3 (the detection limit) and its height at least 3
   times the baseline wander at peak scale; otherwise LCQC refuses to add it.

**Decisions of 2026-12-23 (they override the text below where it differs).**
* The user wants the **full version built right away and thoroughly checked**.
* **Q2:** hand edits are marked inside LCQC only; the tab 9 PDF report and the certificate never mention them (no marks,
  footnote, block or overlay figure).
* **Q9:** splitting a peak (E1) and adding a peak (E2) are in v1.
* Other questions: the defaults below.
* **2026-12-24:** the text below has been brought in line with these decisions: every report part (the tab 9 marks,
  footnote, block and overlay figure E7) is replaced by "not on the PDF report or certificate; marked inside LCQC
  only"; split (4.10) and add (4.11) are designed as v1 actions; the base survey of 4.6 has been run and the
  invariant rules adjusted to its results.

---

Status: design for review, **revised 2026-12-23 after two critiques** (dispositions at the end) **and 2026-12-24**
(decisions above, E1/E2, base survey). PE0 and PE1 are built (2026-12-24; PE1's implementation notes in 4.13); PE2 is built (notes in 5.4a).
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
| How a peak is identified in the log | By its **apex retention time** (`rt_finmax` at full precision), not its number; plus the **kind of limit** (`start`, `end`, `drop`). A peak made by `split` or `add` is identified by its computed apex, stored resolved in the row's `rt_new` | Numbers change when a peak is deleted or the detection reruns; an edit never moves an existing apex (the part of a split peak that holds the original top keeps it). The kind stops an edit from changing meaning on a new detection (critique 2, 11) |
| Baseline model | **Limits move along the trace; baseline ends lie on the trace.** No free-y baseline in v1 | The whole integration chain anchors baselines on the signal at the limits: `.grp_base()` for heights (`R/peakfind_helpers.R:1586`) and FastChrom in `dtprep()` (`R/dtprep.R:85-86`, `R/fastchrom_bline.R`). A free-y baseline touches every downstream step (E4) |
| What can be edited in v1 | Move a group's start or end; move a drop line; **separate** two fused peaks (valley to valley); **join** two neighbouring groups; **merge** a peak into a neighbour (taller survives); **delete** a peak (leave baseline); **split** a peak at a drop line placed inside it (4.10); **add** a peak the detection missed, by a click near its top or by drawing its baseline, behind a noise test (4.11) | The user asked for moving baselines and deleting peaks; in a fused cluster "moving the baseline" means valley-to-valley or a common baseline, the two standard manual-integration fixes in CDS software (critique 2, 3). Split and add were moved into v1 by the user (Q9). They are the only actions that create an apex, inflection points and a type; these are computed by the detection's own marker functions on the stored chromatogram (4.10), never typed in by hand, and an added peak must pass a noise test |
| Delete vs merge vs exclude | Three separate commands, named differently. *Delete* = "this is not a peak". *Merge* = "these are one peak". *Exclude* (Manual Peak Filtering) = keep the integration, leave the peak out of the results. Deleting a fused peak asks which of the three is meant | Deleting inside a cluster silently changes the neighbours' baselines (critique 2, 9); CDS users look for "merge" as a pair command (critique 2, 4) |
| Clamp or refuse | The **editor clamps** a dragged limit to the allowed range and says where it held; the **package refuses** anything invalid. Both use one bounds helper | simdisR's split (`.pe_clamp`). The log always holds valid values; the engine never guesses |
| Which values are recomputed | `group`, `ptype`, `lb_type`, `rb_type` (via `grp_pks()`), the peak numbers, `rt_*`, and `pk_ht`, `top_pa`, `sn_ratio` of **every peak in a changed group** (any member's start or end changed, or the member set changed), with the detection's own measuring code (factored out of `peakfind()`); for the **new peaks** of `split` and `add` also `ind_dermax`, `ind_sigmax`, `ind_finmax`, `ind_linf`, `ind_rinf`, `ind_lups`, `ind_rups`, `inf_wd` and the type before grouping (4.10); `Peak_ID`, `Peak_IDsec`, `Peaks`, the plot, the information. Other groups are copied as they are | Same shape and same code as a detection; untouched groups keep their detection values bit-identical. Integration (tab 5) is recomputed downstream, and **can** change for untouched groups when the automatic critical width changes (4.5, 5.2) |
| Filters after an edit | The height/S/N/width/area filters and the target number of peaks are **not** applied again | The analyst's decision wins; re-filtering could silently undo it. Said in the information text |
| The editor UI | A **modal window** with its own plotly figure, a live peak table and a JS editor ported from simdisR (copied into LCQC, own namespace). Changes take effect on **Apply** | The tab 4 plot is a `ggplotly()` of a ggplot (T4:2034); its traces cannot be addressed reliably. A modal keeps the editing state apart and publishes once per round of edits |
| What the editor draws | The baselines, skim lines and areas of **tab 5's current integration settings** (method, skim, Dyson, critical width; the config defaults if tab 5 has not run), from `chrom_skim()` itself | What is seen is what tab 5 integrates (critiques 1, 7 and 2, 1) |
| Handles | All handles move **sideways only**, with LCQC's own pointer drag (no plotly shape editing) | The y of a limit is always the trace. simdisR needed its own drag for vertical lines (simdisR c13519d) |
| Method files | The edit log **never** enters `get_current_settings()` | It would change `lcqc_settings_hash()` and leak one chromatogram's edits into a reusable method |
| Marker in the database and Phase 3 | `method_match` stays **settings-only**. An edited analysis gets `analysis.n_peaks_edited`, the log's hash in the manifest, and a **blocking review flag `peak_edit`** whose detail includes the automatic verdict. Exclusions get a separate flag `peaks_excluded`, **non-blocking** unless large and unclaimed (Q3) | `method_match` answers "were the method's settings used"; a dedicated flag shows *what* was changed. Routine exclusions (solvent front, system peaks) must not cause flag fatigue (critiques 1, 10 and 2, 10) |
| PDF report and certificate | **Not on the PDF report or certificate; marked inside LCQC only** (tab 4 badge, peak-table column, "4*" on the app's plots, information lines, export sheet, database record and the `peak_edit` flag). The tab 9 report and the certificate print the analysis as recorded, with no mark, footnote, block or overlay figure | The user's decision of 2026-12-23 (Q2: "Do NOT include that in the report"). The record stays honest inside LCQC: the blocking flag with its automatic verdict must be acknowledged before a certificate can be requested (6.1); critique 2, 8 is superseded |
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
* **New peak**: a published peak without a base peak of its own: the part of a split peak that does **not** hold the
  original top, and an added peak. A new peak is always a changed peak. The part that holds the original top is a
  changed peak (it keeps its base peak's identity and number).
* **Markers**: the detection's per-point candidates (second-derivative minima and maxima, signal maxima, derivative
  zero crossings) from `peakmark()`/`markmerge()`. They are not stored in the result; split and add recompute them on
  a window of the stored chromatogram (4.10).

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
| *Split* tool: click inside a peak (or right-click a peak → *Split the peak here*) | `split`, target = the peak, `rt_to` = the drop line, `rt_new` = the new part's apex | The peak becomes two fused peaks sharing a drop line at `rt_to`; the part with the original top keeps it and its number; both parts get inflection points and a type computed as the detection does (4.10) |
| *Add a peak* tool: click near a top outside every peak | `add`, `how = "click"`, `rt_lo`/`rt_hi` = the valleys either side (held off the neighbours), `rt_new` = the apex | A new baseline-resolved peak in a group of its own, after the noise test (4.11) |
| *Draw a baseline* tool: drag from a peak's start to its end, outside every peak | `add`, `how = "draw"`, `rt_lo`/`rt_hi` = the drawn ends on the trace, `rt_new` = the apex | As above; an end dropped onto a neighbour's outer limit shares it, and the two fuse into one group (4.11) |
| Undo / Redo / Reset | — (the working log changes) | 5.4 |

### 2.2 Later options (not in v1), with what each needs

* **E4 Free-y baseline** (an end below the trace): baseline anchors read by `.grp_base()`, `dtprep()`/FastChrom and
  the skims. Large; touches every downstream step.
* **E5 Remove one edit from the middle of the list** (replay without it). Small.
* **E6 Edit in tab 5** (move a skim, change a peak's integration type). Out of scope.

(E3, join and separate, moved into v1 after the critiques; E1, split, and E2, add, moved into v1 by the user's
decision of 2026-12-23 (Q9), designed in 4.10 and 4.11; E7, an overlay figure in the PDF report, was dropped with
Q2: edits are not on the PDF report or certificate.)

## 3. Data model

### 3.1 The edit log

`lcqc_peak_edits(x = NULL)` returns an empty log or normalises one (types, column order, unknown actions or kinds
refused):

| Column | Type | Meaning |
|---|---|---|
| `action` | chr | `"set"`, `"join"`, `"separate"`, `"merge"`, `"delete"`, `"split"`, `"add"` |
| `rt_apex` | num | `rt_finmax` of the target peak **at full precision** (never a displayed, rounded time); NA for `add` (it has no target) |
| `limit` | chr | `"start"`, `"end"` or `"drop"` for `set`; `"end"` for `join`; `"drop"` for `separate`; NA for `merge`, `delete`, `split` and `add` |
| `rt_to` | num | `set`: the new time of that limit; `join`, `separate`: the resolved meeting/valley time; `split`: the time of the new drop line (snapped, resolved); NA otherwise |
| `how` | chr | `merge`: `"left"` or `"right"`, the side of the surviving neighbour; `add`: `"click"` or `"draw"` (record only: the limits are stored resolved); NA otherwise |
| `rt_lo`, `rt_hi` | num | `add`: the new peak's start and end (resolved: the valleys found for a click, or the drawn ends, snapped and held as in 4.11); NA otherwise |
| `rt_new` | num | `split`, `add`: the apex (`rt_finmax`, full precision) of the **new** peak, as computed when the row was made (4.10). Later rows address the new peak by it; a replay that computes another apex refuses the row (4.2). NA otherwise |
| `rt_from` | num | record only: the limit's time before the row (for the text) |
| `rt_apex_was` | num | record only: the apex time when the row was made, when a re-apply rewrote `rt_apex` (3.2); NA otherwise |
| `at` | chr | UTC time of the gesture, ISO 8601 (record only) |
| `by` | chr | Windows login (record only) |
| `reason` | chr | the reason given at Apply (5.4), the same for the rows of one Apply |

Rules:
* Rows apply in order. Times snap to the nearest row of `results$Chromatogram` (the editor sends times of data
  points, so replay finds the same index).
* Everything that decides the result is stored resolved (`how` of `merge`, `rt_to` of `join`/`separate`/`split`,
  `rt_lo`/`rt_hi` of `add`), so a later change of a rule never changes an old file's limits. The markers of a new peak
  (apex, inflection points, type) are recomputed on replay by the code of 4.10; `rt_new` pins the apex, so a change of
  that code shows as a refused row and the restore check of 3.4 catches it instead of a silently different result.
* Record-only columns (`rt_from`, `rt_apex_was`, `at`, `by`, `reason`) never influence the computation; a test
  changes them and checks `identical()` `$results` apart from `Peak_Edits$log`.
* The log is a data.frame of atomic columns: it serialises into `.lcqc`, JSON and the database without conversion.

**Compaction on Apply** (critique 2, 7). The full working history stays in the editor (undo); the log that is
applied is compacted: consecutive `set` rows on the same limit of the same peak keep only the last; a `set` row
whose `rt_to` equals the limit's position before it is dropped. `split` and `add` rows are never compacted (a later
`merge` or `delete` of the new peak is kept as its own row, so the record shows both). The compacted log must give
`identical()` `$results`
(asserted at Apply; if not, the uncompacted log is used and a warning is written to the R console, never to the
record). A compacted log with zero rows means **not edited**: the base is published.

### 3.2 Matching a row to a peak

`match = "exact"` (default; the app inside one detection, the restore check, the engine): the peak whose
`rt_finmax` lies within half the median sampling interval of `rt_apex`, and whose limit of the row's kind exists
(e.g. a `drop` row needs a right neighbour sharing the boundary). Otherwise refused. A `split` row also needs `rt_to`
inside the split bounds of that peak (4.3); an `add` row has no target: its range `[rt_lo, rt_hi]` must touch no
peak's interior (4.11). For both, the computed apex of the new peak must lie within half the median sampling
interval of `rt_new`.

`match = "extent"` (only when re-applying a log to a **new** detection, 5.7): the peak whose `[rt_starts, rt_ends]`
contains `rt_apex`; if two (a shared boundary), the one with the nearer apex. The row is **skipped** (reported, never
forced) when no peak contains it, when the limit kind differs in the new result (`end` row but the peak is now fused
on its right, `drop` row but it is no longer fused, …), or when its value lies outside the new bounds (never clamped
silently). When a row matches, its `rt_apex` is **rewritten** to the matched peak's `rt_finmax` (full precision) and
the old value kept in `rt_apex_was`; the returned log therefore replays with `"exact"` (critique 1, blocker 2; test:
re-apply, then replay the returned log with `"exact"` and get `identical()` `$results`).

`split` and `add` under `"extent"`: a `split` row matches like the others by `rt_apex`; it is **skipped** when
`rt_to` lies outside the new peak's split bounds, or when the new detection already has a limit within 2 points of
`rt_to` ("already split"). An `add` row is **skipped** when a peak of the new detection has its apex inside
`[rt_lo, rt_hi]` ("now detected as peak n") or when the range overlaps a peak's interior. When such a row applies,
the new peak's apex is recomputed on the new result and `rt_new` rewritten (the review list of 5.7 shows old and new
apex); later rows that addressed the old `rt_new` are matched by extent like every other row.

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
| `results$Marker_w` (new, PE0) | the `max_w` that `chrom_detect()` passed to `peakfind()`/`markmerge()` (`width_5_mean` of `chrom_width()`, `autowd[3]`, in data points; it is passed only when `ma_pts` or `ma_passes` is still `"auto"` there, in practice only with `smooth = c("none", "none")`; NA otherwise, as in the default runs) | in **every** new detection result; needed to recompute the markers of a split or added peak (4.10 step 2). For results made before PE0 it is NA, and `markmerge()` then uses its own default (10 points): split and add still work, and the information says the markers were recomputed without the detection's width. When not NA it can be large (116 points on `simlc1` without smoothing): the ±20-point window of 4.10 step 2 must be checked against the whole trace for such runs too (the test of 4.10) |
| `results$Detect_args` (new, PE0 review fix) | `list(plot_corr, asprat, sn_win, mpts, crosspts, smooth)` as the detection used them (evaluated; `smooth` after any replacement) | in **every** new detection result; read through `.detect_setting(res, nm)` (order: `Detect_args`, else a value written out in `results$call`, else `formals(chrom_detect)`), so a setting passed in a variable is not lost (4.10 step 2, 4.5 step 4, the plot) |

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
newly detected result is `results$Noise_h` and `results$Marker_w` (one number each, PE0) and `results$Detect_args`
(the settings used, PE0 review fix). Old files open
byte-for-byte as before (nothing is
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
    #        symbol or another expression is refused ("Pass the blank explicitly"); or a data.frame, or NULL.
    #        Every blank is prepared by .blank_prep(blank, vars = colnames(Chromatogram)[1:2]) before .pk_sn_h(), as
    #        chrom_detect() prepares it (its time and signal columns first, finite rows only)
    # plot: FALSE skips the plot (the editor previews without it); TRUE builds it only when det has a Chromatogram plot
    # -> the same structure; results$Peak_Edits = list(
    #      log  = <rows as applied; extent matching rewrites rt_apex, 3.2; + status, + resolved peak numbers>,
    #      map  = data.frame(old, new, fate = "kept" | "deleted" | "merged" | "split" | "added", into, area_share,
    #                        ht_ratio, valley_ratio, sn_own),
    #      info = <character lines>, noise_h_source = "stored" | "ratio" | "blank" | "none")
    #    map: one row per base peak, plus one row per added peak (old = NA, fate = "added"); a split base peak has
    #    fate "split", new = the part holding its top, into = the new part; sn_own = the own S/N of 4.11 for new peaks

lcqc_peak_edits(x = NULL)                                # empty or normalised log (3.1)
lcqc_peak_edit_bounds(det, rt_apex, limit = c("start", "end", "drop", "split"))
    # -> c(lo, hi): allowed retention-time range of that limit in the current result (4.3); the editor clamps with
    #    it, lcqc_peak_edit() validates with it (one rule, two users). "split": a 2 x 2 matrix, rows "left" and
    #    "right" (the drop line before or after the apex), NA where that side has no room
lcqc_peak_edit_candidate(det, rt_lo = NA, rt_hi = NA, rt_click = NA, blank = "auto")
    # an add before it is made (4.11): from a click (rt_click; the limits are searched) or from drawn ends
    # (rt_lo, rt_hi); -> list(ok, key, args, rt_lo, rt_hi, rt_new, sn_own, h_block, held) with the refusal key and
    # its args when not ok. The editor calls it for the preview; lcqc_peak_edit() runs the same test on replay
lcqc_peak_edit_text(log, lang = "en")                    # the log in words, one line per row
lcqc_peak_edit_summary(det)                              # counts from Peak_Edits$map against the base:
    # list(n_peaks = , moved = , merged = , deleted = , joined = , separated = , split = , added = );
    # n_peaks = 0 when not edited (an added peak and both parts of a split peak count in n_peaks)
lcqc_peak_renumber(x, old_to_new, to = NULL)             # peak numbers through a map; NA for a peak that is gone; with `to`,
                                                         # from one result to another of the same detection, by top (4.13)
                                                         # (a split peak maps to the part holding its top)
```

Internal helpers, factored out first (PE0) with the detection's output guarded bit-identical:
* `.pk_meas(sig, ht_sig, rtime, grp, bl, br, il, ir, apex)` from the closure in `peakfind()` (plus the ≤ 0 → NA rule
  at `R/peakfind.R:599-600`);
* `.detect_tables(data, peak_idres)` → `Peak_ID`, `Peak_IDsec`, `Peaks` (from `R/chrom_detect.R:746-764`);
* `.detect_plot(res, call)` → `plots$Chromatogram` (from `:774-781`); a setting given to it is used as given (a NULL
  `asprat` is a free aspect ratio); `vars` and `bline_method` come from the columns of `Chromatogram`, `plot_corr` and
  `asprat` from `.detect_setting()` (`results$Detect_args`, else the values written out in the call, else
  `formals(chrom_detect)`);
* `.detect_tables(data, peak_idres)` accepts the stored `Chromatogram` (its old `Peak_ID`, `Peak_IDsec` are dropped first);
* `.blank_prep(blank, vars)` (the blank as `chrom_detect()` prepares it) and `.detect_setting(res, nm)` (a setting of the
  detection) — PE0 review fixes;
* `.pk_meas(..., final = TRUE)` is what the result holds: PE1 must pass `final = TRUE` (the default `FALSE` is the
  candidate measurement of `peakfind()`).

New internal helpers for split and add (PE1; they call the detection's own functions, nothing is copied):
* `.pe_markers(res, lo, hi)` → the markers of `peakmark()`/`markmerge()` on rows `lo..hi` of the stored
  `Chromatogram` (4.10 step 1);
* `.pe_new_peak(res, s, e, keep_apex = NA, markers)` → one row of `Peak_Extents` columns for a new peak or a part with
  limits `s`, `e` (4.10 steps 2-6), or a refusal;
* `.pe_noise_block(res)` → the block noise of 4.11 (once per base, cached in the editor);
* `.pe_valleys(sig, a, look)` → the valley search of a click (4.11; the rule of simdisR's `.pe_valleys`, rewritten).

### 4.2 Validation and refusals

`lcqc_peak_edit()` checks the input once (`det` shape, no `Peak_Edits`, log columns and types, every time finite and
inside the Chromatogram's range) and then each row against the current state. A refusal is a condition of class
`c("lcqc_peak_edit_error", "lcqc_detect_error", "error", "condition")` with `key` (English template, also the i18n
key) and `args`, so the app translates it and formats the numbers. Keys:

| Key (English) | When |
|---|---|
| `No detected peak has its top at %s min.` | `rt_apex` matches no peak |
| `The peak at %s min is not the first peak of its group, so it has no start to move.` / `The peak at %s min is not the last peak of its group.` / `The peak at %s min is not fused with a next peak, so it has no boundary with it.` | the kind of limit does not exist for that peak (one key per kind, 4.13) |
| `The start of the peak at %s min must lie between %s and %s min.` (likewise end, boundary) | outside `lcqc_peak_edit_bounds()` |
| `A peak must keep at least 5 data points.` | safety net (covered by the bounds for changed peaks) |
| `The peak at %s min has no neighbour on the left to merge with.` (likewise right) | `merge` with no peak on that side |
| `The peak at %s min is not fused with its neighbour on the left: join the two groups first, then merge.` (likewise right) | `merge` with a neighbour in another group |
| `The peak at %s min is not lower than its neighbour; merge from the other peak.` | `merge` row whose target is the taller one (only on replay; the editor always resolves the lower peak) |
| `There is no next group to join.` / `The groups cannot be joined here: %s.` | `join` at the last group, or no valid meeting point |
| `The only remaining peak cannot be deleted.` | deleting the only peak |
| `These edits were made on another detection result. Run the detection again or discard the edits.` | `det` already has `Peak_Edits`, or the restored log fails its input checks |
| `Pass the blank explicitly.` | `blank = "auto"` and the call's blank is a symbol or expression |
| `The peak at %s min cannot be split at %s min: each part needs at least 5 data points, and the drop line must keep 2 points from the top.` | `split`: `rt_to` outside the split bounds of 4.3 |
| `The part of the peak at %s min from %s to %s min has no peak of its own.` | `split`: the new part has no second-derivative minimum below zero at least 2 points from its limits, or its apex is closer than 2 points to a limit (4.10 step 4) |
| `No peak top near %s min: zoom in and click closer to the top, or draw its baseline.` | `add` by click: no top found within the click tolerance (4.11) |
| `The peak at %s min lies too close to its neighbours to be added by a click: draw its baseline (an end may lie on a neighbour's outer limit).` | `add` by click: a top is found, but its limits cannot keep 2 points from it between the neighbours |
| `That top lies inside peak %s; use Split to separate it.` | `add`: the top found lies inside an existing peak |
| `The baseline drawn crosses peak %s; draw it outside the peaks.` | `add`: an end inside a peak, or a peak inside `[rt_lo, rt_hi]` (an end may only coincide with a neighbour's outer limit) |
| `The line drawn is too short: drag from the start to the end of the peak.` | `add` by drawing: fewer than 5 points between the ends |
| `There is no peak top between %s and %s min.` | `add` by drawing: the highest point lies at either end |
| `The signal at %s min does not rise clearly above the noise (S/N %s; at least %s is needed).` | `add`, and the new part of a `split`: the noise test of 4.11 fails (part 1, S/N) |
| `The signal at %s min does not stand out from the baseline wander around it.` | the same, part 2 (block noise) |
| `The signal between %s and %s min has no peak shape (no curvature of its own).` | the same, part 3 (no second-derivative minimum) |
| `The new peak at %s min is found at %s min in this LCQC version.` | `split`, `add` on replay: the computed apex is not at `rt_new` (a change of the marker code; the restore check of 3.4 then applies) |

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
| `split` of `P` (limits `s`, `e`), new part on the **left** | `s + 4` | `a_P − 2` |
| `split` of `P`, new part on the **right** | `a_P + 2` | `e − 4` |
| `add`: `rt_lo` | previous peak's end + 1 (or 1); with `how = "draw"` also exactly the previous group's end (the ends are then shared, 4.11) | `apex − 2` |
| `add`: `rt_hi` | `apex + 2` | next peak's start − 1 (or `n`); with `how = "draw"` also exactly the next group's start |

For `split`, `P`'s own inflection points do not limit the drop line: both parts get new ones (4.10). A split side
whose range is empty (`lo > hi`) has no room (NA in `lcqc_peak_edit_bounds()`); the editor greys *Split* on a peak
with no room on either side (its apex fewer than 6 points from both of its limits). The `split` and `add`
bounds are never widened by a current position (they create limits; there is none).

**Inflection points that the base itself places wrongly** (the base survey of 4.6 found 8 such peaks in 1 370): an
inflection point that lies on or beyond its own apex (`linf ≥ a`, `rinf ≤ a`) or on or outside its own peak's base
limits is **ignored** (treated as NA) by every rule of this section and by check 7 of 4.6, for that peak only. It
stays in the result unchanged (check 5). Without this, such a peak's start or end bound would come from a point on the
wrong side of the apex.

Then, for `start`, `end`, `drop`, `join` and `separate`, always: `lo = min(lo, cur)`, `hi = max(hi, cur)` with
`cur` the limit's current index (critique 1, 4), so a detection whose own peak violates the rules never leaves a
handle that cannot move or a `lo > hi`; the editor may move the limit toward the allowed side only. (The survey found
6 base limits whose range as written is empty and 3 whose current position lies outside it, all on GC-MS channels
with 2-5 points between a limit and the apex; the widening keeps them movable.) Each changed peak keeps at least 5
points (`end − start ≥ 4`) after the move, or, if its base peak had fewer (one base peak in the survey had 4), no
fewer than its base peak had. `ind_lups`, `ind_rups`, `ind_sigmax`, `ind_dermax` (plotting and diagnostics only)
that fall outside the new limits become NA instead of refusing the edit.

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
* **`split`** (detail in 4.10): the target `P` gets a drop line at `d` = `rt_to`'s index; the part holding `P`'s apex
  keeps `P`'s row (apex, `Compound`, number before renumbering) and the other part is a new row. The two share `d`
  (`ends = starts = d`), stay in `P`'s group and get the boundary type `"F"` at `d` (`"S"` when either part has no top
  of its own, as `find_shld()` types a shoulder boundary); `grp_pks()` then settles the types. `P`'s other limits and
  the rest of its group are unchanged.
* **`add`** (detail in 4.11): a new row with limits `rt_lo`, `rt_hi` and the markers of 4.10; both limits `"B"`, a
  group of its own, type `"B"`, unless a drawn end was put on a neighbour's outer limit: the two then share it and
  fuse into one group, as `join` does (boundary type `"F"`, or `"S"` without a top of its own). An add never moves
  another peak's limits.
* The `edit` column (4.5 step 6) and `map` record every action.

### 4.5 Recomputation after the rows are applied

Each `split` and `add` row computes the markers of its new peak (and, for `split`, of the part holding the
original top) **when the row is applied**, on the state left by the rows before it (4.10), so a later row sees them.
Then, in this order, on the working `Peak_Extents` (indices only until the end):
1. `grp_pks(ind_starts, ind_ends, reclass = ptype/lb_type/rb_type)` → `group` and types. A merge survivor first takes
   the absorbed outer limit's type; `separate` sets both new outer limits to `"B"`; `split` sets the shared limit to
   `"F"` or `"S"` and the parts' own types from 4.10; `add` sets `"B"` limits (or the shared type of a fused drawn
   end); `grp_pks()` then promotes and demotes exactly as after detection.
2. Peak numbers = row positions 1..n; `map` records base → published number, `fate`, `into`.
3. **Changed groups** (1, definitions; every group holding a new peak is one): every member's `pk_ht`, `top_pa`,
   `sn_ratio` by `.pk_meas()` on the same signals. Other groups are copied unchanged.
4. h for `sn_ratio`: without a blank, `results$Noise_h` when present (`noise_h_source = "stored"`); for results made
   before PE0, `2·pk_ht/sn_ratio` of the first base peak where both are finite (`"ratio"`; equal to h within
   floating-point error); if neither exists, h is NA, the S/N of changed peaks is NA, and the information says so
   (`"none"`; this is what `peakfind()` gives when its noise is NA). With a blank, `blank_noise()` per changed peak,
   with W½ from the inflection points or, when missing, the **new** extent, exactly as `R/peakfind.R:601-603`
   (`"blank"`).
5. `rt_*` from the indices.
6. A character column `edit`, added **only when edits exist**, as the last column: comma-joined values from
   `"moved"`, `"merged"`, `"joined"`, `"separated"`, `"split"` (both parts), `"added"`, `"recomputed"` (an unmoved
   member of a changed group whose height changed because the group baseline moved), or NA. Character, so the
   digest does not change for unedited analyses (AS:489-500).
7. `area_share` in `map` for every base peak (critique 1, 21): the trapezoid area of `Signal_<bl>` above the straight
   line between the group's start and end points (the `.grp_base()` line), clipped at 0, over the peak's base extent,
   divided by the sum over all base peaks. Used for deleted and merged peaks in the flag detail. For new peaks (split
   parts, added peaks) the same measure on the **published** limits, divided by the published total, goes into their
   `map` rows; the flag lists it for them.
8. `Chromatogram$Peak_ID`, `$Peak_IDsec` and `Peaks` by `.detect_tables()`.
9. Target Peaks: `candidates$merged_into` remapped through `map` (a candidate merged into a split peak points to the
   part holding its top); a new character column `candidates$edit` (`"deleted"`, `"merged"`, `"split"` or NA) for kept
   candidates that the analyst changed; added peaks get **no** candidate row; `summary` unchanged (it describes the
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
5. Kept peaks (fate `"kept"` or `"merged"` survivor) keep the base's `ind_finmax`, `ind_linf`, `ind_rinf`, `inf_wd`
   (through `map`). The part of a split peak that holds its top keeps `ind_finmax` only (its inflection points are
   recomputed, 4.10); new peaks have no base values.
6. `Target_Peaks$candidates$merged_into` is in 1..n or NA.

For **changed** peaks only (critique 1, 4; adjusted to the base survey below):
7. Checked **per limit**: a limit that moved (or is new) must satisfy the strict rule, a limit at its base position
   only what its base peak satisfied ("strict for changed, same as base for untouched"). Strict: `start ≤ finmax − 2`
   and `end ≥ finmax + 2` (the margin of 4.3); `start < linf < finmax` and `finmax < rinf < end` for the inflection
   points that are not NA and not ignored under 4.3 (an inflection point the base already places on the wrong side of
   the apex or outside its own limits is ignored for that peak).
8. At least 5 points; a changed peak whose base peak had fewer keeps at least as many as its base peak had.

For **new** peaks (split parts, added peaks; they have no base to fall back on):
7n. Check 7 strict on both limits; `ind_dermax` inside `(start, end)`; `ind_sigmax` NA or inside `(start, end)`;
    `ind_finmax` = `ind_sigmax` when that is not NA, else `ind_dermax` (as `peakfind()` sets it); `inf_wd` =
    `|rinf − linf|` (NA when either is NA).
8n. At least 5 points.
10. `split`, `add`: the computed apex of every new peak equals its row's `rt_new` (index of the nearest data point).

For **untouched** peaks (not in a changed group):
9. Every column equal to the base, apart from `peak`, `group` and the types (which may change only through a
   neighbour's group).

A failed invariant is a bug, not a user error: it stops with a plain message; the editor shows it and does not
commit the row; Apply is refused.

**Base survey** (PE1, first task; **done 2026-12-24**, R 4.5.1, working tree of that day, scripts kept outside the
repository). Checks 7-8 (as first written: strict for every peak, with `start ≤ a − 2`, `end ≥ a + 2`), the 4.3
bounds as first written, and checks 1-3 were run on the **unedited** `chrom_detect()` results (default settings, which
are the app's defaults; `plotset = "none"`) of:
* every chromatogram of `inst/extdata`, every channel (33 files, 42 channels: LabSolutions LC/GC/GC-MS ASCII with
  their m/z channels, the `.lcd`/`.gcd`/`.qgd` binaries, ANDI, delimited text, `exlc*.csv`, `simlc*.csv`), in Manual
  mode and in Target mode (`npeaks` = the vendor table's peak count where the file has one, capped at 100, else 5);
* the bench generator `bench/target_peaks_bench.R` `qc_mix()`, families F1-F6, seeds 1-20 (120 chromatograms), in
  Manual mode and in Target mode with `npeaks` = the true number of compounds.

324 detections (no error), 2 742 peaks (1 370 in the bundled examples, 1 372 in the bench), 607 shared limits.

| Check | Bundled examples, Manual (42 results, 983 peaks) | Bundled, Target (42, 387) | Bench, Manual (120, 706) | Bench, Target (120, 666) |
|---|---|---|---|---|
| 1-3 (indices, order, no overlap, groups, types as `grp_pks()` leaves them, `rt_*`, `Peak_ID`) | 0 | 0 | 0 | 0 |
| 7: inflection point on or beyond the apex, or outside the peak | 7 peaks in 4 results | 1 peak in 1 result | 0 | 0 |
| 7: a limit closer than 2 points to the apex (`start > a − 2` or `end < a + 2`) | 9 peaks in 4 results | 0 | 0 | 0 |
| 7: `start < finmax < end` itself | 0 | 0 | 0 | 0 |
| 8: fewer than 5 points | 1 peak (4 points) | 0 | 0 | 0 |
| a drop line inside a neighbour's inflection points | 0 of 346 shared limits | 0 of 68 | 0 of 112 | 0 of 81 |
| 4.3 bounds as written: range empty | 5 starts, 1 end | 0 | 0 | 0 |
| 4.3 bounds as written: current limit outside its range | 2 starts, 1 end | 0 | 0 | 0 |
| `ind_dermax` or `ind_lups`/`ind_rups` outside the peak | 1 peak | 0 | 0 | 0 |
| inflection point NA (left / right) | 47 / 38 | 20 / 25 | 5 / 1 | 5 / 2 |

Every violation is a baseline-resolved (`"BB"`) peak on a sparsely sampled GC-MS channel (`exgcms_shim1-3.txt`, the
single-ion channels 87.00 and 93.00 and once the TIC), 4-33 points wide, except one fused peak in the Target result of
`exgcms_shim2.txt` TIC. Examples (indices `start / linf / apex / rinf / end`):
* `exgcms_shim1.txt` 93.00, peak 5 (3,67 min): 112 / 118 / 118 / 121 / 122: the left inflection point **on** the apex
  (4 peaks like this; `exgcms_shim2.txt` 93.00 peak 12, 4,95 min: 242 / 244 / 246 / 246 / 247, the right one on the
  apex and the end 1 point after it);
* `exgcms_shim2.txt` 93.00, peak 33 (7,62 min): 502 / 507 / 513 / 510 / 534: the right inflection point left of the
  apex;
* `exgcms_shim2.txt` TIC, Target, peak 11 (F, 5,03 min): 250 / 258 / 254 / 260 / 265: the left inflection point right
  of the apex;
* `exgcms_shim3.txt` 87.00, peak 4 (3,62 min): 111 / NA / 113 / 108 / 114: 4 points, the right inflection point and
  the second-derivative minimum **before the start**;
* `exgcms_shim1.txt` 93.00, peaks 24, 27, 28, 61 (9,35-19,88 min): the start 1 point before the apex (a peak that
  rises in one step at about 1 point per second), so the start's range as written (`… ≤ a − 2`) is empty.

Not found, although expected when this section was written: drop lines inside a shoulder's inflection points (none of
607 shared limits) and kept Target peaks with fewer than 5 points (the Target ranking already requires 5).

**Rules adjusted to the survey** (the text above already holds them):
* check 7 is per limit: strict for a limit that moved or is new, "no worse than the base" for a limit at its base
  position; so a peak with a base violation can still have its other limit moved, and the violating limit can move
  only into the allowed range (4.3 widening);
* an inflection point that the base places on or beyond its apex, or outside its own limits, is ignored (as NA) by the
  bounds of 4.3 and by check 7 for that peak, and kept in the result (check 5);
* check 8 for a changed peak whose base had fewer than 5 points: no fewer than its base;
* new peaks (split parts, added peaks) are always strict (7n, 8n): there is no base to compare with;
* the margin of 2 points between a limit and the apex stays for moved and new limits (the 9 base peaks closer than
  that keep their position until moved);
* checks 1-3 hold for every peak of every result: they stay strict for every peak.

The survey becomes a test (8, "base survey"): it records the counts above on the bundled examples (and a small
bench subset) and fails only when a check of 1-3 fails on a base result, or when an edit next to one of the listed
peaks is refused by a rule it should not meet.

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
Peak at %s min split at %s min; the new peak has its top at %s min (type %s).
Peak added by hand at %s min (from %s to %s min, type %s, S/N %s).
The S/N ratio of %s edited peaks could not be measured (the noise of the detection is not known).
Deleting or merging peaks can change the automatic critical width of the integration (the smallest inflection-point width).
```
The base line "a total of N peaks were detected" (`R/peakfind.R:666`) is left as it was (it describes the
detection); the "After manual edits" line follows it. Times are written with the decimals of the sampling interval
(`.pe_tdig()`: the decimals of the median interval, at least 2; 3 at 0,002 min), as in the refusals (4.13); other numbers
with `.info_num()`. The T9 S/N note regex
(T9:646-652) matches none of them (test).

### 4.8 Determinism and identity

* Zero rows → `det` returned unchanged (`identical()`).
* Same `det` and log → `identical()` `$results` (no time, randomness or environment; record columns copied).
* **Each prefix of a log, applied from the base, equals the editor's state after that many gestures** (the test of
  critique 1, 15; `lcqc_peak_edit()` refuses an already-edited result, so "row by row" means prefixes from the base).

### 4.9 Speed

Each gesture calls `lcqc_peak_edit(base, log, plot = FALSE)`; the live table and baselines call `chrom_skim(…,
plotset = "none")` with tab 5's settings, throttled (300 ms after the last commit). PE1 and PE2 measure both on the
largest bundled example (`exgc_shim1.txt`, 90 000 points; its detection takes about 29 s in the survey of 4.6).
Targets: edit < 100 ms, skim < 500 ms; if the skim is slower, the table updates on a *Refresh* button and the
baselines come from `dtprep()` (pdrop) until refreshed, with the label saying so. The markers of 4.10 are computed on a
window of the peak only, so a split or add costs about as much as a move; the block noise of 4.11 is computed once per
base and cached.

### 4.10 Split a peak (E1)

**Purpose.** The detection sometimes reports two compounds as one peak (a rider on a tail, a shoulder it did not
split off, a critical pair below its resolution). The analyst places a drop line inside the peak; LCQC makes two fused
peaks and works out the top, inflection points and type of each part **with the detection's own marker functions**,
so the parts look as if the detection had found them. Nothing about a part is typed in by hand.

**Row.** `action = "split"`, `rt_apex` = the target's apex, `rt_to` = the drop line (snapped, 5.3), `rt_new` = the
new part's apex as computed when the row was made; `limit`, `how`, `rt_lo`, `rt_hi` NA; the record columns as usual.

**Behaviour of `lcqc_peak_edit()`** for a `split` row on target `P` (limits `s`, `e`, apex `a`, group `g`):
1. **Bounds.** `d` = the index of `rt_to`. It must lie in a split range of 4.3: `s + 4 ≤ d ≤ min(a − 2, e − 4)` (the
   new part on the left) or `max(a + 2, s + 4) ≤ d ≤ e − 4` (on the right), so that both parts keep at least 5 points.
   Otherwise refused (key of 4.2). Never clamped.
2. **Markers** (`.pe_markers(res, lo, hi)`), on the rows `w = max(1, s − 20) .. min(n, e + 20)` of the stored
   `Chromatogram` (20 points cover `mpts` and `crosspts` of the call, so the markers inside the peak are the same as on
   the whole trace; a test checks this on every peak of the survey):
   * `peakmark(sig = Signal_<bl>[w], fder = FDs[w], sder = SDs[w], FD_thres, SD_thres, sig_thres = -Inf, mpts =
     mpts[1], crosspts = crosspts[1])` and the same on `Smooth_<m>[w]`, `FDs_smooth[w]`, `SDs_smooth[w]` with `mpts[2]`,
     `crosspts[2]` (skipped when both smoothing methods are `"none"`, as in `chrom_detect()`), merged by
     `markmerge(…, max_w = results$Marker_w, minsim = 3)`; indices shifted back to the whole trace;
   * `FD_thres`, `SD_thres` = `results$Derivative_Limits` (the thresholds of the detection); `mpts`, `crosspts`,
     `smooth` by `.detect_setting()` (`results$Detect_args`; for results made before it, the values written out in
     `results$call`, missing ones from `formals(chrom_detect)`); `Marker_w` is the `max_w` the detection
     passed to `peakfind()` (stored from PE0; NA when it passed none);
   * the amplitude test is **off** (`sig_thres = -Inf`): the analyst has decided that a peak is there; the noise test
     of 4.11 (step 5 below) takes its place.
3. **Parts.** Left `[s, d]`, right `[d, e]`. The part holding `a` is the **kept part** (it keeps `P`'s row: `ind_finmax
   = a`, `Compound`, its number before renumbering, its candidate in Target results). The other is the **new part**.
4. **Each part `[p, q]`** gets, as `peakfind()` derives them (`.pe_new_peak()`):
   * `ind_dermax`: the compliant second-derivative minimum (`SD_minima`) in `[p + 2, q − 2]` with the lowest
     `SDs_smooth`; if there is none, the non-compliant one (`SD_minima_nc`) with `SDs_smooth < 0` (the fallback
     `peakfind()` uses for crossings). For the kept part, `P`'s own `ind_dermax` when it lies in `[p + 2, q − 2]`.
     None at all for the new part: refused ("has no peak of its own");
   * `ind_linf`, `ind_rinf`: `det_infs()` for this one marker with the part's limits as outer limits (the nearest
     second-derivative down-cross on the left and up-cross on the right, compliant first, then non-compliant), then
     `inf_refine()` with the part's limits (the 0,606-height rule above the part's own baseline `.pk_base()`). NA where
     none lies strictly inside the part (allowed, as for detected shoulders and round peaks);
   * `ind_sigmax`: `.own_max()` for this marker with `sig_maxima` of the markers, restricted to `[p + 2, q − 2]` (NA for
     a part without a top of its own);
   * `ind_finmax`: `ind_sigmax`, else `ind_dermax`; for the kept part always `a`;
   * `ind_lups`, `ind_rups`: `find_ups()` with the part's limits and `c(SD_maxima, SD_maxima_nc)`;
   * `inf_wd` = `|rinf − linf|`;
   * its type before grouping, by the rule of `ptype_class()` on the part alone: `"F"` with a top of its own
     (`ind_sigmax` not NA), else `"S"` when the nearest markers on both sides of `ind_dermax` are its inflection
     points, else `"R"`.
5. **Not noise.** The new part must pass the noise test of 4.11 (its height above the baseline of `P`'s group, as
   the detection measures it: S/N and block noise), with the same refusals: splitting noise off a peak is adding a
   noise peak. Noise wiggles inside a peak are kept out by step 4 (a compliant second-derivative minimum, 4.13).
6. **The drop line's type**: `"F"` when both parts have a top of their own, else `"S"` (a shoulder boundary, as
   `find_shld()` types it). `P`'s outer limit types are kept by the parts that hold them. `grp_pks()` then settles the
   types (4.5 step 1); the group's membership grows by one, its limits do not change.
7. **Identity.** The computed apex of the new part must lie within half the median sampling interval of `rt_new`
   (on replay; when the editor makes the row, `rt_new` is that apex). Then 4.5.

**Invariants.** The new part: 7n, 8n, 10 of 4.6. The kept part: check 7 strict on the new limit `d` and on its
recomputed inflection points; its untouched outer limit as its base. The group of `P` is a changed group (all its
members re-measured). `map`: `P`'s row gets `fate = "split"`, `new` = the kept part, `into` = the new part; peak-number
fields (5.5) follow the kept part. A later `merge` of the two parts gives back `P`'s limits (its markers are then those
of the survivor, the taller part).

**What it does not do.** It never moves `P`'s outer limits, never changes another group, and never splits a part that
has no curvature of its own. Splitting a fused peak into a baseline-resolved one is `separate`; splitting with a common
baseline is this.

### 4.11 Add a peak (E2)

**Purpose.** The detection missed a peak (below the amplitude or curvature thresholds, removed by a filter, or returned
to the baseline by the Target mode). The analyst adds it **outside every existing peak**, either by a click near its
top (its limits go to the valleys either side) or by drawing its baseline (simdisR's two gestures). A top inside an
existing peak is refused with a pointer to *Split*. An added peak must pass a **noise test**, so noise cannot be added
as a peak, and its markers come from 4.10, not from the analyst.

**Row.** `action = "add"`, `rt_apex = NA`, `how = "click"` or `"draw"` (record only), `rt_lo`, `rt_hi` = the new peak's
start and end (resolved), `rt_new` = its apex; the record columns as usual.

**Finding the peak** (`lcqc_peak_edit_candidate()`, called by the editor before the row is made; the replay checks the
stored limits with the same code):
* **By a click at `t`**: tolerance `tol` = max(5 sampling intervals, 1,5 % of the visible time span) (simdisR: 0,02 min
  or 1,5 %). Of the points of `Smooth_<m>` within `[t − tol, t + tol]` that lie outside every peak's `[start, end]`, the
  highest is the top `a`; a top at the edge of that window is a slope, not a top: "No peak top near %s min". The
  limits do **not** depend on the zoom (`tol` only finds the top; `.pe_click_limits()`, 4.13): on each side the walk
  from `a` outward stops where `Smooth_<m>` rises above the top or one point before a neighbouring peak (**held** off
  it, so a clicked peak is always a group of its own); the limit is the first point of the walk at or below `m +
  min(max(3·h_block, 0,05·(top − m)), (top − m)/2)` (`m` the lowest point of the walk) beyond which the signal does
  not fall further (the foot of the peak). The walk covers `B` points (the block size of `h_block`) or 3 widths at half
  height of this peak when that is more. Limits closer than 2 points to the top: "The peak at %s min lies too close
  to its neighbours to be added by a click…". Suggested tops (5.3) are offered as click targets.
* **By drawing** from `x0` to `x1`: the ends snap to the nearest data points and are put in order; their y is the
  trace (baseline ends follow the trace). An end within 6 px of a neighbour group's **outer** limit snaps onto it:
  that limit is then shared and the two fuse into one group (as `join`). Otherwise an end inside a peak, or a peak
  inside the drawn range, is refused ("The baseline drawn crosses peak %s"). Fewer than 5 points between the ends:
  "too short". The top `a` is the highest point of `Smooth_<m>` in `[x0 + 2, x1 − 2]`; at either end of that range:
  "There is no peak top between %s and %s min".
* In both cases a top `a` that lies inside an existing peak (only possible with an end snapped onto a neighbour) is
  refused: "That top lies inside peak %s; use Split to separate it."

**The noise test** (the same for a click, a drawing and the new part of a split; constants in the code, documented,
Q10). With `p`, `q` the limits and `a` the top, `H` = the peak's **height as the detection measures it**: the
baseline-corrected signal at `a` above the baseline of the group the peak belongs to right after the row (`.pk_meas()`,
`final = TRUE`; the group of the split peak; for an added peak its own group, or the fused group when an end lies on a
neighbour's outer limit), so that the S/N of the test is the S/N the peak table then shows (4.13). The peak passes
when all of:
1. **S/N**: `2H/h ≥ 3`, with `h` the detection's noise (`results$Noise_h`; the `"ratio"` fallback of 4.5 step 4; with a
   blank, `blank_noise()` at `a` with W½ from the new peak's inflection points, else 0,43 × its extent, as
   `peakfind()`). 3 is the detection limit and the Target mode's floor (`tp_minsn`). When `h` is unknown, this part is
   skipped and the information line of 4.7 says the S/N could not be measured;
2. **Baseline wander**: `Smooth_<m>[a]` above the same group baseline `≥ 3 × h_block`. `h_block` (`.pe_noise_block()`, simdisR's `.pe_noise` rule) is the noise at the
   scale of a peak: `Smooth_<m>` is cut into blocks of `B` points, each block's spread about its own straight line is
   measured (1,4826 × MAD of the residuals), and the 10th percentile of the blocks with at least 20 points is taken
   (fewer than 4 blocks: 1,4826 × MAD of the point-to-point differences / √2). simdisR uses blocks of 0,25 min (its
   time base); LCQC uses `B` = max(20, 5 × the median W½ of the detected peaks in points, W½ = 1,18 × `inf_wd`), so
   the blocks are about five peaks wide whatever the time base. Part 1 catches point noise; part 2 catches slow bumps of
   peak width, which the point-to-point `h` misses (simdisR measured a factor up to 20 on flat GC baselines);
3. **Shape**: a second-derivative minimum below zero in `[p + 2, q − 2]` (4.10 step 4): a step or a straight slope
   has no curvature of its own ("The signal between %s and %s min has no peak shape");
4. at least 5 points, and `p ≤ a − 2`, `q ≥ a + 2`.
The preview and the notice show this S/N ("S/N 7,4"), which is the table's; `map$sn_own` keeps it for the flag (6.1).

**Behaviour of `lcqc_peak_edit()`** for an `add` row: the range check (no peak interior inside `[rt_lo, rt_hi]`; an end
may coincide only with a neighbour's outer limit), the noise test, the markers of 4.10 steps 2 and 4 for `[p, q]`, the
identity check of 4.10 step 7, then a new row inserted in time order with: `lb_type = rb_type = "B"`, its own group,
type `"B"`; or, for a shared end, that limit's type `"F"` (`"S"` when the added peak or its neighbour has no top of its
own) and the type of 4.10 step 4, the two groups fused. `Compound` NA. No other peak's limits move; a fused neighbour's
group is a changed group (re-measured). `map`: a row with `old = NA`, `fate = "added"`, `area_share`, `sn_own`.

**Invariants.** 7n, 8n, 10 of 4.6; checks 1-3 for every peak (an added peak never overlaps).

**Target and filters.** An added peak gets no candidate row (the table describes the automatic selection); the
notice "Now n peaks; the target was N." appears as for deletions (5.8). The detection's filters are not applied to it
(4.5, "filters after an edit"); the noise test is the only gate.

**Why not by hand.** An added peak's apex, inflection points and type come from the same marker code as a detected
peak, its limits from a reproducible valley search or the analyst's drawing on the trace, and the noise test decides
whether it is a peak at all. The record keeps the limits, the apex and the own S/N; the `peak_edit` flag lists every
added peak with its area share and S/N (6.1).

### 4.12 Words for split and add (`www/i18n/peak_editor.json`; EN / RU / TR)

The refusal keys of 4.2 are the English texts; the editor shows them in the app language. `%s` are filled by the app
(times with the language's decimal mark, peak numbers).

| Key / use | English | Russian | Turkish |
|---|---|---|---|
| tool *Split* (title) | Split a peak: click inside it where the drop line should go (it snaps to the valley) | Разделить пик: щёлкните внутри пика там, где должна пройти линия раздела (она притягивается к впадине) | Piki böl: ayırma çizgisinin geleceği yere, pikin içine tıklayın (çizgi vadiye oturur) |
| tool *Add a peak* (title) | Add a peak: click near its top; its start and end go to the valleys either side | Добавить пик: щёлкните рядом с его вершиной; начало и конец ставятся в минимумах по обе стороны | Pik ekle: tepesinin yakınına tıklayın; başlangıcı ve bitişi iki yanındaki vadilere konur |
| tool *Draw a baseline* (title) | Draw a baseline: drag from where the peak starts to where it ends | Провести базовую линию: протяните от начала пика до его конца | Taban çizgisi çiz: pikin başladığı yerden bittiği yere sürükleyin |
| hint, Split mode | Click inside a peak where it should be split. Esc: back to selecting. | Щёлкните внутри пика в месте раздела. Esc: вернуться к выбору. | Pikin bölüneceği yere, içine tıklayın. Esc: seçime dön. |
| hint, Add mode | Click near the top of the peak to add (circles: tops that no peak holds). Esc: back to selecting. | Щёлкните рядом с вершиной добавляемого пика (кружки: вершины, не принадлежащие ни одному пику). Esc: вернуться к выбору. | Eklenecek pikin tepesinin yakınına tıklayın (daireler: hiçbir pike ait olmayan tepeler). Esc: seçime dön. |
| hint, Draw mode | Drag from the start to the end of the peak; the ends follow the trace. Esc: back to selecting. | Протяните от начала до конца пика; концы следуют за сигналом. Esc: вернуться к выбору. | Pikin başından sonuna sürükleyin; uçlar sinyal eğrisini izler. Esc: seçime dön. |
| menu | Split the peak here | Разделить пик здесь | Piki burada böl |
| menu (right-click outside the peaks) | Add a peak here | Добавить пик здесь | Buraya pik ekle |
| notice after a split | Peak %s split at %s min; the new peak %s has its top at %s min. | Пик %s разделён при %s мин; вершина нового пика %s — при %s мин. | %s numaralı pik %s dk'da bölündü; yeni %s numaralı pikin tepesi %s dk'da. |
| notice after an add | Peak %s added, top at %s min (S/N %s). | Добавлен пик %s, вершина при %s мин (S/N %s). | %s numaralı pik eklendi, tepe %s dk (S/N %s). |
| refusal (split bounds) | The peak at %s min cannot be split at %s min: each part needs at least 5 data points, and the drop line must keep 2 points from the top. | Пик при %s мин нельзя разделить при %s мин: в каждой части должно быть не менее 5 точек, а линия раздела должна отстоять от вершины не менее чем на 2 точки. | %s dk'daki pik %s dk'da bölünemez: her parçada en az 5 veri noktası olmalı ve ayırma çizgisi tepeden en az 2 nokta uzakta kalmalı. |
| refusal (split, no own peak) | The part of the peak at %s min from %s to %s min has no peak of its own. | Часть пика при %s мин от %s до %s мин не содержит собственного пика. | %s dk'daki pikin %s ile %s dk arasındaki parçasının kendine ait bir piki yok. |
| refusal (click) | No peak top near %s min: zoom in and click closer to the top, or draw its baseline. | Рядом с %s мин нет вершины пика: увеличьте масштаб и щёлкните ближе к вершине или проведите его базовую линию. | %s dk yakınında pik tepesi yok: yakınlaştırıp tepeye daha yakın tıklayın veya taban çizgisini çizin. |
| refusal (inside a peak) | That top lies inside peak %s; use Split to separate it. | Эта вершина лежит внутри пика %s; чтобы отделить её, используйте «Разделить». | Bu tepe %s numaralı pikin içinde; ayırmak için Böl'ü kullanın. |
| refusal (drawn over a peak) | The baseline drawn crosses peak %s; draw it outside the peaks. | Проведённая базовая линия пересекает пик %s; проведите её вне пиков. | Çizilen taban çizgisi %s numaralı pikten geçiyor; piklerin dışında çizin. |
| refusal (too short) | The line drawn is too short: drag from the start to the end of the peak. | Проведённая линия слишком коротка: протяните от начала до конца пика. | Çizilen çizgi çok kısa: pikin başından sonuna doğru sürükleyin. |
| refusal (no top drawn) | There is no peak top between %s and %s min. | Между %s и %s мин нет вершины пика. | %s ile %s dk arasında pik tepesi yok. |
| refusal (S/N) | The signal at %s min does not rise clearly above the noise (S/N %s; at least %s is needed). | Сигнал при %s мин не поднимается явно над шумом (S/N %s; нужно не менее %s). | %s dk'daki sinyal gürültünün belirgin biçimde üzerine çıkmıyor (S/N %s; en az %s gerekir). |
| refusal (wander) | The signal at %s min does not stand out from the baseline wander around it. | Сигнал при %s мин не выделяется на фоне колебаний базовой линии вокруг него. | %s dk'daki sinyal, çevresindeki taban çizgisi dalgalanmasından ayrışmıyor. |
| refusal (shape) | The signal between %s and %s min has no peak shape (no curvature of its own). | Сигнал между %s и %s мин не имеет формы пика (нет собственной кривизны). | %s ile %s dk arasındaki sinyalin pik şekli yok (kendine ait eğriliği yok). |
| refusal (replay) | The new peak at %s min is found at %s min in this LCQC version. | Новый пик при %s мин в этой версии LCQC находится при %s мин. | %s dk'daki yeni pik bu LCQC sürümünde %s dk'da bulunuyor. |
| "Edited" column values | split / added | разделён / добавлен | bölündü / eklendi |

### 4.13 PE1 implementation notes (2026-12-24)

Built in `R/peak_edit.R`, tested in `tests/testthat/test-peak-edit.R` (37 tests, 7 of them regression tests of the review of PE1; the base survey, the markers of every
survey peak and the speed run only with `LCQC_FULL_TESTS=true`). Where the build differs from the text above, this
section holds; the reasons were found while testing.

**Log and result**
* `lcqc_peak_edits()` also accepts a list of columns or a list of rows; it drops columns that are not log columns
  (`status`, `peak`, `text` of a returned log), so a returned log replays as it is. Its own errors use the new keys
  `The edit log is not valid.` and `Row %s of the edit log is not valid.` (the row number only; the English reason is
  the condition's `detail`, appended to the R message in brackets; a list of rows gives the row's place in the list)
  (the input check of `lcqc_peak_edit()` keeps "These edits were made on another
  detection result…" for an edited `det` and for times outside the chromatogram).
* Values that the package finds may be left `NA` in a row and are written into the returned log: `rt_to` of `join`
  (the meeting point) and `separate` (the current drop line), `rt_new` of `split` and `add`. The editor can therefore
  make a row and read the resolved values back from `Peak_Edits$log`.
* The returned log has three more columns: `status` (`"applied"`), `peak` (the number of the peak the row acted on
  **right after that row**: the target, the survivor of a merge, the part of a split peak with the top, the added peak;
  `NA` for a deletion; chosen so that each prefix of a log gives the same rows) and `text` (the row in words, the 4.7
  line). Refused rows with `on_fail = "skip"` are in `Peak_Edits$skipped` (the row plus `status`, `key`, `message`);
  when no row applies, `det` is returned unchanged with the attribute `peak_edit_skipped`. A refusal condition also
  carries `row` (the row number).
* `Peak_Edits` also holds `noise_h` (the h used) and `block_pts` (the block size of the block noise, from the base),
  so that `lcqc_peak_edit_candidate()` and the bounds on an edited result use the base's values.
* `map` also has one row per new part of a split peak (`old = NA`, `fate = "split"`, its number, published area
  share, `sn_own`), beside the base peak's row (`fate = "split"`, `new` = the part with the top, `into` = the new part).
  A split part or added peak that a later row removes keeps its row with `new = NA`. `into` follows later merges.
* The edited `Peak_Extents` has row names 1..n (a Target base carries its candidate numbers as row names).
* `edit` tags: `"moved"` only when a **run** of `set` rows (consecutive rows on the same limit of the same peak, as
  compaction groups them) ended elsewhere than it began and touched the peak, **and** a limit differs from its base
  peak; the other tags from the rows; `"recomputed"` for an untagged peak of a changed group whose height, area or S/N
  changed. A move and back, or a move to where the limit already was (also before a `separate` or `join`), therefore
  leaves no tag, and compaction drops those rows without a warning (review of PE1: such a row tagged the separated
  peak "moved", so compaction fell back to the full log with a console warning).
* New refusal keys besides the one above: `The groups cannot be joined at %s min: the meeting point must lie between
  %s and %s min.` (replaces the generic `…here: %s`), `The peaks at %s and %s min cannot be given separate baselines:
  the next peak starts too close to its top.`, `The boundary of the peak at %s min is not at %s min.` (a `separate`
  row whose drop line moved, exact replay), `The peak at %s min is already split near %s min.` and `The signal
  between %s and %s min is now detected as peak %s.` (re-application, 3.2). The words of 4.12 need these five too (PE3),
  and those added by the review of PE1 (below).
* **Refusal values are numbers only** (review of PE1): a refusal that differed by a word has a key per word, so RU and
  TR need no English fragments: `no_start`, `no_end`, `no_drop` (replace `The peak at %s min has no %s here.`; a
  `join` on a peak that is not the last of its group uses `no_end`), `no_nb_left`, `no_nb_right` (no neighbour at all
  on that side), `nb_sep_left`, `nb_sep_right` (`The peak at %s min is not fused with its neighbour on the left: join
  the two groups first, then merge.`; Chromeleon and Empower analysts expect to merge neighbours, so the message says
  how), `invalid`, `invalid_row` (above), `click_room` (`The peak at %s min lies too close to its neighbours to be
  added by a click: draw its baseline (an end may lie on a neighbour's outer limit).`; it was `click_top`, which told
  the user to zoom in). `last` reads `The only remaining peak cannot be deleted.` These need words in 4.12 (PE3).
* **Times in the lines and refusals** have the decimals of the sampling interval (`.pe_tdig()`: `ceiling(−log10(dt))`,
  at least 2, at most 8), so a move of 2 points reads "moved from 2.042 to 2.038 min", not "from 2.04 to 2.04". The
  values in `args` stay plain numbers; the condition's `tdigits` gives the decimals the message used, for the app.

**Rules**
* Split bounds: **both** parts keep at least 5 points (`.pe_split_idx()`: `s + 4 ≤ d ≤ min(a − 2, e − 4)` or
  `max(a + 2, s + 4) ≤ d ≤ e − 4`, in `lcqc_peak_edit()` and `lcqc_peak_edit_bounds()`). With only the new part's 5
  points, a peak whose start lay 1 point before its top (the base shape of 4.6 on exgcms_shim1) could be split 2 points
  after the top, leaving the part with the top 4 points: check 8 stopped with an internal error instead of a refusal
  (review of PE1).
* Bounds: "at least 5 points, or as many as its base peak had" is applied with the peak's **current** count
  (`min(4, end − start)`), so the editor (which only sees the current result) and the replay use one rule; it is never
  looser than the text. `lcqc_peak_edit_bounds()` also takes `limit = "join"` (attribute `meet`: the default meeting
  point). *Separate* is possible exactly when the `"drop"` range reaches past the current drop line (documented there;
  the editor greys it otherwise).
* Check 7 for a moved limit: the strict rule **or** a position between its base position and the strict range. The
  widening of 4.3 allows such positions (a base limit that breaks the rule may move toward the allowed side); "strict
  for every moved limit" would have made those moves fail the check. Check 9 ("untouched") applies to peaks whose whole
  group is unchanged.
* Merge: ties of height go to the left peak (the right one is the target). `ht_ratio` and `valley_ratio` are measured
  on the smoothed signal above the group baseline (`.grp_base`) before the merge. Internal helper
  `.peak_edit_merge_row(det, rt_apex, side)` makes the row from a click on either peak (both give the same row).
* Split: the new part needs a **compliant** second-derivative minimum of the detection (`SD_minima` of `markmerge`);
  the non-compliant fallback of 4.10 step 4 is kept for added peaks only. Inside a peak the second derivative is below
  zero everywhere between its inflection points, so with the fallback a wiggle of noise passed as a top: in testing,
  splits of a single Gaussian anywhere on its rising flank were accepted. A kept part without any second-derivative
  minimum of its own keeps its top as `ind_dermax`.
* **Noise test (changed by the review of PE1)**: the height `H` is the detection's own (`.pk_meas()`, final: the
  baseline-corrected signal at the top above the baseline of the peak's group, the group of the split peak or the
  added peak's group right after the row), and S/N = 2H/h with `.pk_sn_h()`, so the S/N of the test, the notice and
  `map$sn_own` **is** the S/N the table shows (identical; a peak whose table S/N would be 3.1 was refused with "S/N
  2.9" before). The wander test takes `Smooth_<m>` at the top above the same group baseline. First built with the
  height above the straight line between the part's own limits (for S and R parts, between its inflection points),
  which on a tail or a steep flank lies above or close to the rider: merging each fused pair of 15 detections and
  splitting it again at its drop line was refused for 27 of 72 pairs, 26 as noise, some with a detection S/N above 40
  (exgcms_shim1 channel 3 peak 14: 61,7 in the table, 0,32 in the test). Now 71 of 72 apply (the one refused has a
  table S/N of 2,9). Noise wiggles inside a peak stay out because the new part needs a compliant second-derivative
  minimum of the detection (above); the shoulder, rider and flank tests of section 8 pass unchanged.
* A part or added peak with no own height (H ≤ 0) is refused with "has no peak of its own" (split) or "has no peak
  shape" (add), not with a negative S/N. Refusal order of an add: (re-application: now detected), crosses, too short,
  no top, top inside a peak, no peak shape, top too near a limit, S/N, wander, top moved (`rt_new`).
* A click inside a peak is refused at once with `That top lies inside peak %s; use Split to separate it.`
* New peaks: an inflection point that does not lie between a limit and the top is set to `NA` (then 7n holds).
* Block noise: `stats::mad()` of the residuals (1,4826 × MAD once; simdisR's `.pe_noise` multiplies `stats::mad()`
  by 1,4826 again). The value is cached for the last signal (like `dtprep()`); `lcqc_peak_edit_candidate()` has no
  `h_block` argument. Its `span` argument is the visible time span (click tolerance, which only finds the top); it
  also returns `rt_top`, `how` and `row` (a one-row log to append).
* **Click limits (changed by the review of PE1)**: simdisR's rule (the lowest point within `look = 4·tol/dt` points)
  made the limits depend on the zoom: the same click on a peak of sigma 0,02 min gave widths of 0,08-0,42 min and
  areas from −30 % to +28 %. `.pe_click_limits()` (4.11) walks from the top to the foot of the peak instead: the first
  point at or below `m + min(max(3·h_block, 0,05·(top − m)), (top − m)/2)` beyond which the signal does not fall
  further, within `B` points or 3 widths at half height of the peak (constants `.PE_FOOT_K`, `.PE_FOOT_F`). The block
  noise alone (a 10th percentile) put the level so close to `m` that the limits went to the deepest noise dips, up to 6
  sigma away. On that peak the limits are now 2,7 and 3,1 sigma from the top at every zoom, area −1,4 %; `held` is
  TRUE when a limit is the point next to a neighbouring peak.
* Re-application (`match = "extent"`): "already split" is tested **before** the split bounds (a drop line within 2
  points of a limit never met the bounds, so the key could not occur).
* **Peak numbers from one Apply to the next** (5.5): `lcqc_peak_renumber(x, old_to_new, to)` with two results of the
  same detection matches peaks by their top index (an edit never moves the top of a peak it keeps), so split parts
  and added peaks, which have `old = NA` in the maps, are carried over too. A different chromatogram is an error.
* `.peak_edit_compact()` takes `blank` (as `lcqc_peak_edit()`), and a full or compacted log that is refused returns
  the log unchanged instead of stopping.
* Markers on a window (4.10 step 2): the window is padded by the peak's own width (at least 20 points), and it starts
  at an odd row: `markmerge()` places a merged marker at `round(mean())` of two indices and R rounds halves to even, so
  an odd offset moved markers by one point. On the base survey (983 peaks), minima, maxima and signal maxima are those
  of the whole trace for every peak; of the second-derivative crossings, 4 peaks have one whose compliance differs
  near the window's edge (a crossing is compliant when it is the nearest to a second-derivative minimum, and a minimum
  outside the window is not seen; 23 peaks with a 20-point pad, still 2 with twice the width). The full survey test
  asserts the first for every peak and the second for at least 99 % of them.

**Information and text**
* "Manual peak edits: %s." counts the applied rows. The join line's "share a baseline from %s min" is the joined
  group's start. The add line's type is the final one (`"B"` for a group of its own). The critical-width line is
  written after a delete, merge, split or add (split and add change the smallest inflection-point width too).
* `lcqc_peak_edit_text(x, lang = "en", det = NULL)`: English only (the lines are the 4.7 templates, which the app's
  information translator handles in PE3); a log without its `text` column needs `det` (it is replayed).

**Speed (4.9), measured** on `exgc_shim1.txt` (90 000 points, 197 peaks), CPU seconds per replay of
`lcqc_peak_edit(base, log, plot = FALSE)`, median of 5 after one warm-up call: move 0,03-0,04; delete 0,03-0,05;
merge 0,04-0,06; merge + split 0,06-0,10; delete + add 0,05-0,06; `lcqc_peak_edit_candidate()` 0,01-0,03. The first
call in a session also byte-compiles the functions under `devtools::load_all()` (about 0,15 s; an installed package
is compiled). To meet the target, the chromatogram and peak tables are rebuilt by `.pe_tables()` (only the two
`Peak_ID` columns are replaced and the tables of peaks with their base limits are taken from the base; a test asserts
`identical()` to `.detect_tables()`), and the base area shares are cached. `chrom_skim()` on the same result takes
2,3-4,4 s (pdrop; tskim and gskim about 5 s) and `dtprep()` about 2 s: far above the 0,5 s target, so the preview of
PE2 needs the fallback of 4.9 (table on *Refresh*, baselines from `dtprep()`/pdrop until refreshed) on such files.

**Not done in PE1** (belongs to later packages): the module/editor prefix test (PE2), the i18n of the new keys (PE3).
The recomputation test of section 8 checks the S/N ratios with a blank against `.pk_sn_h()` on the published limits;
it does not construct a changed peak without inflection points.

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
| 8 | suggested tops | circles at tops that no peak holds (Add mode only, 5.3); empty otherwise |
| 9 | gesture preview | the split line or the drawn baseline under the pointer (dashed); empty otherwise |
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
* **Split, Add, Draw** (4.10, 4.11; words in 4.12). The toolbar has four modes, `aria-pressed` on the active one:
  *Select* (default), *Split*, *Add a peak*, *Draw a baseline*. Esc, or a successful split or add, returns to *Select*
  (the new peak selected). The JS has the split bounds of every peak and the outer limits of every group in the
  payload (as simdisR's `.pe_bounds`), so it can show during the gesture whether it is allowed; the server decides.
  * *Split*: a dashed upright line follows the pointer inside a peak (grey where the peak has no room there). A click
    (moved < 3 px) sends `split` {x, px}; the server snaps the time to the nearest data point and, with *Snap drop
    lines to the valley* on, to a local minimum of the smoothed signal within ± 6 px when there is one (a valley:
    lower than both neighbouring points); on a shoulder's flank, with no valley, the line stays where clicked. Outside
    the split bounds the click is refused with the message (never clamped: a split held elsewhere would surprise).
    Also from the right-click menu of a peak: *Split the peak here* (at the x of the right-click).
  * *Add a peak*: on entering the mode the server sends the **suggested tops** (trace 8): Target candidates returned to
    the baseline or removed by a filter, and local maxima of the smoothed signal outside every peak that pass the noise
    test of 4.11; at most 200, computed once per base. A click sends `add` {x, xmin, xmax} (the visible span sets the
    tolerance). Also from the right-click menu outside the peaks: *Add a peak here*.
  * *Draw a baseline*: a drag from `x0` to `x1` draws a dashed line on the trace between the two points (its ends
    follow the trace); within 6 px of a group's outer limit the end sticks to it (the bar is highlighted: the new peak
    will share that limit and fuse with the group). Release sends `draw` {x0, x1, px0, px1}.
  * Each commits one row or is refused with one message (4.2, 4.12). Success: "Peak 5 added, top at 6,12 min
    (S/N 7,4)." or "Peak 4 split at 6,05 min; the new peak 5 has its top at 6,12 min."
  * **Warnings before committing**: splitting a peak that a linked Phase 3 method window claims names it ("Peak 4
    (caffeine) is claimed by a method window; after the split, the part with its top keeps it."); adding a peak in a
    window that has no peak names the window ("This peak lies in the window of <name>; LCQC will identify it as
    <name>."). Both ask for confirmation.
* **Messages** (critique 2, 13): clamps say "held at 6,31 min: the limit cannot enter the peak's upper part" (or "…
  the next peak"); the term "inflection point" is kept for the tooltip of that message.
* **Keys** (only while the modal is open and focus is not in a text field): Del (Delete, as above), Ctrl/Cmd+Z undo,
  Ctrl+Y and Ctrl/Cmd+Shift+Z redo, Esc leaves *Split*/*Add*/*Draw* mode or else clears the selection, ←/→ nudge
  the active handle by one point (Shift: 10).
  Consecutive nudges of the same handle within one second replace the last row. No Backspace (simdisR 0c31345).
* Toolbar: `role="toolbar"`, `aria-label`, translated `title`s naming the keys, `aria-pressed` on toggles;
  `:focus-visible` ring; cursor `ew-resize` over a handle, `crosshair` in *Split*, *Add* and *Draw* modes.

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
  `select`, `cmd` {name, side}, `mode` {name}, `split` {x, px}, `add` {x, xmin, xmax}, `draw` {x0, x1, px0, px1},
  `undo`, `redo`, `reset`, `snap` {on}, `nudge` {dir, big}, `auto` {on}); server → one custom message `pe-update {plot,
  seq, traces, shapes, annotations, table, sel, snap, mode, bounds}` applied with
  restyle/relayout; a `busy` counter; `pending` + `seq` for updates before the widget exists; old listeners detached
  before re-attaching (simdisR pitfalls 5-8).

### 5.4a PE2 implementation notes (2026-12-24)

Built in `inst/shiny-app/utils/peak_editor.R` (the module), `inst/shiny-app/www/js/lcqc-peak-editor.js`,
`inst/shiny-app/www/lcqc-peak-editor.css` (named after the app's `www/js/lcqc-core.js`, not `peak_editor.js`/`.css`) and
`inst/shiny-app/www/i18n/zz_peak_editor.json` (EN/RU/TR; `zz_` like the other later-added word files, not
`peak_editor.json`); tested in `tests/testthat/test-peak-editor-module.R` (`shiny::testServer()`); `setup-shiny.R` lists
the module for the syntax test. Not wired into tab 4 (PE3). Where the build differs from 5.1-5.4, this section holds.

**Module.** `.pe_server(id = "lcqc_pe", base, applied_log, integ_args, excluded, published, i18n, lang, on_apply, on_cancel,
on_redetect, read_only, reason_required, method_windows, tr_info, blank, notify, preview_delay = 300, fast_secs = 0.5, now,
login, file_name)`; `base`, `applied_log`, `integ_args`, `excluded`, `published`, `lang`, `read_only` and `reason_required`
may be reactives or values. It is created once; `open(log = NULL, unapplied = FALSE)` starts a round (working log = the
applied log, history = its prefixes; with `log` and `unapplied = TRUE` the re-applied log of 5.7, no history) and shows the
modal (`.pe_modal()`); it returns `list(open, close, is_open, log, result, selected, mode, seq, dialog, state)`.
`method_windows(det)` (PE4) returns `data.frame(name, lo, hi, peak)`: a window with `peak` claims it, one with `NA` claims
none. `tr_info(lines)` translates the edit lines (English 4.7 lines; PE3 passes the information translator). Every
computation is the package's: the bounds and split ranges come from the internals `lcqc:::.pe_bounds_idx()`,
`.pe_split_idx()` on one `.pe_ctx()` per view (all handles of 197 peaks on 90 000 points in 0.03 s), rows from
`lcqc_peak_edit_candidate()`, `.peak_edit_merge_row()`, compaction from `.peak_edit_compact()`.

**Protocol as built.** Message `lcqc-pe-update` {plot, seq, traces, shapes, sel, active, mode, snap, auto, ro, view
(peaks, groups, split ranges, handle bounds with `nx`/`pv`, the times of the group limits), ui (Apply label and state,
which commands are possible), dialog}. Events: `move` {handle, x (the pointer, not clamped), px (time of one pixel), join},
`select` {x | handle | peak | nothing}, `cmd` {name, side, x} (x: the right-click position; the peak there is selected
first; `add`/`split` from the menu), `mode` {name}, `split` {x, px}, `add` {x, xmin, xmax}, `draw` {x0, x1, px},
`undo`, `redo`, `reset`, `refresh`, `snap` {on}, `auto` {on}, `nudge` {dir, big}, `dlg` {choice}, `apply` {reason}
(the reason box's value travels with the click, so a reason typed just before is never lost), `cancel`, `redetect`.
Every event carries `seq` and `nonce`.

**Dialogs.** Shiny shows one modal at a time, so the fused-peak choice, the confirmations (Target, method window,
possible split peak) and "Discard your changes?" are a panel inside the editor (`output$dialog`), with buttons sending
`dlg`; while it is shown only `dlg`, `snap` and `auto` count, and Esc chooses Cancel.

**Decisions taken in the build.**
* Join by drag also from a start dragged onto the previous group's end (the `join` row is made on the previous group's
  last peak).
* A group's start and end bars are centred on the trace (±4 % of the y range); drop bars run from the baseline under them
  up to the trace (at least 8 %).
* Snap: a dropped drop line goes to the lowest point of the smoothed signal within ±6 px inside its bounds
  (`.pe_snap_drop()`); a split click to the lowest valley within ±6 px, else it stays (`.pe_snap_split()`); a drawn end
  within 6 px of a group's outer limit sticks to it (`.pe_draw_ends()`; also shown while drawing). Group starts and ends
  are never snapped.
* Delete: a peak alone on the baseline is deleted at once (after the Target or method-window warning); a fused peak
  opens the choice. The area changes shown come from the current preview (the full integration, or the straight
  baselines of the fast mode). "Merge" there merges with the taller fused neighbour by the taller-survives rule.
* Target warning: in a Target result every peak is a kept peak, so every delete or merge there asks first.
* Exclude (from the dialog) keeps the peak by its top time; on Apply it is passed to `on_apply(log, exclude)` as a number
  of the edited result; no log row.
* Apply: "Apply (n changes)", n = rows of the compacted working log that differ from the applied log (from the first that
  differs) plus exclusions chosen; disabled at 0. Those rows get the reason; rows kept from the applied log keep their own;
  `at`/`by` are set when the gesture is made. A refusal by `on_apply` keeps the editor open with its message.
* Nudges: ←/→ (Shift: 10 points) move the active handle; within one second, consecutive nudges of one handle replace the
  last row (no new undo step).
* Preview speed (4.9): the first `chrom_skim()` of a round slower than `fast_secs` (0.5 s) switches the round to straight
  group baselines (`.pe_quick()`: the `.grp_base()` line, trapezoid areas above it), with one notice, a caption and a
  *Refresh* button; otherwise the preview follows each edit 300 ms after the last one. Measured on `exgc_shim1.txt`
  (90 000 points, 197 peaks; busy machine): `chrom_skim()` 2.4-4.8 s (so fast mode), opening 2.6 s, the widget's first
  render 1.3 s (4.4 MB), one drag ≈ 0.5-0.8 s of server time including a 0.44 MB update. Shaded areas are thinned to about
  12 000 points in all and the coordinates of an update rounded; the signal goes once, min/max-thinned above 60 000 points.
* Shading: each peak from the trace down to its group baseline; the skim lines are drawn on top (a skimmed child is not
  shaded under its skim).
* The clamp notice says "Held at … min: the limit cannot enter the upper part of the peak / run into the neighbouring
  peak"; notifications have no tooltip, so "inflection point" is not shown.

**Words.** `zz_peak_editor.json` holds the editor's texts and **all 36 refusal keys** of `R/peak_edit.R` (the words of
4.12 and the keys added by PE1), so the refusal part of 5.9 is done; the information lines of 4.7 (`info_lines.json`,
`info_translator.R`) stay with PE3. Values are formatted by kind (a time: followed by "min", or joined to one by "and",
"to" or a dash; else a number), times with the refusal's `tdigits`, the decimal comma in RU and TR; a translation that
lost a `%s` falls back to English. The script has no words.

**Known until PE1's document step:** `test-shiny-functional.R` ("the app uses lcqc objects that are not exported…") fails
because `lcqc_peak_edit*` are not yet in NAMESPACE.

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
  `isolate` block: build `renumber` (old published number → new published number, `lcqc_peak_renumber(seq_len(n),
  old_published, to = res)`, matched by top so that split and added peaks carry over (4.13), NA for a peak that is gone); remap `excluded_peaks` with it (deleted or absorbed peaks drop out of the exclusions,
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
* *Implementation note (WP5 wave 4, 2026-12-25; found by the edited-file equivalence test):* dropping every pair with
  a gone member also dropped, after a merge, the pair "merged peak / next peak" that the engine computes (consecutive
  pairs, R5), so the app's Rs, p/v and alpha had one pair fewer than `lcqc_process(peak_edits =)` and the automatic
  verdict. Now a tab-8 list the app filled itself (every kept peak, or the neighbouring pairs of every kept peak, as
  after a detection) is filled again from the edited peaks; lists the user chose are remapped as above, with the
  notice. The old exclusions come from `lcqc_pe_renumber$excluded_before` (else the last exclusion set).

### 5.6 Displays outside the editor

* tab 4 info text: the lines of 4.7;
* tab 4 peak table (T4:2314): column "Edited" (translated values) when edits exist;
* tab 4 plot: the published plot; edited peaks labelled "4*" (critique 2, 14): `.detect_plot()` passes a label column
  to `chrom_plot()`; if `chrom_plot()` cannot label from a character column, PE3 adds an argument `lab = NULL`
  (default: no change in any existing call);
* the filter modal's chromatogram (T4:1749) shows the published peaks;
* Target Peaks table (T4:2410): "After manual edits: n peaks (target N)" when the counts differ;
* export of `pks` (`export_server.R:193`): a sheet "Peak edits" with `lcqc_peak_edit_text()` and the log;
* **tab 9 PDF report and certificates: not on the PDF report or certificate; marked inside LCQC only** (Q2, decided
  2026-12-23). The report and the certificate print the analysis as recorded (the edited peaks and their values),
  with no "M" mark, footnote, "Manual peak edits" block or overlay figure, and with no switch to show them. The tab 9
  preview inside LCQC follows the PDF. A regression test asserts that the report of an edited analysis contains none
  of the editor's words (8);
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
  4.2, the dialogs of 5.3 and 5.7, the "Edited" values, the badge, and the split and add words of 4.12 (EN/RU/TR
  given there). No report words: edits are not on the PDF report or certificate.
* `info_lines.json` and `info_translator.R` patterns for 4.7 (including "After manual edits").
* The JS has no words of its own (simdisR rule). Numbers in notices use the language's decimal mark.

### 5.10 PE3 build 1 implementation notes (2026-12-24)

Built in `server_modules/tab4_peak_detect_server.R` (top-level helpers `pe_t4_log()`, `pe_t4_n()`, `pe_t4_core()`,
`pe_t4_replays()`, `pe_t4_skip_text()`; in the server: `current_base`, `pending_edits`, `pe_flags$mismatch`, `publish()`,
`pe_request_detection()`, `pe_on_apply()`, `pe_review()`, `pe_open()`, `pe_restore_check()`), `ui_modules/tab4_peak_detect_ui.R`
(button *Edit peaks…*, output `edited_peaks_badge`), `utils/helper.R` (`lcqc_integ_args(input, config, ns)`), tab 5 (integrates
with it), `utils/session_state.R` (pattern `(^|-)lcqc_pe-`; `lcqc_after_restore()` / `lcqc_after_restore_run()`: checks run by
`finish()` after a restore whose results were put back, their notices added to its message), `server_modules/db_save_server.R`
(a refusing red warning while `session$userData$lcqc_pe$save_block()` is not NULL) and `zz_peak_editor.json`; tested in
`tests/testthat/test-peak-editor-tab4.R`. Where the build differs from 3.4, 5.1, 5.5, 5.7 and 5.8, this section holds.

* The publish observer is `observeEvent(peak_detection_outputs(), ignoreNULL = FALSE)` (it replaces the `observe()`); the
  module `.pe_server()` is created only when `utils/peak_editor.R` is loaded (the T4 file sources it; the test environments of
  the other tab-4 tests and the app harness do not, and then tab 4 behaves as before, without the editor).
* A detection started without the dialog (e.g. PE4's *Run all steps*) keeps the edits of the result before it as pending (with
  the notice of a failed detection) instead of dropping them; the dialog's answer is passed in `pe_mem$review` / `pe_mem$decided`.
* Review (5.7): the rows left out are shown in one notice (each refusal in the app language, its values read back from the
  English message with its key's template, `pe_t4_skip_text()`); the applied rows are the editor's edit list. When no row fits,
  a notice says so and the editor does not open. Cancel in the editor (after "Discard your changes?") leaves the new detection
  unedited; the pending log was already cleared.
* Restore: `peak_detect.unedited` is set before the restored detection is published (keys are restored in sorted order, then the
  observers run), kept in `pe_mem$unedited` and used once. The check (3.4 step 2) compares `$results` without the record columns
  of the log (`pe_t4_core()`). A failed check: notice in the restore message, red badge, `save_block`; *Edit peaks…* then opens
  the saved log as unapplied changes (Apply enabled), and Apply, a new detection or a cleared result lifts it. "Edited, base not
  available" also adds a notice to the restore message (the editor is read-only and offers *Detect again*, which goes through
  the dialog).
* Seams for PE4 and build 2: `session$userData$lcqc_pe` = `list(log, pending, base, mismatch, save_block` (reactives)`,
  request_detection, open, review(new, log), apply(log, exclude))`; `session$userData$lcqc_pe_method_windows(det)` (method
  windows for the editor's warnings, NULL until PE4 sets it); `session$userData$lcqc_pe_renumber` = `list(seq, map)` after an
  Apply (map: old published number → new, NA when gone), NULL after any other publish.
* A pending log is kept with the chromatogram it belongs to: another chromatogram in tab 1 clears it (also while the result is
  already NULL); the badge shows "N manual peak edits kept for the next detection".

### 5.11 PE3 build 2 implementation notes (2026-12-24)

Built in `R/chrom_plot.R` (argument `lab = NULL`), `R/chrom_detect.R` (`.detect_plot()` passes `lab = .detect_plot_lab()`),
`R/chrom_export.R` (`.export_peak_edits()`), `utils/info_translator.R` (`peak_edit_info_patterns`, `translate_peak_edit_line()`),
`www/i18n/info_lines.json` (the 13 lines of 4.7 in EN/RU/TR) and `translation.json`, `utils/helper.R` (`lcqc_pe_remap_list()`,
`lcqc_pe_remap_pairs()`, `lcqc_pe_remap_one()`), tabs 4, 8 and 9, `zz_peak_editor.json` and the tab 4 help (EN/RU/TR); tested in
`tests/testthat/test-peak-editor-displays.R`. Where the build differs from 5.5, 5.6 and 5.9, this section holds.

* **"4*"**: `chrom_plot()` labels from a character column only with warnings (`which_peaks` is checked with `as.numeric()` of the
  IDs), so it gained `lab = NULL` (one label per row of `ptab`; `which_peaks` and `hlt` still go by the IDs; NULL changes nothing).
  `.detect_plot_lab()` returns NULL for a result without edits (the plot of a detection is unchanged) and "k*" for peaks whose `edit`
  is set and not only `"recomputed"` (as the editor's labels). Only the plot of the peak markers (tab 4, and the export's
  *Peak_Detection_Overview* image) carries it; the integration plot that the PDF report prints is drawn by `chrom_skim()` with plain
  numbers. `man/chrom_plot.Rd` and `man/chrom_export.Rd` were edited by hand to match roxygen; `devtools::document()` should be run
  once NAMESPACE is free (no export changed).
* **Peak table**: the `edit` column becomes *Edited* (after *Excluded*), its tags translated one by one and joined with ", "
  (`pe_t4_edit_words()`), in the orange of the editor. **Target Peaks**: the line "After manual edits: n peaks (target N)" is the
  table's caption (`pe_t4_target_note()`). The information lines (4.7) are translated by `translate_peak_edit_line()`, values kept as
  written (as the other information lines).
* **Export**: `chrom_export()` writes, after the peak table of an edited `pks`, a section `MANUAL PEAK EDITS (FUNCTION
  'lcqc_peak_edit')` with the lines of `lcqc_peak_edit_text()` and the log (without its `text` column); nothing for a result without
  edits. (The export is one tab-separated file, so it is a section, not a sheet.)
* **Tabs 8 and 9 (5.5)**: `session$userData$lcqc_pe_renumber` also holds `excluded` (the exclusions Apply sets, new numbers). An
  observer of priority 100 in each tab carries the fields over (before the inputs that depend on the peaks are drawn again); tab 8's
  refill observer then clears the results but skips its refill once, and the observers of the excluded peaks of both tabs leave a
  change equal to `excluded` alone once (it is the renumbering, not a new exclusion). Tab 8: the four dead-time peaks
  (`*_t0_peak_index`, `*_ks_peak_index`; cleared with a notice when gone), the reference peak (`retf_ref_wanted()`), the retention
  factor list and the three pair lists (a pair with a gone or now excluded peak is dropped; one notice lists them). Tab 9:
  `peak_indices` with `pnms` and `pconcs` position by position; "all" stays "all". A value that is not a peak number of the old result
  is left as it is.
* **Not done, deliberately**: T9 resetting `peak_indices` to "all" on a new detection (5.5, "the existing gap closed") would change an
  analysis without edits, which this build must not; the database chip and the Save dialog line belong to PE4 (10). No certificate
  exists yet (Phase 3 WP4): the test of 8 covers the PDF report (an edited analysis with a moved limit, a split and an added peak gives
  the same text as the same peaks never edited, and none of the editor's words); the certificate test is WP4's.

### 5.12 PE3 review fixes (2026-12-24)

Two reviews of PE3 found eight defects; fixed in tab 4, tab 9, `utils/peak_editor.R` and `zz_peak_editor.json`, tested in
`test-peak-editor-tab4.R` and `test-peak-editor-displays.R` (tests "review 1, defect …" / "review 2, defect …"). Where this section
differs from 5.4, 5.5, 5.6, 5.7, 5.8, 5.10 and 5.11, it holds.

* **Review then Apply is one new detection** (5.5, 5.7). The review publishes the unedited new detection (tabs 8 and 9 take it as
  any detection: tab 8 refills its lists, the typed peak numbers stay); its Apply (`pe_mem$review_open`, set when the review opens
  the editor, cleared by any publish, by Cancel through `on_cancel` and by opening the editor afresh) is published **without** a
  peak-number map, as the same detection. A map from the unedited detection would have moved numbers that still name the peaks of
  the edited result before it. Every other Apply keeps its map.
* **Reasons**: Apply fills `reason` only where a row has none (as `at` and `by`); a re-applied or re-offered edit keeps its reason.
* **Restore check failed** (3.4 step 2): the editor opens the saved log as unapplied changes with `open(stale = TRUE)`: the round
  counts at least one change, so Apply after Reset publishes the unedited result and lifts the Save block.
* **Report selection "all"** (or empty) with names or concentrations: `lcqc_pe_renumber$excluded_before` (the exclusions before
  Apply) tells which peaks the names were for; they are carried over peak by peak (`t9_pe_remap_all()`); a peak that is gone loses
  them, a new peak (added or split off) gets empty ones, each with a notice; the same peaks in the same order leave the text as typed.
* **Target** (5.8): the Apply notice ("Number of peaks now: n; the target was N.") only when this Apply lowered the number of
  peaks below the target; the table's line ("Number of peaks after manual edits: n (target N)") only when the edited number differs
  from the detection's (`summary$n_kept`) and from the target. The candidate table gains the column *Edited* after *Status* for an
  edited result (deleted, merged, split; `target_candidate_edit_words`), the status stays the detection's.
* **Words**: no count before a plural noun in English ("Peaks edited by hand: N", "Manual peak edits kept for the next detection:
  N", "Apply (changes: N)", "… (N) …"); Russian "%s из %s" without a plural verb; Turkish "entegrasyon" and "Hariç Tut" as in the
  rest of the app. PE2's "Left out of the results on Apply: %s peaks." stays (its module test holds the words).
* **Left as they are**: tabs 6 and 7 refill their peak lists after Apply (they refill on every change of the peaks or exclusions
  already); a restore that puts back no results drops the saved edit log with all the results; notices name a gone peak by its
  number before the edits (it has no other number).

### 5.13 PE5 browser check (2026-12-24)

The app from the working tree (`pkgload::load_all()`, `inst/shiny-app`) in headless Chrome, driven by real mouse and key events,
on `exlc1.csv` (31 peaks, fused groups; manual mode) and `exlc3.csv` (Target Peaks, 6 of 25 candidates). Done in the browser:
drag of a group end, delete of a fused peak (the choice panel, *Leave as baseline*), merge (with the split-peak warning), split of
the merged peak at its old drop line (and a refused split with no top of its own), delete, add by a click, add by drawing (and a
refused drawing across a peak), add on noise (refused, in EN, RU and TR), Ctrl+Z / Ctrl+Y, Apply with a reason; the badge, the
*Edited* columns of the peak table and of the Target candidates, the "k*" labels of the tab 4 plot, the information lines, tab 5
on the edited peaks, the Target notice and caption, save and reopen of the `.lcqc` file (restore check passed, the applied edits
shown, Apply disabled), the editor's words, menu and dialog in RU and TR, and the tab 9 PDF report (no edit mark, plain numbers).

Fixed (`www/lcqc-peak-editor.css`, `utils/peak_editor.R`; test "PE5: …" in `test-peak-editor-displays.R`):
* The app runs Bootstrap 3, which has no `.modal-xl`: the editor's modal was 600 px wide (the figure cramped, the live table cut
  off). It is now 94 % of the window (at most 1500 px) from 768 px up; its footer is one flex line (reason box, *Cancel*, *Apply*).
* Bootstrap 3 has no `.dropdown-item`: the right-click menu's items stood in a row as plain buttons. They are now one per line.
* The dependency's version follows the later modification time of the script **and** the style, so a changed style reaches a
  browser that still holds the old one.
* *Delete* on a fused peak taller than its fused neighbours offered *Merge with peak k (the taller top survives)*, which kept the
  peak to delete and removed the neighbour (`exlc1.csv`, peak 19 with peak 18). The merge is now offered only when the peak to
  delete is the lower one (the rule of `.peak_edit_merge_row()`); otherwise *Leave as baseline* is the first, default choice
  (test "PE5: …" in `test-peak-editor-module.R`).

Seen and left (for the user to decide; none changes a result):
* *Add a peak* by a click: the walk of 4.11 stops only where the signal rises above the clicked top, so a click on the larger of
  two or three unclaimed neighbouring tops (`exlc3.csv`, 15,53 / 15,64 / 15,75 min) makes one peak over all of them, while the
  suggested tops show them as separate. *Draw a baseline* gives the intended peak. A stop at a valley between two suggested tops
  would change PE1's `.pe_click_limits()` and its tests.
* In a Target result the delete warning names an added peak "one of the peaks kept by the target number of peaks" (5.4a: every
  peak of a Target result counts as kept).

## 6. Database and Phase 3

### 6.1 Flags

* `lcqc_method_match()` unchanged (settings only).
* **`peak_edit`** (blocking, stage `processing`): raised when the published result holds `Peak_Edits` with
  `lcqc_peak_edit_summary()$n_peaks > 0` (from the result, so it survives a re-save by 1.3.0). Detail:
  `lcqc_peak_edit_text()`; for each deleted or merged peak its `area_share`; for each merge `ht_ratio`,
  `valley_ratio` and "possible split peak" when over the thresholds of 4.4; for each split the area shares of both
  parts; for each added peak its area share and own S/N (4.11); the reasons given at Apply; and the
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

Decided (Q2, 2026-12-23): **not on the PDF report or certificate; marked inside LCQC only.** The certificate and the
tab 9 PDF report print the values of the analysis as recorded and do not mention hand edits. The internal record is
the `peak_edit` flag with its detail, automatic verdict and acknowledged reason, the database columns and manifest hash
(6.2), the `.lcqc` file and the export sheet; a certificate cannot be requested before the flag is acknowledged.

### 6.5 Amendments to `design/phase3_certificates_spec.md` (to be made when this design is accepted)

1.2 DDL (two columns); 1.4 codes (two flags, `peaks_excluded` blocking rule); 1.5 manifest v2 fields (two counts,
`peak_edits_sha256`); 3.2 `lcqc_process(peak_edits = )`; 3.3 Run all steps confirmation (keep/discard, stop after
tab 4) and the equivalence test on an edited file; 4.3 flag table; 4.5 "what the record keeps"; 5.5 the four-eyes
rule for fail → pass through edits; 7.1 API list; 9 tests; `phase3_engine_inventory.md` 0.3 (tab 4 publishes the
edited result) and 13.8 (excluded peaks and edits).

*Made 2026-12-25 (PE4 built):* the amendments are in `design/phase3_certificates_spec.md` as dated implementation
notes at 1.2, 1.4, 1.5, 3.2 (signature), 3.3, 4.3 (three rows in the flag table), 4.5, 5.5, 7.1 and 9, and in
`phase3_engine_inventory.md` at 0.3 and 13.8 (wave-4 gate).

*Implementation note (PE4, 2026-12-25): deviations from 6.1-6.3 as built.*
* **Three flag codes** instead of one `peaks_excluded` with per-row blocking: `peak_edit` (blocking), `peaks_excluded`
  (information) and `peaks_excluded_unclaimed` (blocking: an excluded peak with an area share >= the version's
  `unassigned_max_pct` that no method window claims; never without a limit). The flag table has one blocking value per
  code. The flags are raised only with an evaluation (a linked version with specifications); re-evaluations carry them.
* **Area shares of excluded peaks** come from the detection's `top_pa` (share among all detected peaks), not from tab
  5's integration, which drops excluded peaks.
* **Bundle** `peak_edits = list(log, map, counts)`, not the log alone (the flag detail needs the map), plus
  `peaks_excluded_peaks`. The detail is stored in the new column `evaluation.flag_detail` (canonical JSON, hashed in the
  evaluation's `results_sha256`) and `analysis.peak_edits_sha256` hashes the log's computing columns.
* **Fail -> pass** may also come from exclusions or hand-picked pairs (the engine has neither): the detail's
  `with_exclusions` says so and the text names the excluded peaks too. The automatic verdict is cached per file and
  version and is "not available" for a version with deconvolution or when the run fails.
* **Four-eyes** (Q5) as written, with the acknowledgement's author taken from the evaluation's `evaluated_by` or the
  request's `requested_by` (unknown counts as the editor); logins compare case-insensitively and with or without the
  domain. Acknowledgements of the three flags never reach the certificate payload (Q2).
* Save dialog line, chip `Edited by hand (N)`, "edited" marks on the Analyses list and the column card, Run all steps
  keep/discard and *Recompute now*: built as in 5.5-5.7 (phase3 spec notes at 3.3, 6.2 and 6.5).

## 7. API summary

Package (exported): `lcqc_peak_edit()`, `lcqc_peak_edits()`, `lcqc_peak_edit_bounds()`,
`lcqc_peak_edit_candidate()`, `lcqc_peak_edit_text()`, `lcqc_peak_edit_summary()`, `lcqc_peak_renumber()`. Internal:
`.pk_meas()`, `.detect_tables()`, `.detect_plot()`, `.peak_edit_check()`, `.peak_edit_match()`, `.peak_edit_compact()`,
`.pe_markers()`, `.pe_new_peak()`, `.pe_noise_block()`, `.pe_valleys()`; PE1 also added `.peak_edit_merge_row()` (the
merge row from a click on either peak), `.pe_core()` (the part of a result the edits decide, for comparisons),
`.pe_add_eval()`, `.pe_noise_test()`, `.pe_tables()`, `.pe_base_area()` and the replay internals `.pe_state()`,
`.pe_ctx()`, `.pe_bounds_idx()`, `.pe_apply()`, `.pe_finish()` (4.13). Changed: `chrom_detect()` (adds `Noise_h`,
`Marker_w` and `Detect_args`; internal `.blank_prep()`, `.detect_setting()`),
possibly `chrom_plot()` (`lab = NULL`). App: `utils/peak_editor.R` (`.pe_ui()`, `.pe_server()`, `.pe_figure()`,
`.pe_payload()`, `.pe_view()`), `utils/lcqc_integ_args()`, `www/js/peak_editor.js`, `www/peak_editor.css`,
`www/i18n/peak_editor.json`; T4 wiring; T5 helper use; T8 and T9 remap; `lcqc_input_saved()` pattern;
`export_server.R` sheet; `utils/db_link.R` chip; Save dialog line. Nothing in the tab 9 report or the certificate.

## 8. Tests

**`test-peak-edit.R` (package):**
* no edits → `identical(det)`; an empty log after normalising → the same;
* every invariant of 4.6 after: start, end and drop moves, `join`, `separate`, `merge` both sides (clicked on the
  lower and on the taller peak, both resolve to the same row), `delete`, at the first and the last peak, on a
  single-peak result, on a 3-peak group (middle deleted, merged both ways), with `Compound` names, and on a Target
  result (`merged_into` remapped, `candidates$edit` set);
* the base survey of 4.6 (see below: counts recorded, checks 1-3 asserted);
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
* `lcqc_peak_renumber()` and `lcqc_peak_edit_summary()` on each action;
* **split** (4.10): on a synthetic chromatogram of two fused Gaussians that a high `det_bunch`/smoothing setting
  reports as one peak, a split at the valley gives two parts whose apex and inflection points equal those of
  `chrom_detect()` with settings that resolve the pair (within 1 point), types `"F"`/`"F"` and an `"F"` drop line; a
  shoulder (no valley) gives `"S"` for the part and the drop line; the kept part keeps its apex, `Compound`, candidate
  and its number in `lcqc_peak_renumber()`; the bounds at their edges (`s + 4`, `min(a − 2, e − 4)`, `max(a + 2, s + 4)`, `e − 4` accepted,
  one point beyond refused); a part without a second-derivative minimum refused; a noise part refused; a later merge
  of the two parts gives back the base limits; `rt_new` moved by 3 points is refused with the replay key;
* **markers on a window**: `.pe_markers()` on the window of 4.10 gives the same markers inside the peak as on the whole
  trace, for every peak of the base survey (bundled examples);
* **add** (4.11): a small isolated Gaussian (S/N about 10) that the detection misses with raised thresholds is added by
  a click (limits at the valleys, held one point off the neighbours) and by drawing; it is `"B"`, in a group of its own,
  its S/N equals `2H/h` of 4.5; a click on a flat baseline is refused by part 1 of the noise test; a slow bump of peak
  width (about 5 h high, white noise below it) passes part 1 and is refused by part 2; a straight slope is refused by
  part 3; a click inside a peak, a drawing over a peak and a drawing of 4 points are refused with their keys; a drawn
  end on a neighbour's outer limit fuses the two groups and re-measures the neighbour; nothing else changes
  (untouched groups bit-identical); on a Target result the added peak has no candidate row;
* re-apply with `match = "extent"`: an `add` row is skipped when the new detection finds the peak; a `split` row is
  skipped when the new detection already splits there; both rewrite `rt_new` when they apply;
* **base survey** (4.6): the counts of the table of 4.6 on the bundled examples (and F1-F6, seeds 1-3, of the bench);
  checks 1-3 must hold for every base peak; an edit of the other limit of each listed peak (and of its neighbours) is
  accepted, and a move of the violating limit toward its allowed range is accepted;

**Refactor guard (PE0):** `chrom_detect()` output `identical()` before and after factoring out `.pk_meas()`,
`.detect_tables()`, `.detect_plot()` (`$results` without the new `Noise_h`, `Marker_w` and `Detect_args`, and `names()` =
old names + these three;
the plot's layers and data) on every bundled example, the fixtures and `bench/target_peaks_bench.R`; the Target
snapshot unchanged; `Noise_h` equals `2·pk_ht/sn_ratio` within tolerance where both are finite.

**Module (`shiny::testServer(.pe_server, …)`)**, with `session$setInputs(ev = list(type = …, nonce = k))` and a notify
stub (simdisR pattern): drag with clamp and its single notice; join by dragging past the next group; separate; merge
from either peak; delete of a fused peak opens the choice and each choice gives its result (exclude adds to the
exclusions, no log row); split-peak and Target warnings; snap on drop lines only; refusal with one message and the
state sent back; undo, redo, reset and undoing the reset; nudge coalescing; opening with a saved log rebuilds the
history; read-only mode; Apply compacts, sets the reason, refuses without a reason when a database is connected;
Cancel returns nothing; **the preview baselines equal `chrom_skim()` with the settings passed** (pdrop auto, pdrop
manual width, tskim); modes: `mode` events switch and Esc returns to select; `split` snaps to the valley within ± 6 px
and stays put on a flank; a split outside the bounds gives one message and no row; `add` with the visible span as
tolerance; suggested tops computed once per base; `draw` sticking to a group's outer limit; each refusal of 4.12 in
the app language; the split and add warnings for method windows.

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
  after tab 4);
* **not on the PDF report or certificate**: the tab 9 PDF of an edited analysis (with a moved limit, a split and an
  added peak) has the same text as the PDF of an unedited analysis with the same peaks, apart from the values, and
  contains none of the words of `peak_editor.json` (no "M", "edited", "Manual peak edits"); the certificate likewise
  (PE4, Phase 3 WP4).

**Engine (Phase 3 WP2 equivalence):** `lcqc_process(peak_edits = )` on an app file with edits gives the file's
digest; reading the log from the bundle.

**Browser (guarded by `LCQC_BROWSER_TESTS`, `helper-browser.R`):** open the editor, drag a start handle with
synthetic pointer events, check the server log and the redrawn baseline; zoom kept after the update; click to select,
right-click menu, Del opens the fused-peak choice, Ctrl+Z undoes; Esc does not close the modal; keys ignored while
typing in the reason field; *Split* mode click inside a peak; *Draw a baseline* drag with synthetic pointer events;
*Add a peak* click on a suggested top. Each Chrome process closed in `on.exit()` (the leak noted in LCQC's memory).

## 9. Regressions to guard (nothing may change without edits)

* `chrom_detect()` output bit-identical apart from the added `Noise_h` and `Marker_w` (the refactor guard).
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
`.pk_meas()`, `.detect_tables()`, `.detect_plot()` factored out; `results$Noise_h` and `results$Marker_w` added;
refactor guard green. Review fixes (2026-12-24): `results$Detect_args` and `.detect_setting()`; `.blank_prep()`;
`.detect_tables()` on a stored `Chromatogram`; `.detect_plot()` uses given settings as given (`asprat = NULL`); a
`plot_corr` that is not TRUE or FALSE stops at the start; the guard also hashes each plot's aspect ratio, labels and layer
classes (variants and simlc1), holds four error cases and three more variants, and says when the plots were not compared.
**Acceptance:** the guard tests; no other change.

### PE1 — `R/peak_edit.R` — about 3 sessions
First the base survey of 4.6 (**done 2026-12-24**; results and adjusted rules in 4.6); then `lcqc_peak_edit()` with
all seven actions (`set`, `join`, `separate`, `merge`, `delete`, `split`, `add`), `lcqc_peak_edits()`, bounds (with
`"split"`), `lcqc_peak_edit_candidate()`, the marker helpers of 4.10 (`.pe_markers()`, `.pe_new_peak()`) and the noise
test of 4.11 (`.pe_noise_block()`, `.pe_valleys()`), text, summary, renumber, compaction, the invariant check with
the per-limit rule of 4.6, information lines, roxygen with examples; `test-peak-edit.R` including the survey test.
**Acceptance:** the package tests of 8 green; speed of 4.9 measured (also for a split and an add on the 90 000-point
example). **Built 2026-12-24** (`R/peak_edit.R`, `tests/testthat/test-peak-edit.R`; notes, deviations and the measured
speed in 4.13). NAMESPACE and man pages are generated by the last fix agent of PE1 (`devtools::document()`).

### PE2 — Editor module and JS — about 4 sessions
Port and adapt simdisR's module and JS (5.1-5.4): own drag, join by drag, select, commands and right-click menu,
fused-peak delete dialog, warnings, undo/redo/reset, nudge, drop-line snap, labels, zoom keeping, live table and
`chrom_skim()` preview with `lcqc_integ_args()`, automatic-integration toggle, reason field, read-only mode; the
**modes** *Split*, *Add a peak* and *Draw a baseline* with their previews, suggested tops, snapping onto a group's
outer limit, the split and add warnings and the words of 4.12; `testServer` tests. **Acceptance:** module tests green;
a manual check in the browser on two real chromatograms (one fused group, one Target result), including a split, an
add by click, an add by drawing and a refused add on noise. **Built 2026-12-24** (module tests green; notes and the
measured speed in 5.4a); the browser check waits for the tab 4 wiring (PE3) or a test harness page.

### PE3 — Tab 4 wiring and app follow-ups — about 2 sessions
Publishing (5.5), state keys, register getter and restore with its check (3.4), pending edits and the tabs 1-3 cases,
re-detection dialog (5.7), exclusions and peak-number remaps in T8/T9, `lcqc_input_saved()` pattern, T5 on
`lcqc_integ_args()`, displays (5.6) including the "4*" labels, export sheet, i18n (5.9). Nothing in the tab 9
report or the certificate (Q2); a test that the report of an edited analysis carries no edit mark. **Acceptance:** app
tests of 8; existing app tests unchanged.

### PE4 — Database and Phase 3 hooks — about 1-1.5 sessions
Bundle fields, 0002 columns, manifest v2 fields with `peak_edits_sha256`, the two flags with labels and the
`peaks_excluded` rule, automatic verdict in the `peak_edit` detail and the four-eyes rule, `lcqc_process(peak_edits =
)`, Save dialog line, chip, Run all steps keep/discard and the "Recompute now" button; the spec amendments of 6.5.
**Acceptance:** DB tests (record, migration, manifest, flags), the equivalence test on an edited file.
**Built 2026-12-25** with Phase 3 WP5: package side in wave 1 (12db991: `test-engine-peak-edits.R`,
`test-db-peak-edits.R`), Run all steps keep/discard and *Recompute now* in wave 1, the Save dialog line, chip and
marks in waves 2-3 (6ff70c3, 14ce174), the equivalence test on an edited file in wave 4; deviations in 6.5.

### PE5 — Browser check and review — about 0.5 session
The guarded browser test; a review pass over the diff.

**Total:** about 11-12 sessions (split and add add about one session each to PE1 and PE2; the report block left PE3).
Deferrable without harming safety: nudge keys, redo, the snap toggle (keep snap on), the automatic-integration toggle,
the suggested tops of *Add a peak* (clicking still works), the export sheet, the "Recompute now" button. Not
deferrable: the noise test of 4.11 and the marker computation of 4.10 (they are what makes split and add safe).

## 11. Risks

1. **A hand edit hides a problem** (an impurity deleted, a split peak merged, a limit moved to pass a spec).
   Mitigation: `peak_edit` blocking with area shares, split-peak warnings and the automatic verdict; four-eyes for
   fail → pass when the setting is on; edits marked everywhere inside LCQC (not on the PDF report or certificate,
   Q2); edits in the file, the record and the manifest hash;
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
11. **Size**: about 11-12 sessions against tight usage limits; the deferrable parts are listed in 10.
12. **Split and add invent peaks** (an analyst splits noise off a peak, adds a bump of the baseline, or makes a
    compound appear that is not there). Mitigation: markers computed by the detection's code, never typed in (4.10);
    the noise test with the detection's own `h` and a block noise at peak scale (4.11); no add inside a peak; both
    listed in the blocking flag with area share and S/N, and counted in `n_peaks_edited`; the automatic verdict shows
    what they changed (6.1).
13. **Markers of a new peak differ between LCQC versions** (a change in `peakmark()`, `inf_refine()`, …). Mitigation:
    `rt_new` pins the apex, the replay refuses a moved apex, and the restore check of 3.4 keeps the saved result and
    blocks the database Save until the analyst applies again.

## 12. Questions for the user (each has the default this design uses; none blocks a work package)

* **Q1. Release.** Default: 1.4.0, with Phase 3 (the columns and flags go into migration 0002, not yet released).
  Alternative: the package function and editor in a 1.3.x with the marker only in the file (and inside LCQC); a 1.3.x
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
* **Q10. Noise test of an added peak (and of the new part of a split).** Default: own S/N (2H/h with the detection's
  noise) of at least 3, the detection limit and the Target mode's floor, **and** an own height of at least 3 times the
  block noise at peak scale (simdisR's rule, 4.11); constants in the code. Alternatives: S/N 10 (quantitation limit);
  a setting per method. Affects PE1.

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
| 8 | PDF report too thin | Accepted on 2026-12-23 ("4 M" marks, footnote, a "Manual peak edits" block, overlay E7), then **superseded by the user's decision Q2**: not on the PDF report or certificate; marked inside LCQC only. The honesty it asked for is kept inside LCQC: the blocking `peak_edit` flag with the automatic verdict, the database record and hash, the badge, column, "4*" labels, information and export sheet (5.6, 6.1, 6.4) |
| 9 | Delete inside a group changes neighbours | **Accepted**: never automatic; a dialog with merge / baseline / exclude and the neighbours' area change (5.3) |
| 10 | Blocking exclusions cause flag fatigue | **Accepted** (same as critique 1, 10); asked separately as Q3 (6.1) |
| 11 | Re-apply can change an edit's meaning | **Accepted**: `limit` column; rows of another kind skipped; re-applied rows open in the editor as unapplied changes (3.1, 3.2, 5.7) |
| 12 | Snap biases group limits | **Accepted**: snap only for drop lines, ±6 px (5.3) |
| 13 | Baseline ends on the trace not explained; jargon | **Accepted**: hint line; clamp wording; "inflection point" only in the tooltip (5.1, 5.3) |
| 14 | CDS interaction habits | **Accepted**: right-click menu, automatic-integration toggle, "4*" in the tab 4 plot, Delete/Exclude note in both modals (5.1-5.3, 5.6) |
| 15 | Edits lost when a detection fails | **Accepted**: kept as pending with a notice (5.7) |
| 16 | Reason and acknowledgement merged | **Accepted**: reason per Apply, required with a database; used as the acknowledgement's default text (5.4, Q4) |
| 17 | S/N recovery fragile | **Accepted in part**: h is stored, but in `results$Noise_h` at detection (PE0), not computed later with `noise_calc()`: its inputs (candidate bounds and inflection widths, `R/peakfind.R:410`) are internal to `peakfind()` and not in the result. An all-NA base S/N means the detection's h was NA, so NA for edited peaks is the correct value. Tests use a tolerance on the ratio path (4.5, 8) |
