### Certificates and approvals

Every column ships with a test certificate. A certificate rests on an **automatic pass** of the column's test against
its specification (the method version's, or a one-off specification); a verdict set by hand or overridden is never
certified. A certificate is asked for (**Request certificate**), then approved by an active signatory (**Approve**).
Its number is reserved at the request; the PDF renditions are drawn at the approval.

#### Request certificate
**Checks**
: The dialog runs every rule before anything is written: the test the certificate rests on (current, recorded for
this column, the column's deciding test), the automatic verdict, the blocking flags, the column and its lot, the
method version, the test mix, the template and its languages, and no other certificate or pending request. Each rule
shows ✓ (fine), ⚠ (allowed, with a note) or ✗ (refused, with the reason). **Check again** runs them with what you
typed.

**Flags to acknowledge**
: A blocking flag that nobody acknowledged when the test was saved needs a reason here. For peaks edited by hand
the reason given at **Apply** is filled in, and the dialog shows the automatic verdict the test would have had
without the edits.

**Deviation**
: When the test's settings differ from its method version, or the test mix had expired, the certificate needs a
deviation reference (your own number, e.g. DV-0042) and a reason. It is then printed as a deviation.

**Reason**
: A column that was shipped or returned, or whose lot is blocked, needs a reason.

**Preview** gives the PDF as it would print, marked "Preview – not a certificate" and without a number.

**Request certificates (several columns)**
: From the Columns page: one row per listed column that passed and has no certificate, with its check. Columns that can be requested are requested together; the others stay
listed with the reason.

#### Approvals page
The pending requests, with the automatic verdict, the blocking flags and how many are acknowledged, any deviation,
who asked and how long ago, and the batch. Filter by batch number (B-000012, b12 or 12), lot and product. The count on
the page's tab is shown to active signatories.

**Approve**
: Select one or many requests. The dialog shows, for each, the verdict, the flags with their acknowledgements, the
specification results, any deviation, and whether your approval would be a **self-approval** (you asked for it or
saved a test it rests on). Self-approval is allowed and recorded, unless **always a second person** is switched on
(Settings > Certificates): then such requests are refused and stay pending. The approval runs in the background (the
status bar shows its progress); at the end the results are listed and **Download the certificates (zip)** gives the
PDFs with an index.

**Reject** (signatories) and **Withdraw** (the requester or a signatory)
: Close a request with a reason; the number of a new certificate lapses. A request whose test or template changed
after it was made cannot be approved: use **Withdraw and request again**.

Only active signatories approve or reject. Others see the list read-only and can withdraw their own requests.

#### After issue: reissue, void, add language
**Reissue**: the certificate was wrong but the test is right (a typo, the template, a retest). A new revision with the
same number is requested and approved like any request; its approval marks the old revision as superseded.

**Void**: the certificate must not exist (wrong column, wrong data). Its number stays used. For a shipped column the
dialog lists the shipments; record when and how the customer was notified.

**Retest**: a new injection, saved as a retest; then request (or reissue) from it.

**Add language**: another rendition of the same certificate, drawn from what was certified, with the same number and
verification code. No approval is needed.

#### Verify a certificate
A customer's certificate is checked by its **verification code** (printed on it) or its number in the search box, or
with **Verify a certificate PDF** (Trace page): the file is compared with every rendition this database issued.
"Genuine" means the file is an issued rendition. A re-saved, stamped or altered PDF is "not the issued copy": check
it by its verification code, which still finds the certificate. A superseded or void certificate says so.

Hand peak edits are never printed on a certificate or the PDF report; they stay in the database record.
