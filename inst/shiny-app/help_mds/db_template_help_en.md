### Certificate templates

A certificate template decides how your column test certificates look: which parts they show, in which order, with
which words, your company data and your logo. Each template has **versions**: a *draft* can be edited; an *approved*
version is frozen and is the one certificates are issued from; approving a new version *retires* the one approved
before. Certificates already issued keep the layout they were issued with.

#### The list
* **New template...** starts from the required blocks only (*Blank*), or from one of the starting layouts LCQC ships
  (*Compact*, one page; *Detailed*, with a page of statements; *Two languages side by side*). They hold placeholders
  only: replace the company name, address and contact data and add your logo before approving.
* **Import...** reads a *.lcqctemplate* file (made by *Export* on this or another computer) as a new draft, with its
  logo and images.
* On first use LCQC creates the draft **LCQC default** and makes it the default template. A banner reminds you until a
  template is approved: no certificate can be issued without an approved template.

#### The layout editor
* **Blocks** (left): the parts a certificate can have. Drag one into the layout, or click *Add* (it is placed after
  the selected block). Blocks that can appear only once are greyed out when present.
* **Layout** (middle): the blocks as cards, from top to bottom. Drag a card to move it, or select it and press
  **Alt+Up / Alt+Down** (or the arrow buttons). *Half width* lets two consecutive blocks share a row. Click a card to
  show its settings below the list: fields and columns (tick them and drag them into order), headings and texts per
  language (English is the fallback of every language), sizes, peak labels, column headings, statements, the source of
  a *Field* block (any stored attribute of the product, line, column, lot, method, instrument or test mixture), the
  picture of an *Image* block (PNG or JPEG; SVG and PDF are refused).
* **Preview** (right): the page exactly as it prints, redrawn half a second after each change, marked *PREVIEW - NOT
  A CERTIFICATE*. Choose the language, the page and the sample: the newest passing column that uses this template, any
  passing column, or the synthetic sample. Click a block on the page to select its card. *Open PDF* downloads every
  page.
* **Undo / Redo** (Ctrl+Z / Ctrl+Y) go back and forth through the last 50 changes. **Save draft** stores the draft;
  if someone changed it on another computer meanwhile, you are told so and your change is not saved.
* Leaving the editor with unsaved changes asks first.

#### Template settings
Company name and address per language (*Copy EN to RU and TR* as a start), phone, web site, e-mail, logo, colours,
font size, margins, footer contents and form number, the allowed and the default language, the lookup URL (with the
tokens {serial}, {part_number}, {lot}, {number}, {revision}, {verify}, {uid}; *Test with serial number* shows the
filled-in URL and warns when it is too long for the QR code), decimals of the peak table, what is printed about
deviations (the reference of a deviation, or nothing), the note on a retest after return, and the fixed words of the certificate (replace any standard word for this template).

#### Problems and approval
The *Problems* tab lists what is wrong with the layout (a required block missing, an unknown field, a text without
English, a bad URL...). Errors block the preview and the approval; warnings do not. **Approve...** approves the saved
draft (optionally with a reason); a template that still has the placeholder company data needs the extra confirmation.
**Retire...** (with a reason) stops a version from being used. **New version** makes an editable copy of an approved
or retired version. **Export** writes the shown version as a *.lcqctemplate* file to share it.
