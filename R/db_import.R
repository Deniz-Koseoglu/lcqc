#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#REGISTRY IMPORT from CSV or Excel (section 4.9 of design/phase2_database_spec.md): product lines, products, lots,
#columns, instruments and test mixes. Read a table (CSV sniffed for delimiter, decimal mark and encoding; Excel through
#readxl), map its headers (EN/RU/TR synonyms), check every row (dry run) and import the valid rows, 500 per
#transaction, with the source file archived and one 'database'/'import' event.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Fields of each import (in this order in templates) and the required ones.
.lcqc_import_fields <- list(
  lines = c("name", "serial_pattern", "lot_pattern", "pattern_policy", "notes"),
  products = c("part_number", "name", "line", "phase", "length_mm", "id_mm", "particle_um", "pore_A", "hardware",
               "default_method", "storage_solvent", "usp_class", "notes"),
  lots = c("lot_number", "kind", "parent_lot", "line", "material", "manufactured_on", "supplier", "supplier_lot",
           "status", "notes"),
  columns = c("serial", "product", "lot", "packed_on", "packing_station", "packed_by", "hardware_lot", "status",
              "order_ref", "shipped_on", "notes"),
  instruments = c("name", "model", "serial_no", "location", "match_text", "qualified_until", "qualification_ref",
                  "notes"),
  test_mixes = c("name", "lot_number", "expires_on", "composition", "notes")
)
.lcqc_import_required <- list(lines = "name", products = "part_number", lots = "lot_number",
                              columns = c("serial", "product"), instruments = "name",
                              test_mixes = c("name", "lot_number"))

#Header synonyms (English, Turkish, Russian), compared after .lcqc_header_key().
.lcqc_import_synonyms <- list(
  lines = list(
    name = c("name", "line", "product line", "line name", "ad", "ad\u0131", "hat", "\u00fcr\u00fcn hatt\u0131",
      "\u043d\u0430\u0437\u0432\u0430\u043d\u0438\u0435", "\u043b\u0438\u043d\u0435\u0439\u043a\u0430",
      "\u00fcr\u00fcn serisi", "\u043b\u0438\u043d\u0435\u0439\u043a\u0430 \u043f\u0440\u043e\u0434\u0443\u043a\u0446\u0438\u0438"),
    serial_pattern = c("serial pattern", "serial number pattern", "seri deseni", "seri no deseni",
      "\u0448\u0430\u0431\u043b\u043e\u043d \u0441\u0435\u0440\u0438\u0439\u043d\u043e\u0433\u043e \u043d\u043e\u043c\u0435\u0440\u0430",
      "seri numaras\u0131 \u015fablonu", "seri \u015fablonu"),
    lot_pattern = c("lot pattern", "lot number pattern", "lot deseni",
      "\u0448\u0430\u0431\u043b\u043e\u043d \u043f\u0430\u0440\u0442\u0438\u0438",
      "lot \u015fablonu", "\u0448\u0430\u0431\u043b\u043e\u043d \u043d\u043e\u043c\u0435\u0440\u0430 \u043f\u0430\u0440\u0442\u0438\u0438"),
    pattern_policy = c("pattern policy", "policy", "politika", "desen politikas\u0131",
      "\u043f\u043e\u043b\u0438\u0442\u0438\u043a\u0430",
      "\u015fablon kural\u0131", "\u043f\u0440\u0430\u0432\u0438\u043b\u043e \u0448\u0430\u0431\u043b\u043e\u043d\u0430"),
    notes = c("notes", "note", "comment", "comments", "notlar", "not", "a\u00e7\u0131klama",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u0435",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u044f",
      "\u043a\u043e\u043c\u043c\u0435\u043d\u0442\u0430\u0440\u0438\u0439")
  ),
  products = list(
    part_number = c("part number", "part no", "p/n", "pn", "part", "sku", "catalog number", "catalogue number",
      "cat no", "product code", "par\u00e7a numaras\u0131", "par\u00e7a no", "\u00fcr\u00fcn kodu", "katalog no",
      "\u0430\u0440\u0442\u0438\u043a\u0443\u043b",
      "\u043a\u0430\u0442\u0430\u043b\u043e\u0436\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440",
      "\u043a\u043e\u0434 \u043f\u0440\u043e\u0434\u0443\u043a\u0442\u0430"),
    name = c("name", "product name", "description", "ad", "\u00fcr\u00fcn ad\u0131", "tan\u0131m",
      "\u043d\u0430\u0437\u0432\u0430\u043d\u0438\u0435",
      "\u043d\u0430\u0438\u043c\u0435\u043d\u043e\u0432\u0430\u043d\u0438\u0435",
      "\u043e\u043f\u0438\u0441\u0430\u043d\u0438\u0435"),
    line = c("line", "product line", "hat", "\u00fcr\u00fcn hatt\u0131", "\u043b\u0438\u043d\u0435\u0439\u043a\u0430",
      "\u043f\u0440\u043e\u0434\u0443\u043a\u0442\u043e\u0432\u0430\u044f \u043b\u0438\u043d\u0435\u0439\u043a\u0430",
      "\u00fcr\u00fcn serisi", "\u043b\u0438\u043d\u0435\u0439\u043a\u0430 \u043f\u0440\u043e\u0434\u0443\u043a\u0446\u0438\u0438"),
    phase = c("phase", "stationary phase", "chemistry", "faz", "sabit faz", "\u0444\u0430\u0437\u0430",
      "\u043d\u0435\u043f\u043e\u0434\u0432\u0438\u0436\u043d\u0430\u044f \u0444\u0430\u0437\u0430"),
    length_mm = c("length", "length mm", "length (mm)", "l", "l mm", "uzunluk", "uzunluk mm",
      "\u0434\u043b\u0438\u043d\u0430", "\u0434\u043b\u0438\u043d\u0430 \u043c\u043c"),
    id_mm = c("id", "i.d.", "id mm", "i.d. (mm)", "inner diameter", "internal diameter", "i\u00e7 \u00e7ap",
      "\u0432\u043d\u0443\u0442\u0440\u0435\u043d\u043d\u0438\u0439 \u0434\u0438\u0430\u043c\u0435\u0442\u0440",
      "\u0432\u043d. \u0434\u0438\u0430\u043c\u0435\u0442\u0440"),
    particle_um = c("particle", "particle size", "dp", "dp um", "particle size (um)", "partik\u00fcl",
      "partik\u00fcl boyutu", "tanecik boyutu",
      "\u0440\u0430\u0437\u043c\u0435\u0440 \u0447\u0430\u0441\u0442\u0438\u0446"),
    pore_A = c("pore", "pore size", "pore a", "pore size (a)", "g\u00f6zenek", "g\u00f6zenek boyutu",
      "\u0440\u0430\u0437\u043c\u0435\u0440 \u043f\u043e\u0440"),
    hardware = c("hardware", "column hardware", "donan\u0131m", "\u043a\u043e\u0440\u043f\u0443\u0441"),
    default_method = c("method", "test method", "default method", "y\u00f6ntem", "test y\u00f6ntemi",
      "\u043c\u0435\u0442\u043e\u0434",
      "\u043c\u0435\u0442\u043e\u0434 \u0438\u0441\u043f\u044b\u0442\u0430\u043d\u0438\u044f"),
    storage_solvent = c("storage solvent", "shipping solvent", "shipment solvent", "storage",
      "saklama \u00e7\u00f6z\u00fcc\u00fcs\u00fc",
      "sevkiyat \u00e7\u00f6z\u00fcc\u00fcs\u00fc",
      "\u0440\u0430\u0441\u0442\u0432\u043e\u0440\u0438\u0442\u0435\u043b\u044c \u0434\u043b\u044f \u0445\u0440\u0430\u043d\u0435\u043d\u0438\u044f",
      "\u0440\u0430\u0441\u0442\u0432\u043e\u0440\u0438\u0442\u0435\u043b\u044c \u0445\u0440\u0430\u043d\u0435\u043d\u0438\u044f"),
    usp_class = c("usp class", "usp", "usp code", "usp designation", "usp l", "usp s\u0131n\u0131f\u0131", "usp kodu",
      "\u043a\u043b\u0430\u0441\u0441 usp", "\u043a\u043e\u0434 usp"),
    notes = c("notes", "note", "comment", "comments", "notlar", "not", "a\u00e7\u0131klama",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u0435",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u044f",
      "\u043a\u043e\u043c\u043c\u0435\u043d\u0442\u0430\u0440\u0438\u0439")
  ),
  lots = list(
    lot_number = c("lot", "lot number", "lot no", "lot #", "batch", "batch number", "batch no", "media lot", "parti",
      "parti no", "lot numaras\u0131", "lot no.", "\u043f\u0430\u0440\u0442\u0438\u044f",
      "\u043d\u043e\u043c\u0435\u0440 \u043f\u0430\u0440\u0442\u0438\u0438", "\u0441\u0435\u0440\u0438\u044f",
      "\u043d\u043e\u043c\u0435\u0440 \u0441\u0435\u0440\u0438\u0438"),
    kind = c("kind", "type", "lot type", "t\u00fcr", "tip", "\u0442\u0438\u043f",
      "lot t\u00fcr\u00fc", "\u0432\u0438\u0434 \u043f\u0430\u0440\u0442\u0438\u0438"),
    parent_lot = c("parent lot", "parent", "media lot of", "ana lot", "\u00fcst lot",
      "\u0440\u043e\u0434\u0438\u0442\u0435\u043b\u044c\u0441\u043a\u0430\u044f \u043f\u0430\u0440\u0442\u0438\u044f"),
    line = c("line", "product line", "hat", "\u00fcr\u00fcn hatt\u0131",
      "\u043b\u0438\u043d\u0435\u0439\u043a\u0430",
      "\u00fcr\u00fcn serisi", "\u043b\u0438\u043d\u0435\u0439\u043a\u0430 \u043f\u0440\u043e\u0434\u0443\u043a\u0446\u0438\u0438"),
    material = c("material", "media", "malzeme", "materyal", "\u043c\u0430\u0442\u0435\u0440\u0438\u0430\u043b",
      "\u0441\u043e\u0440\u0431\u0435\u043d\u0442"),
    manufactured_on = c("manufactured on", "manufacture date", "manufacturing date", "production date", "date",
      "\u00fcretim tarihi", "tarih",
      "\u0434\u0430\u0442\u0430 \u043f\u0440\u043e\u0438\u0437\u0432\u043e\u0434\u0441\u0442\u0432\u0430",
      "\u0434\u0430\u0442\u0430 \u0438\u0437\u0433\u043e\u0442\u043e\u0432\u043b\u0435\u043d\u0438\u044f",
      "\u0434\u0430\u0442\u0430"),
    supplier = c("supplier", "vendor", "tedarik\u00e7i", "\u043f\u043e\u0441\u0442\u0430\u0432\u0449\u0438\u043a"),
    supplier_lot = c("supplier lot", "vendor lot", "supplier batch", "tedarik\u00e7i lotu", "tedarik\u00e7i parti no",
      "\u043f\u0430\u0440\u0442\u0438\u044f \u043f\u043e\u0441\u0442\u0430\u0432\u0449\u0438\u043a\u0430"),
    status = c("status", "durum", "\u0441\u0442\u0430\u0442\u0443\u0441"),
    notes = c("notes", "note", "comment", "comments", "notlar", "not", "a\u00e7\u0131klama",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u0435",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u044f",
      "\u043a\u043e\u043c\u043c\u0435\u043d\u0442\u0430\u0440\u0438\u0439")
  ),
  columns = list(
    serial = c("serial", "serial number", "serial no", "serial #", "s/n", "sn", "column serial", "seri", "seri no",
      "seri numaras\u0131", "seri numara",
      "\u0441\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440",
      "\u0441\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u2116", "\u0441\u0435\u0440. \u043d\u043e\u043c\u0435\u0440",
      "\u0437\u0430\u0432\u043e\u0434\u0441\u043a\u043e\u0439 \u043d\u043e\u043c\u0435\u0440",
      "\u043d\u043e\u043c\u0435\u0440 \u043a\u043e\u043b\u043e\u043d\u043a\u0438"),
    product = c("product", "part number", "part no", "p/n", "pn", "sku", "catalog number", "cat no", "\u00fcr\u00fcn",
      "\u00fcr\u00fcn kodu", "par\u00e7a numaras\u0131", "par\u00e7a no",
      "\u043f\u0440\u043e\u0434\u0443\u043a\u0442", "\u0430\u0440\u0442\u0438\u043a\u0443\u043b",
      "\u043a\u0430\u0442\u0430\u043b\u043e\u0436\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440"),
    lot = c("lot", "lot number", "lot no", "batch", "batch number", "batch no", "media lot", "parti", "parti no",
      "lot numaras\u0131", "\u043f\u0430\u0440\u0442\u0438\u044f",
      "\u043d\u043e\u043c\u0435\u0440 \u043f\u0430\u0440\u0442\u0438\u0438", "\u0441\u0435\u0440\u0438\u044f"),
    packed_on = c("packed on", "packing date", "packed", "date packed", "pack date", "paketleme tarihi",
      "dolum tarihi", "doldurma tarihi", "\u0434\u0430\u0442\u0430 \u043d\u0430\u0431\u0438\u0432\u043a\u0438",
      "\u0434\u0430\u0442\u0430 \u0443\u043f\u0430\u043a\u043e\u0432\u043a\u0438",
      "\u0434\u0430\u0442\u0430 \u0437\u0430\u043f\u043e\u043b\u043d\u0435\u043d\u0438\u044f"),
    packing_station = c("station", "packing station", "istasyon", "paketleme istasyonu",
      "\u0441\u0442\u0430\u043d\u0446\u0438\u044f",
      "\u0441\u0442\u0430\u043d\u0446\u0438\u044f \u043d\u0430\u0431\u0438\u0432\u043a\u0438",
      "dolum istasyonu", "\u043f\u043e\u0441\u0442 \u043d\u0430\u0431\u0438\u0432\u043a\u0438"),
    packed_by = c("packed by", "packer", "paketleyen", "dolduran", "\u043d\u0430\u0431\u0438\u0432\u0449\u0438\u043a",
      "\u0443\u043f\u0430\u043a\u043e\u0432\u0430\u043b"),
    hardware_lot = c("hardware lot", "hardware batch", "body lot", "donan\u0131m lotu", "g\u00f6vde lotu",
      "\u043f\u0430\u0440\u0442\u0438\u044f \u043a\u043e\u0440\u043f\u0443\u0441\u043e\u0432",
      "\u043f\u0430\u0440\u0442\u0438\u044f \u043a\u043e\u0440\u043f\u0443\u0441\u0430"),
    status = c("status", "durum", "\u0441\u0442\u0430\u0442\u0443\u0441"),
    order_ref = c("order", "order ref", "order reference", "order number", "order no", "delivery", "delivery note",
      "sipari\u015f", "sipari\u015f no", "sipari\u015f numaras\u0131", "irsaliye", "\u0437\u0430\u043a\u0430\u0437",
      "\u043d\u043e\u043c\u0435\u0440 \u0437\u0430\u043a\u0430\u0437\u0430",
      "\u043d\u0430\u043a\u043b\u0430\u0434\u043d\u0430\u044f"),
    shipped_on = c("shipped on", "ship date", "shipping date", "date shipped", "sevk tarihi", "g\u00f6nderim tarihi",
      "\u0434\u0430\u0442\u0430 \u043e\u0442\u0433\u0440\u0443\u0437\u043a\u0438"),
    notes = c("notes", "note", "comment", "comments", "notlar", "not", "a\u00e7\u0131klama",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u0435",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u044f",
      "\u043a\u043e\u043c\u043c\u0435\u043d\u0442\u0430\u0440\u0438\u0439")
  ),
  instruments = list(
    name = c("name", "instrument", "instrument name", "system", "cihaz", "cihaz ad\u0131", "alet",
      "\u043f\u0440\u0438\u0431\u043e\u0440", "\u043d\u0430\u0437\u0432\u0430\u043d\u0438\u0435",
      "\u043d\u0430\u0438\u043c\u0435\u043d\u043e\u0432\u0430\u043d\u0438\u0435"),
    model = c("model", "\u043c\u043e\u0434\u0435\u043b\u044c"),
    serial_no = c("serial", "serial number", "serial no", "s/n", "seri no", "seri numaras\u0131",
      "\u0441\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440"),
    location = c("location", "room", "lab", "konum", "yer", "laboratuvar",
      "\u043c\u0435\u0441\u0442\u043e\u043f\u043e\u043b\u043e\u0436\u0435\u043d\u0438\u0435",
      "\u0440\u0430\u0441\u043f\u043e\u043b\u043e\u0436\u0435\u043d\u0438\u0435",
      "\u043f\u043e\u043c\u0435\u0449\u0435\u043d\u0438\u0435"),
    match_text = c("match text", "match", "names in files", "e\u015fle\u015fme", "e\u015fle\u015fme metni",
      "\u0442\u0435\u043a\u0441\u0442 \u0441\u043e\u043f\u043e\u0441\u0442\u0430\u0432\u043b\u0435\u043d\u0438\u044f",
      "\u0442\u0435\u043a\u0441\u0442 \u0434\u043b\u044f \u0440\u0430\u0441\u043f\u043e\u0437\u043d\u0430\u0432\u0430\u043d\u0438\u044f"),
    qualified_until = c("qualified until", "qualification valid until", "qualification until", "qualification due",
      "next qualification", "kalifikasyon ge\u00e7erlilik tarihi", "kalifikasyon biti\u015f tarihi",
      "\u043a\u0432\u0430\u043b\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u044f \u0434\u043e",
      "\u043a\u0432\u0430\u043b\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u044f \u0434\u0435\u0439\u0441\u0442\u0432\u0438\u0442\u0435\u043b\u044c\u043d\u0430 \u0434\u043e"),
    qualification_ref = c("qualification ref", "qualification reference", "qualification report", "oq/pq",
      "oq pq report", "oq/pq report", "kalifikasyon raporu", "kalifikasyon no",
      "\u043e\u0442\u0447\u0451\u0442 \u043e \u043a\u0432\u0430\u043b\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u0438",
      "\u043e\u0442\u0447\u0435\u0442 \u043e \u043a\u0432\u0430\u043b\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u0438"),
    notes = c("notes", "note", "comment", "comments", "notlar", "not", "a\u00e7\u0131klama",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u0435",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u044f",
      "\u043a\u043e\u043c\u043c\u0435\u043d\u0442\u0430\u0440\u0438\u0439")
  ),
  test_mixes = list(
    name = c("name", "test mix", "mix", "test mix name", "test kar\u0131\u015f\u0131m\u0131",
      "kar\u0131\u015f\u0131m", "ad",
      "\u0442\u0435\u0441\u0442\u043e\u0432\u0430\u044f \u0441\u043c\u0435\u0441\u044c",
      "\u0441\u043c\u0435\u0441\u044c", "\u043d\u0430\u0437\u0432\u0430\u043d\u0438\u0435"),
    lot_number = c("lot", "lot number", "lot no", "batch", "batch number", "parti", "parti no", "lot numaras\u0131",
      "\u043f\u0430\u0440\u0442\u0438\u044f", "\u043d\u043e\u043c\u0435\u0440 \u043f\u0430\u0440\u0442\u0438\u0438"),
    expires_on = c("expires", "expires on", "expiry", "expiry date", "expiration", "expiration date", "use by",
      "son kullanma tarihi", "skt", "\u0441\u0440\u043e\u043a \u0433\u043e\u0434\u043d\u043e\u0441\u0442\u0438",
      "\u0433\u043e\u0434\u0435\u043d \u0434\u043e"),
    composition = c("composition", "components", "bile\u015fim", "i\u00e7erik",
      "\u0441\u043e\u0441\u0442\u0430\u0432"),
    notes = c("notes", "note", "comment", "comments", "notlar", "not", "a\u00e7\u0131klama",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u0435",
      "\u043f\u0440\u0438\u043c\u0435\u0447\u0430\u043d\u0438\u044f",
      "\u043a\u043e\u043c\u043c\u0435\u043d\u0442\u0430\u0440\u0438\u0439")
  )
)

#Comparison key of a header: lcqc_key() without anything but letters and digits.
.lcqc_header_key <- function(x) {
  k <- lcqc_key(x)
  k <- stringi::stri_replace_all_regex(k, "[^\\p{L}\\p{N}]", "")
  k[!is.na(k) & !nzchar(k)] <- NA_character_
  k
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Reading tables
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Split one delimited line, honouring double quotes ("" inside quotes is a quote).
.lcqc_split_line <- function(line, sep) {
  if (!grepl("\"", line, fixed = TRUE)) {
    p <- strsplit(paste0(line, sep, "x"), sep, fixed = TRUE)[[1]]
    return(p[-length(p)])
  }
  ch <- strsplit(line, "")[[1]]
  out <- character()
  cur <- character()
  inq <- FALSE
  i <- 1L
  while (i <= length(ch)) {
    c1 <- ch[i]
    if (inq) {
      if (c1 == "\"") {
        if (i < length(ch) && ch[i + 1L] == "\"") {
          cur <- c(cur, "\"")
          i <- i + 1L
        } else {
          inq <- FALSE
        }
      } else {
        cur <- c(cur, c1)
      }
    } else if (c1 == "\"") {
      inq <- TRUE
    } else if (c1 == sep) {
      out <- c(out, paste(cur, collapse = ""))
      cur <- character()
    } else {
      cur <- c(cur, c1)
    }
    i <- i + 1L
  }
  c(out, paste(cur, collapse = ""))
}

#Number of fields of a line for a delimiter (outside quotes).
.lcqc_count_fields <- function(line, sep) length(.lcqc_split_line(line, sep))

#' @title Read a table for import
#'
#' @description Reads a CSV/text file or an Excel sheet into a \code{data.frame} of text, ready for
#' \code{\link{lcqc_db_import}}.
#'
#' @param file The path of a \code{.csv}, \code{.txt}, \code{.tsv}, \code{.xlsx} or \code{.xls} file.
#' @param sheet For Excel files: the sheet (number or name).
#' @param header_row The row that holds the column headers (rows above it are skipped).
#'
#' @return A \code{data.frame} with one \code{character} column per column of the file (empty cells are \code{NA}),
#' named as in the header row, with the attributes \code{delimiter} (\code{","}, \code{";"}, \code{"\\t"}, or
#' \code{NA} for Excel), \code{decimal} (\code{"."} or \code{","}), \code{encoding} and \code{file}.
#'
#' @details Text files are read as UTF-8 (with or without a byte-order mark) or, when not valid UTF-8, in the Windows
#' code page of the text (Western European, Turkish or Cyrillic are recognised), like the chromatogram readers. The
#' delimiter (comma, semicolon or tab) is the one that splits the header and the first rows into the same number of
#' fields; the decimal mark is a comma when numbers such as \code{4,6} appear and no numbers such as \code{4.6}, as
#' in Russian and Turkish Excel exports. Excel files need the suggested package \pkg{readxl}; all cells are read as
#' text, so Excel dates arrive as serial day numbers, which the import understands.
#'
#' @seealso \code{\link{lcqc_db_import}}, \code{\link{lcqc_import_mapping}}
#' @export
lcqc_read_table <- function(file, sheet = 1, header_row = 1) {
  if (is.null(file) || !file.exists(file)) stop("File not found: ", file, call. = FALSE)
  header_row <- max(1L, as.integer(header_row))
  ext <- tolower(tools::file_ext(file))
  if (ext %in% c("xlsx", "xls", "xlsm")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      .lcqc_abort("lcqc_db_no_driver", paste0("Reading Excel files needs the R package readxl: ",
                                              "install.packages(\"readxl\"), or save the sheet as CSV."),
                  install = "install.packages(\"readxl\")")
    }
    x <- readxl::read_excel(file, sheet = sheet, skip = header_row - 1L, col_types = "text", col_names = TRUE,
                            .name_repair = "minimal", trim_ws = TRUE)
    x <- as.data.frame(x, stringsAsFactors = FALSE, optional = TRUE)
    names(x) <- enc2utf8(names(x))
    for (j in seq_along(x)) x[[j]] <- enc2utf8(as.character(x[[j]]))
    dec <- "."
    delim <- NA_character_
    enc <- "UTF-8"
  } else {
    lines <- .read_text_lines(file, "auto")
    enc <- attr(lines, "encoding")
    lines <- lines[seq_along(lines) >= header_row]
    lines <- lines[nzchar(trimws(lines))]
    if (!length(lines)) stop("The file has no header row.", call. = FALSE)
    probe <- utils::head(lines, 20L)
    score <- vapply(c(",", ";", "\t"), function(s) {
      n <- vapply(probe, .lcqc_count_fields, integer(1), sep = s)
      if (n[1] < 2L) return(0)
      sum(n == n[1]) + n[1] / 100
    }, numeric(1))
    delim <- if (all(score == 0)) "," else c(",", ";", "\t")[which.max(score)]
    rows <- lapply(lines, .lcqc_split_line, sep = delim)
    hdr <- trimws(rows[[1]])
    body <- rows[-1]
    n <- length(hdr)
    m <- matrix(NA_character_, nrow = length(body), ncol = n)
    for (i in seq_along(body)) {
      v <- body[[i]]
      v <- v[seq_len(min(length(v), n))]
      m[i, seq_along(v)] <- v
    }
    x <- as.data.frame(m, stringsAsFactors = FALSE)
    names(x) <- hdr
    for (j in seq_along(x)) {
      v <- trimws(x[[j]])
      v[!is.na(v) & !nzchar(v)] <- NA_character_
      Encoding(v) <- "UTF-8"
      x[[j]] <- v
    }
    vals <- unlist(x, use.names = FALSE)
    vals <- vals[!is.na(vals)]
    n_comma <- sum(grepl("^-?[0-9]+,[0-9]+$", vals))
    n_dot <- sum(grepl("^-?[0-9]+\\.[0-9]+$", vals))
    dec <- if (delim != "," && n_comma > 0 && n_dot == 0) "," else "."
  }
  x <- x[rowSums(!is.na(x)) > 0, , drop = FALSE]
  rownames(x) <- NULL
  structure(x, delimiter = delim, decimal = dec, encoding = enc, file = .lcqc_db_norm_path(file))
}

#' @title Map the columns of an import table to LCQC fields
#'
#' @description Matches the column headers of a table to the fields of an import automatically, using English,
#' Turkish and Russian synonyms (for example \emph{Serial}, \emph{S/N}, \emph{Seri No} or the Russian for serial number
#' for the serial number of a column).
#'
#' @param names The column headers of the table (\code{names(data)}).
#' @param what What is imported: \code{"lines"}, \code{"products"}, \code{"lots"}, \code{"columns"},
#' \code{"instruments"} or \code{"test_mixes"}.
#'
#' @return A named \code{character} vector: one element per field of \code{what} (the names), holding the matched
#' header, or \code{NA}. Each header is used for one field at most.
#'
#' @details Headers and synonyms are compared by their key: letter case, Unicode form, dashes, spaces and punctuation
#' ignored (so \code{"Part No."}, \code{"part_no"} and \code{"PART-NO"} match). The field names themselves are
#' synonyms too. The mapping can be changed before it is given to \code{\link{lcqc_db_import}}.
#'
#' @seealso \code{\link{lcqc_import_template}}
#' @export
lcqc_import_mapping <- function(names, what = c("lines", "products", "lots", "columns", "instruments", "test_mixes")) {
  what <- match.arg(what)
  fields <- .lcqc_import_fields[[what]]
  hk <- .lcqc_header_key(as.character(names))
  out <- stats::setNames(rep(NA_character_, length(fields)), fields)
  used <- rep(FALSE, length(hk))
  syn <- .lcqc_import_synonyms[[what]]
  for (f in fields) {
    keys <- unique(.lcqc_header_key(c(f, syn[[f]])))
    for (k in keys) {
      hit <- which(!used & !is.na(hk) & hk == k)
      if (length(hit)) {
        out[[f]] <- names[hit[1]]
        used[hit[1]] <- TRUE
        break
      }
    }
  }
  out
}

#' @title Write an import template
#'
#' @description Writes an empty CSV file with the expected column headers of an import, to be filled in Excel and read
#' back with \code{\link{lcqc_read_table}}.
#'
#' @param what \code{"lines"}, \code{"products"}, \code{"lots"}, \code{"columns"}, \code{"instruments"} or
#' \code{"test_mixes"}.
#' @param file The path of the CSV file to write.
#'
#' @return The path of the file, invisibly.
#'
#' @details The file is UTF-8 with a byte-order mark (Excel then shows non-ASCII text correctly) and uses commas. The
#' headers are the field names; required fields are marked with \code{*} in a second, commented line, which the import
#' reads as an empty row and ignores. Dates are written \code{YYYY-MM-DD} (also accepted: \code{dd.mm.yyyy},
#' \code{dd/mm/yyyy} and Excel day numbers).
#'
#' @export
lcqc_import_template <- function(what = c("lines", "products", "lots", "columns", "instruments", "test_mixes"), file) {
  what <- match.arg(what)
  f <- .lcqc_import_fields[[what]]
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(paste0(paste(f, collapse = ","), "\r\n")), con)
  invisible(file)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Value conversion
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#A date from ISO (YYYY-MM-DD, also with a time), dd.mm.yyyy, dd/mm/yyyy, dd-mm-yyyy, yyyy/mm/dd or an Excel day
#number. Returns 'YYYY-MM-DD', NA for an empty value, or NULL when it cannot be read.
.lcqc_import_date <- function(x) {
  if (is.null(x) || is.na(x)) return(NA_character_)
  s <- trimws(as.character(x))
  if (!nzchar(s)) return(NA_character_)
  try_fmt <- function(re, fmt) {
    if (!grepl(re, s)) return(NA)
    d <- suppressWarnings(as.Date(regmatches(s, regexpr(re, s)), format = fmt))
    if (is.na(d)) NA else d
  }
  d <- try_fmt("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}", "%Y-%m-%d")
  if (is.na(d)) d <- try_fmt("^[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}", "%Y/%m/%d")
  if (is.na(d)) d <- try_fmt("^[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{4}", "%d.%m.%Y")
  if (is.na(d)) d <- try_fmt("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}", "%d/%m/%Y")
  if (is.na(d)) d <- try_fmt("^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}", "%d-%m-%Y")
  if (is.na(d) && grepl("^[0-9]{4,5}(\\.[0-9]+)?$", s)) {
    v <- as.numeric(s)
    if (v > 20000 && v < 80000) d <- as.Date(floor(v), origin = "1899-12-30")
  }
  if (is.na(d) || format(d, "%Y") < "1900") return(NULL)
  format(d)
}

#A number with the given decimal mark (spaces and thin spaces as thousands separators removed). NA when empty,
#NULL when not a number.
.lcqc_import_num <- function(x, decimal = ".") {
  if (is.null(x) || is.na(x)) return(NA_real_)
  s <- stringi::stri_replace_all_regex(enc2utf8(as.character(x)), "[\\s\\u00a0\\u2009\\u202f']", "")
  if (!nzchar(s)) return(NA_real_)
  if (decimal == "," || (grepl(",", s, fixed = TRUE) && !grepl(".", s, fixed = TRUE))) {
    s <- gsub(".", "", s, fixed = TRUE)
    s <- sub(",", ".", s, fixed = TRUE)
  } else {
    s <- gsub(",", "", s, fixed = TRUE)
  }
  v <- suppressWarnings(as.numeric(s))
  if (is.na(v)) NULL else v
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Import
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Lookups of the import, cached per transaction: key -> id (NA when not found). 'planned' holds keys created earlier
#in a dry run.
.lcqc_import_lookup <- function(con, cache, entity, x) {
  if (is.null(x) || is.na(x)) return(NA_integer_)
  #the same text again (a product or lot named on many rows): no key to compute
  rk <- paste(entity, "=", x)
  v <- cache[[rk]]
  if (!is.null(v)) return(v)
  ck <- paste(entity, lcqc_key(x))
  v <- cache[[ck]]
  if (!is.null(v)) return(if (identical(v, 0L)) NA_integer_ else v)
  id <- tryCatch(.lcqc_db_find_id(con, entity, x), lcqc_db_not_found = function(e) NA_integer_)
  if (!is.na(id)) {
    cache[[ck]] <- id
    if (entity %in% c("product", "lot", "product_line", "method")) cache[[rk]] <- id
  }
  id
}

#Prefill the lookup cache with the records of a batch of keys (id, or 0L = known to be absent): one query instead of
#one per row.
.lcqc_import_prefetch <- function(con, cache, what, recs) {
  f <- switch(what, lines = "name", products = "part_number", lots = "lot_number", columns = "serial",
              instruments = "name", NULL)
  if (is.null(f)) return(invisible(NULL))
  entity <- switch(what, lines = "product_line", products = "product", lots = "lot", columns = "column",
                   instruments = "instrument")
  def <- .lcqc_db_entity(entity)
  x <- unique(.lcqc_clean_text(vapply(recs, function(r) r[[f]] %||% NA_character_, character(1))))
  x <- x[!is.na(x)]
  if (!length(x)) return(invisible(NULL))
  if (def$key_type == "key") {
    k <- unique(lcqc_key(x))
    got <- DBI::dbGetQuery(con, sprintf("SELECT %s AS k, %s AS id FROM %s WHERE %s IN %s", def$key, def$id, def$table,
                                        def$key, .lcqc_in(length(k))), params = as.list(k))
    for (kk in k) {
      i <- got$id[got$k == kk]
      cache[[paste(entity, kk)]] <- if (length(i)) .lcqc_id(i[1]) else 0L
    }
  }
  invisible(NULL)
}

#Lookups of the import that are the same for many rows (a product's status and line, a line's pattern, a lot's
#status), cached by their arguments.
.lcqc_import_memo <- function(cache, key, fun) {
  v <- cache[[key]]
  if (is.null(v)) {
    v <- fun()
    cache[[key]] <- v
  }
  v
}

#Check (and with apply = TRUE, write) one import row. v: named list of raw values of the fields. Returns
#list(key, action, problem, id).
.lcqc_import_one <- function(con, ctx, what, v, opts, cache, apply) {
  errors <- character()
  warns <- character()
  err <- function(...) errors <<- c(errors, paste0(...))
  warn <- function(...) warns <<- c(warns, paste0(...))
  #the values were cleaned for the whole table already (lcqc_db_import)
  txt <- function(f) {
    x <- v[[f]]
    if (is.null(x) || is.na(x)) NA_character_ else x
  }
  num <- function(f) {
    r <- .lcqc_import_num(v[[f]], opts$decimal)
    if (is.null(r)) {
      err("not a number in ", f, ": ", v[[f]])
      return(NA_real_)
    }
    if (!is.na(r) && r <= 0) {
      err(f, " must be positive: ", v[[f]])
      return(NA_real_)
    }
    r
  }
  dat <- function(f) {
    raw <- v[[f]]
    r <- if (is.null(raw) || is.na(raw)) NA_character_ else
      .lcqc_import_memo(cache, paste("date", raw), function() .lcqc_import_date(raw) %||% "")
    if (identical(r, "")) r <- NULL
    if (is.null(r)) {
      err("not a date in ", f, ": ", v[[f]])
      return(NA_character_)
    }
    r
  }
  ref <- function(entity, f, required = TRUE) {
    x <- txt(f)
    if (is.na(x)) return(NA_integer_)
    id <- .lcqc_import_lookup(con, cache, entity, x)
    if (is.na(id) && !isTRUE(cache[[paste("planned", entity, lcqc_key(x))]]) && required) {
      err("unknown ", gsub("_", " ", entity), ": ", x)
    }
    id
  }
  for (f in .lcqc_import_required[[what]]) if (is.na(txt(f))) err("missing ", f)
  entity <- switch(what, lines = "product_line", products = "product", lots = "lot", columns = "column",
                   instruments = "instrument", test_mixes = "test_mix")
  def <- .lcqc_db_entity(entity)
  row <- list()
  status <- NULL
  shipment <- NULL
  key <- NA_character_
  if (what == "lines") {
    key <- txt("name")
    row$name <- key
    for (f in c("serial_pattern", "lot_pattern")) {
      p <- txt(f)
      if (!is.na(p) && inherits(tryCatch(lcqc_pattern_regex(p), error = function(e) e), "error")) err("bad ", f, ": ", p)
      row[[f]] <- p
    }
    pol <- txt("pattern_policy")
    if (!is.na(pol) && !(tolower(pol) %in% lcqc_db_codes()$pattern_policy)) err("bad pattern_policy: ", pol)
    row$pattern_policy <- if (is.na(pol)) NA_character_ else tolower(pol)
    row$notes <- .lcqc_db_note(v$notes)
  } else if (what == "products") {
    key <- txt("part_number")
    row$part_number <- key
    row$part_key <- lcqc_key(key)
    row$name <- txt("name")
    row$line_id <- ref("product_line", "line")
    row$phase <- txt("phase")
    for (f in c("length_mm", "id_mm", "particle_um", "pore_A")) row[[f]] <- num(f)
    row$hardware <- txt("hardware")
    row$default_method_id <- ref("method", "default_method")
    row$storage_solvent <- txt("storage_solvent")
    row$usp_class <- txt("usp_class")
    row$notes <- .lcqc_db_note(v$notes)
  } else if (what == "lots") {
    key <- txt("lot_number")
    row$lot_number <- key
    row$lot_key <- lcqc_key(key)
    k <- txt("kind")
    if (!is.na(k) && !(tolower(k) %in% lcqc_db_codes()$lot_kind)) err("bad kind: ", k)
    row$kind <- if (is.na(k)) NA_character_ else tolower(k)
    row$parent_lot_id <- ref("lot", "parent_lot")
    row$line_id <- ref("product_line", "line")
    row$material <- txt("material")
    row$manufactured_on <- dat("manufactured_on")
    row$supplier <- txt("supplier")
    row$supplier_lot <- txt("supplier_lot")
    row$notes <- .lcqc_db_note(v$notes)
    st <- tolower(txt("status"))
    status <- if (is.na(st)) "open" else st
    if (!(status %in% c("open", "closed"))) err("a lot can be imported as open or closed, not ", status)
    if (!is.na(key) && !is.na(row$line_id)) {
      pat <- .lcqc_import_memo(cache, paste("pattern lot", row$line_id),
                               function() .lcqc_db_line_pattern(con, row$line_id, "lot"))
      if (!is.na(pat$pattern) && !isTRUE(lcqc_pattern_check(key, pat$pattern))) {
        if (identical(pat$policy, "refuse")) err("lot number does not match the pattern ", pat$pattern)
        else warn("pattern: does not match ", pat$pattern)
      }
      row$pattern_ok <- if (any(startsWith(warns, "pattern"))) 0L else 1L
    }
  } else if (what == "columns") {
    key <- txt("serial")
    row$serial <- key
    row$serial_key <- lcqc_key(key)
    pid <- ref("product", "product")
    row$product_id <- pid
    lot <- txt("lot")
    lid <- NA_integer_
    if (!is.na(lot)) {
      lid <- .lcqc_import_lookup(con, cache, "lot", lot)
      planned <- isTRUE(cache[[paste("planned lot", lcqc_key(lot))]])
      if (is.na(lid) && !planned) {
        if (isTRUE(opts$create_lots)) warn("lot created: ", lot) else err("unknown lot: ", lot)
      }
    } else {
      warn("no lot")
    }
    row$lot_id <- lid
    row$packed_on <- dat("packed_on")
    row$packing_station <- txt("packing_station")
    row$packed_by <- txt("packed_by")
    row$hardware_lot <- txt("hardware_lot")
    row$hardware_key <- lcqc_key(row$hardware_lot)
    row$notes <- .lcqc_db_note(v$notes)
    st <- tolower(txt("status"))
    status <- if (is.na(st)) "packed" else st
    if (!(status %in% c("packed", "passed", "failed", "shipped", "scrapped"))) {
      err("a column can be imported as packed, passed, failed, shipped or scrapped, not ", status)
    }
    oref <- txt("order_ref")
    son <- dat("shipped_on")
    if (status == "shipped" && !is.na(oref)) {
      if (is.na(son)) err("shipped_on is needed with an order reference") else shipment <- list(order_ref = oref,
                                                                                              shipped_on = son)
      row$order_ref <- oref
      row$shipped_on <- son
    } else if (!is.na(oref) && status != "shipped") {
      warn("order reference ignored (status ", status, ")")
    }
    if (!is.na(pid)) {
      p <- .lcqc_import_memo(cache, paste("product info", pid), function() {
        DBI::dbGetQuery(con, "SELECT status, line_id FROM product WHERE product_id = ?", params = list(pid))
      })
      if (p$status != "active") warn("product retired")
      pat <- .lcqc_import_memo(cache, paste("pattern serial", p$line_id), function() {
        pt <- .lcqc_db_line_pattern(con, p$line_id, "serial")
        pt$re <- lcqc_pattern_regex(pt$pattern)
        pt
      })
      #(the serial is cleaned already: the compiled pattern is applied directly)
      if (!is.na(key) && !is.na(pat$re) && !isTRUE(stringi::stri_detect_regex(key, pat$re, case_insensitive = TRUE))) {
        if (identical(pat$policy, "refuse")) err("serial does not match the pattern ", pat$pattern)
        else warn("pattern: does not match ", pat$pattern)
      }
    }
    row$pattern_ok <- if (any(startsWith(warns, "pattern"))) 0L else 1L
    if (!is.na(lid)) {
      l <- .lcqc_import_memo(cache, paste("lot info", lid), function() {
        DBI::dbGetQuery(con, "SELECT l.status, pl.status AS ps FROM lot l LEFT JOIN lot pl ON pl.lot_id = l.parent_lot_id
                              WHERE l.lot_id = ?", params = list(lid))
      })
      #(no row: a lot created earlier in this bulk transaction, still open)
      if (nrow(l) && (l$status == "blocked" || identical(l$ps, "blocked"))) warn("lot blocked")
      if (nrow(l) && l$status == "closed") warn("lot closed")
    }
  } else if (what == "instruments") {
    key <- txt("name")
    for (f in c("name", "model", "serial_no", "location", "qualification_ref")) row[[f]] <- txt(f)
    row$qualified_until <- dat("qualified_until")
    mt <- .lcqc_db_note(gsub("[;|]", "\n", v$match_text %||% NA_character_))
    row$match_text <- mt
    row$notes <- .lcqc_db_note(v$notes)
  } else if (what == "test_mixes") {
    key <- if (is.na(txt("name")) || is.na(txt("lot_number"))) NA_character_ else paste(txt("name"), txt("lot_number"))
    row$name <- txt("name")
    row$lot_number <- txt("lot_number")
    row$expires_on <- dat("expires_on")
    row$composition <- txt("composition")
    row$notes <- .lcqc_db_note(v$notes)
  }
  #duplicates in the file
  ck <- paste("row", entity, if (is.na(key)) NA else lcqc_key(key))
  if (!is.na(key) && isTRUE(cache[[ck]])) err("duplicate in the file: ", key)
  #the existing record
  existing <- NA_integer_
  if (!is.na(key) && !length(errors)) {
    existing <- if (what == "test_mixes") {
      r <- DBI::dbGetQuery(con, "SELECT test_mix_id FROM test_mix WHERE name = ? COLLATE NOCASE
                                 AND lot_number = ? COLLATE NOCASE", params = list(row$name, row$lot_number))$test_mix_id
      if (length(r)) .lcqc_id(r) else NA_integer_
    } else {
      .lcqc_import_lookup(con, cache, entity, key)
    }
    #serial numbers are unique across the company (spec 9, Q1): a serial registered under another product is an
    #error, not a column to skip or to fill from this row
    if (what == "columns" && !is.na(existing) && !is.null(row$product_id) && !is.na(row$product_id)) {
      ep <- DBI::dbGetQuery(con, "SELECT c.product_id, p.part_number FROM lc_column c JOIN product p
                                  ON p.product_id = c.product_id WHERE c.column_id = ?", params = list(as.numeric(existing)))
      if (nrow(ep) && !isTRUE(as.numeric(ep$product_id) == as.numeric(row$product_id))) {
        err("serial already registered for product ", ep$part_number, " (serial numbers are unique across the company)")
      }
    }
  }
  if (!is.na(key)) cache[[ck]] <- TRUE
  problem <- if (length(c(errors, warns))) paste(c(errors, warns), collapse = "; ") else NA_character_
  if (length(errors)) return(list(key = key, action = "error", problem = problem, id = NA_real_))
  row <- row[!vapply(row, function(x) is.null(x) || (length(x) == 1L && is.na(x)), logical(1))]
  if (!is.na(existing)) {
    if (opts$existing == "skip") return(list(key = key, action = "skip", problem = paste(c("exists", warns),
                                                                                        collapse = "; "),
                                             id = as.numeric(existing)))
    old <- .lcqc_db_row(con, def, existing)
    fill <- row[vapply(names(row), function(f) {
      !(f %in% c("pattern_ok", "part_key", "lot_key", "serial_key", "order_ref", "shipped_on")) && f %in% names(old) &&
        (is.null(old[[f]]) || is.na(old[[f]]))
    }, logical(1))]
    if (!is.null(fill$hardware_lot)) fill$hardware_key <- lcqc_key(fill$hardware_lot)
    if (!length(fill)) return(list(key = key, action = "skip", problem = paste(c("exists, nothing to fill", warns),
                                                                              collapse = "; "),
                                   id = as.numeric(existing)))
    if (apply) .lcqc_db_save_row(con, ctx, def, fill, existing, extra = list(import_id = opts$import_id))
    return(list(key = key, action = "update", problem = problem, id = as.numeric(existing)))
  }
  if (!apply) {
    cache[[paste("planned", entity, lcqc_key(key))]] <- TRUE
    if (what == "columns" && isTRUE(opts$create_lots) && !is.na(txt("lot")) && is.na(row$lot_id %||% NA)) {
      cache[[paste("planned lot", lcqc_key(txt("lot")))]] <- TRUE
    }
    return(list(key = key, action = "create", problem = problem, id = NA_real_))
  }
  extra <- list(import_id = opts$import_id)
  if (what == "columns" && is.null(row$lot_id) && !is.na(txt("lot"))) {
    #create the missing lot (create_lots = TRUE): number only, under the product's line
    line <- DBI::dbGetQuery(con, "SELECT line_id FROM product WHERE product_id = ?", params = list(row$product_id))$line_id
    lr <- list(lot_number = txt("lot"), lot_key = lcqc_key(txt("lot")), line_id = .lcqc_param(line), pattern_ok = 1L)
    lr <- lr[!vapply(lr, function(x) is.null(x) || is.na(x), logical(1))]
    lid <- .lcqc_db_save_row(con, ctx, .lcqc_db_entity("lot"), lr, extra = extra, status = "open")$id
    cache[[paste("lot", lcqc_key(txt("lot")))]] <- lid
    row$lot_id <- lid
  }
  if (what %in% c("lines")) row$pattern_policy <- row$pattern_policy %||% "warn"
  if (what == "products" && is.null(row$name)) row$name <- row$part_number
  if (what == "lots" && is.null(row$kind)) row$kind <- "media"
  r <- .lcqc_db_save_row(con, ctx, def, row, extra = extra, status = status, check_unique = FALSE)
  if (!is.null(shipment)) {
    sid <- .lcqc_db_insert(con, "shipment", list(column_id = r$id, order_ref = shipment$order_ref,
                                                 order_key = lcqc_key(shipment$order_ref),
                                                 shipped_on = shipment$shipped_on, shipped_by = ctx$login,
                                                 created_at = ctx$at, created_by = ctx$login), ctx)
    .lcqc_db_log(con, ctx, "column", r$id, "ship", from_status = NULL, to_status = "shipped",
                 detail = list(shipment_id = sid, order_ref = shipment$order_ref, shipped_on = shipment$shipped_on,
                               import_id = opts$import_id))
  }
  cache[[paste(entity, lcqc_key(key))]] <- r$id
  list(key = key, action = "create", problem = problem, id = as.numeric(r$id))
}

#' @title Import registry records from a table
#'
#' @description Checks and imports product lines, products, lots, columns, instruments or test mixes from a table (a
#' CSV or Excel file read with \code{\link{lcqc_read_table}}).
#'
#' @param db An open database (\code{\link{lcqc_db_open}}); writable unless \code{dry_run = TRUE}.
#' @param data A \code{data.frame} (as from \code{\link{lcqc_read_table}}), or the path of a file to read with it.
#' @param what What is imported: \code{"lines"}, \code{"products"}, \code{"lots"}, \code{"columns"},
#' \code{"instruments"} or \code{"test_mixes"}.
#' @param mapping A named \code{character} vector: field -> column of \code{data} (see
#' \code{\link{lcqc_import_mapping}}, which gives the default).
#' @param existing For a record that exists already: \code{"skip"} (default) or \code{"fill_empty"} (fill its empty
#' fields from the table; filled values are recorded as changes).
#' @param create_lots \code{TRUE} to create the lots that columns name and that do not exist (with their number only).
#' @param source_file The file the table was read from (default: the \code{file} attribute of \code{data}); it is
#' archived (folder \code{imports}) when the import is written.
#' @param dry_run \code{TRUE} (default) to check every row and write nothing.
#'
#' @return A \code{data.frame} with one row per table row: \code{row} (its number in \code{data}), \code{key} (serial,
#' lot number, part number or name), \code{action} (\code{"create"}, \code{"update"}, \code{"skip"} or
#' \code{"error"}), \code{problem} (errors and warnings, \code{NA} when none) and \code{id} (the record's id, when
#' known). The attributes \code{import_id}, \code{mapping} and, after an import, \code{sha256} of the archived file.
#'
#' @details Values: dates as \code{YYYY-MM-DD}, \code{dd.mm.yyyy}, \code{dd/mm/yyyy} or Excel day numbers; numbers with
#' the decimal mark of the table (attribute \code{decimal}); linked records (line, product, lot, method) by name or
#' number. Columns can be imported with the status \code{packed} (default), \code{passed}, \code{failed},
#' \code{shipped} (with \code{order_ref} and \code{shipped_on}, a shipment is recorded) or \code{scrapped}, and without
#' a lot (legacy columns, flagged \code{"no lot"}); lots as \code{open} or \code{closed}. Warnings (a serial or lot
#' number not matching a \code{"warn"} pattern, a blocked or closed lot, a retired product) do not stop a row; errors
#' (missing or unknown values, invalid dates, duplicates in the file, a \code{"refuse"} pattern) do.
#'
#' The valid rows are written 500 per transaction (each row on its own savepoint, so one failing row does not stop the
#' others). The source file is archived and one event \code{database}/\code{import} records its SHA-256, the mapping and
#' the counts; the \code{create} event of each record carries the \code{import_id}.
#'
#' @seealso \code{\link{lcqc_read_table}}, \code{\link{lcqc_import_mapping}}, \code{\link{lcqc_import_template}}
#' @export
lcqc_db_import <- function(db, data, what = c("lines", "products", "lots", "columns", "instruments", "test_mixes"),
                           mapping = NULL, existing = c("skip", "fill_empty"), create_lots = FALSE,
                           source_file = NULL, dry_run = TRUE) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  what <- match.arg(what)
  existing <- match.arg(existing)
  if (is.character(data) && length(data) == 1L) data <- lcqc_read_table(data)
  if (!is.data.frame(data)) stop("'data' must be a data.frame or a file path.", call. = FALSE)
  if (is.null(source_file)) source_file <- attr(data, "file")
  fields <- .lcqc_import_fields[[what]]
  if (is.null(mapping)) mapping <- lcqc_import_mapping(names(data), what)
  mapping <- mapping[!is.na(mapping) & names(mapping) %in% fields]
  miss <- setdiff(mapping, names(data))
  if (length(miss)) stop("The mapping names columns that are not in the table: ", paste(miss, collapse = ", "),
                         call. = FALSE)
  if (!all(.lcqc_import_required[[what]] %in% names(mapping))) {
    stop("No column is mapped to the required field(s): ",
         paste(setdiff(.lcqc_import_required[[what]], names(mapping)), collapse = ", "), call. = FALSE)
  }
  opts <- list(decimal = attr(data, "decimal") %||% ".", existing = existing, create_lots = isTRUE(create_lots),
               import_id = lcqc_db_new_uid())
  cols <- lapply(stats::setNames(as.list(mapping), names(mapping)), function(col) {
    x <- enc2utf8(as.character(data[[col]]))
    #identifiers and names cleaned once for the whole column (notes keep their line breaks)
    if (!(col %in% mapping[c("notes", "match_text")])) x <- .lcqc_clean_text(x)
    x
  })
  recs <- lapply(seq_len(nrow(data)), function(i) lapply(cols, `[`, i))
  #the result is collected in plain vectors (assigning into a data.frame row by row copies its columns every time)
  o_key <- o_action <- o_problem <- rep(NA_character_, nrow(data))
  o_id <- rep(NA_real_, nrow(data))
  fill <- function(i, r) {
    o_key[i] <<- r$key
    o_action[i] <<- r$action
    o_problem[i] <<- r$problem
    o_id[i] <<- r$id
  }
  result <- function() data.frame(row = seq_len(nrow(data)), key = o_key, action = o_action, problem = o_problem,
                                  id = o_id, stringsAsFactors = FALSE)
  if (isTRUE(dry_run) || !nrow(data)) {
    if (nrow(data)) {
      lcqc_db_read(db, function(con) {
        DBI::dbExecute(con, "BEGIN")
        on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
        cache <- new.env(parent = emptyenv())
        for (ch in split(seq_along(recs), ceiling(seq_along(recs) / 500))) {
          .lcqc_import_prefetch(con, cache, what, recs[ch])
          for (i in ch) fill(i, .lcqc_import_one(con, NULL, what, recs[[i]], opts, cache, apply = FALSE))
        }
      })
    }
    out <- result()
    attr(out, "import_id") <- opts$import_id
    attr(out, "mapping") <- mapping
    return(out)
  }
  arch <- NULL
  if (!is.null(source_file) && !is.na(source_file) && file.exists(source_file)) {
    arch <- lcqc_archive_put(db, source_file, kind = "import")
  }
  chunks <- split(seq_along(recs), ceiling(seq_along(recs) / 500))
  tx <- character()
  seen <- new.env(parent = emptyenv())
  run_chunk <- function(ch, safe) {
    lcqc_db_write(db, function(con, ctx) {
      #a fresh cache per attempt (a busy write is tried again); the rows seen in earlier chunks are carried over
      cache <- list2env(as.list(seen), parent = emptyenv())
      if (!safe) ctx <- .lcqc_db_bulk_start(con, ctx)
      .lcqc_import_prefetch(con, cache, what, recs[ch])
      res <- vector("list", length(ch))
      for (j in seq_along(ch)) {
        i <- ch[j]
        if (!safe) {
          #rows were checked already: errors are rare, so no savepoint per row; on an error the chunk is run again
          #with savepoints
          res[[j]] <- .lcqc_import_one(con, ctx, what, recs[[i]], opts, cache, apply = TRUE)
          next
        }
        DBI::dbExecute(con, "SAVEPOINT lcqc_import_row")
        res[[j]] <- tryCatch({
          v <- .lcqc_import_one(con, ctx, what, recs[[i]], opts, cache, apply = TRUE)
          DBI::dbExecute(con, "RELEASE lcqc_import_row")
          v
        }, error = function(e) {
          #ids cached since the savepoint may have been rolled back
          rm(list = grep("^row ", ls(cache), value = TRUE, invert = TRUE), envir = cache)
          DBI::dbExecute(con, "ROLLBACK TO lcqc_import_row")
          DBI::dbExecute(con, "RELEASE lcqc_import_row")
          e <- .lcqc_db_map_error(e, write = TRUE)
          list(key = recs[[i]][[.lcqc_import_required[[what]][1]]], action = "error",
               problem = conditionMessage(e), id = NA_real_)
        })
      }
      if (!safe) .lcqc_db_bulk_flush(con, ctx)
      list(res = res, tx = ctx$tx_id, seen = mget(grep("^row ", ls(cache), value = TRUE), envir = cache))
    })
  }
  for (ch in chunks) {
    t <- tryCatch(run_chunk(ch, safe = FALSE), error = function(e) {
      if (inherits(e, c("lcqc_db_busy", "lcqc_db_moved", "lcqc_db_different", "lcqc_db_newer", "lcqc_db_readonly"))) {
        stop(e)
      }
      run_chunk(ch, safe = TRUE)
    })
    list2env(t$seen, envir = seen)
    for (j in seq_along(ch)) fill(ch[j], t$res[[j]])
    tx <- c(tx, t$tx)
  }
  out <- result()
  counts <- as.list(table(factor(out$action, levels = c("create", "update", "skip", "error"))))
  lcqc_db_write(db, function(con, ctx) {
    if (!is.null(arch)) {
      DBI::dbExecute(con, "INSERT OR IGNORE INTO archive_file (sha256, kind, rel_path, size_bytes, original_name,
                           added_at, added_by, added_on) VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
                     params = list(arch$sha256, "import", arch$rel_path, as.numeric(arch$size),
                                   .lcqc_chr(basename(source_file)), ctx$at, ctx$login, ctx$computer))
    }
    .lcqc_db_log(con, ctx, "database", NULL, "import",
                 detail = list(what = what, import_id = opts$import_id,
                               file = if (is.null(source_file)) NULL else basename(source_file),
                               sha256 = if (is.null(arch)) NULL else arch$sha256, mapping = as.list(mapping),
                               counts = counts, transactions = tx, existing = existing, create_lots = opts$create_lots))
  })
  attr(out, "import_id") <- opts$import_id
  attr(out, "mapping") <- mapping
  attr(out, "sha256") <- if (is.null(arch)) NA_character_ else arch$sha256
  out
}
