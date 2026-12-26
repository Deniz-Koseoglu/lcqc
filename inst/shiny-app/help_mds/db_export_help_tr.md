### LIMS için dışa aktarma

**LIMS için dışa aktar...**, kaydedilmiş analizlerin sonuçlarını bir LIMS'in (laboratuvar bilgi yönetim sistemi) veya bir tablolama programının içe aktarabileceği sabit bir yapıda yazar. Düğme **Analizler** sayfasında, **Toplu işler** sayfasında bir toplu işin ayrıntısında ve **Lotlar** sayfasında bir lotun başlığında bulunur. Dışa aktarma veritabanını yalnızca okur; bu nedenle veritabanı salt okunur açıkken de çalışır.

#### Hangi analizler

* **Seçili analizler**: tabloda seçtiğiniz satırlar, tam olarak listelendiği gibi (tablo gösteriyorsa geçersiz sayılmış satırlar da).
* **Geçerli filtredeki tüm analizler**: tablonun filtreleriyle gösterdiği tüm satırlar.
* **Bu toplu işin** veya **bu lotun** (alt lotlarıyla birlikte) **tüm analizleri**. Burada **Yalnızca geçerli analizler** (varsayılan olarak açık), geçersiz sayılmış analizleri, yeniden işlemeyle yerine yenisi konmuş analizleri ve yeniden testle tekrarlanmış analizleri dışarıda bırakır.

#### Biçimler

* **CSV (her değer için bir satır)**: her pik değeri, pik çifti değeri, kolon değeri ve spesifikasyon sonucu için bir satır; sütunlar sabittir (analiz numarası, seri numarası, parça numarası, lot, yöntem sürümü, toplu iş, tekrar enjeksiyon grubu, zamanlar, karar, pik adı, metrik, değer, birim, sınırlar, uygunluk). UTF-8, virgül, ondalık ayırıcı olarak `.` kullanılır. Bir tablolama programı için ayırıcı olarak noktalı virgülü veya sekmeyi seçebilir ve bayt sırası işareti (BOM) ekleyebilirsiniz.
* **JSON (her analiz için bir nesne)**: aynı değerler; her analiz için kolonu, yöntemi, pikleri, sonuçları, spesifikasyon sonuçları, dosyaları ve sertifikasıyla bir nesne.
* **ANDI kromatogramları (bir zip dosyasında .cdf dosyaları)**: her analiz için kromatogramı ve LCQC'nin son pik tablosunu içeren bir ANDI netCDF dosyası (ASTM E1947); pikler yöntemin adlandırılmış piklerine göre adlandırılır. *Kaydedildiği gibi*, analizin kullandığı kanalı taban çizgisi düzeltmesinden önce yazar; *İşlenmiş*, taban çizgisi düzeltilmiş (ve yumuşatılmış) sinyali yazar. Dosyası okunamayan bir analiz listelenir, diğerleri yazılır.

Cihaza göre düzeltilmiş plaka sayıları (Nc) veya gradyan pik kapasitesi olan analizler, kolon değerleri arasında bunların neyle hesaplandığını da verir: `ec_vol` ve `ec_var`, cihazın **Kolon dışı hacim (µL)** ve **Kolon dışı varyans (µL²)** değerleri (toplu iş bunları kullandıysa cihazın değerleri) ve `tg`, **Gradyan süresi (dk)**. Akış hızı `flow` kolon değeridir.

CSV ve JSON yapıları bir sürüm numarası taşır (`lcqc-results`, sürüm 1). Yeni sütunlar yalnızca sona eklenir; böylece bir kez kurulan içe aktarma çalışmaya devam eder. Yapılar LCQC ile gelen `lcqc-results-1.schema.json` ve `lcqc-results-1.csv.md` dosyalarında açıklanır (R'da: `lcqc_export_schema()`).

#### Varsayılanlar ve betikler

**Veritabanı > Ayarlar > LIMS dışa aktarımı**, bu bilgisayarda varsayılan biçimi, ayırıcıyı ve bayt sırası işaretini belirler.

LCQC hiçbir zaman kendiliğinden dışa aktarmaz. Sonuçları bir LIMS'e belirli zamanlarda iletmek için bir R betiğinde `lcqc_db_export()` (kromatogramlar için `lcqc_db_export_andi()`) çalıştırın, örneğin Windows Görev Zamanlayıcı'dan.

#### Raporlama sekmesinden tek bir kromatogram

**Raporlama** sekmesinde **Kromatogramı ANDI olarak kaydet (.cdf)**, şu anda açık olan kromatogramı (okunduğu hâliyle, taban çizgisi düzeltmesinden önce) son pik tablosu, numune adı ve kimliği, operatör, enjeksiyon zamanı, dedektör ve yöntemle birlikte kaydeder. Veritabanı gerekmez.
