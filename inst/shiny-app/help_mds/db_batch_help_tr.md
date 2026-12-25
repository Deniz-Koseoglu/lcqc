### Toplu işler

Toplu iş, birçok kolonu aynı anda test eder: LCQC bir klasördeki her kromatogram dosyasını ürünün onaylı yöntem sürümüyle işler, ardından sonuçları gözden geçirip isterseniz sertifika talepleriyle birlikte kaydedersiniz. İşlem arka planda yürür; bu sırada LCQC'yi kullanmaya devam edebilirsiniz.

#### Toplu işler sayfası

* **Yeni toplu iş...** sihirbazı açar. Bir lot sayfasındaki *Bu lotun kolonlarını test et...* sihirbazı o lot için açar.
* Listede kaydedilmiş toplu işler görünür (B-... numarası, tarih, lot, ürün, yöntem sürümü, dosyalar, uygun / uygun değil / eksik / hariç, durum). Lot, ürün, durum ve tarihlere göre süzün. Bir satıra tıklayınca ayrıntılar açılır: seri numarası, rolü, durumu, analizi (A-...) ve tekrar enjeksiyon grubuyla (G-...) her dosya, kabulleriyle işaretler, sertifika talepleri ve **Toplu iş raporu** (PDF).
* **Bu bilgisayardaki kaydedilmemiş toplu işler**, işlenmiş ama kaydedilmemiş çalışma klasörleridir (pencere kapatıldı, işlem durduruldu ya da bilgisayar kapandı). *Aç* toplu işi sihirbazda gösterir, *Kaydetmeye devam et* durmuş bir kaydı sürdürür, *Kilidi aç* bir çökmeden ya da başka bir bilgisayardan kalan kilidi kaldırır, *Sil* klasörü siler.
* *Kaydediliyor* durumunda kalan bir toplu işte (kayıt iki kolon arasında durmuş) **Kaydetmeye devam et** (çalışma klasörünün bulunduğu bilgisayarda) ve **Vazgeç...** (gerekçe gerekli; daha önce kaydedilen kolonlar kayıtlı kalır) bulunur.
* Bir toplu iş numarasıyla arama (örneğin `B-000012` ya da `b12`) o toplu işi burada açar.
* Bir toplu işin ayrıntısındaki **LIMS için dışa aktar...**, toplu işin analizlerini CSV, JSON veya ANDI kromatogramları (bir zip dosyasında .cdf dosyaları) olarak yazar; iletişim kutusunun kendi yardımı vardır.

#### Sihirbaz

1. **Dosyalar**: kromatogram dosyalarının klasörü (yolu yazın ya da *Gözat...* kullanın) ya da dosyaları yükleyin. Yöntem sürümü, lotun ya da ürünün varsayılan yönteminden önceden seçilir; yalnızca onaylı sürümler kaydedilebilir. *Örnek dosyaları kullan*, demo veritabanının seçilen örnek setini alır: DEMO-A lotunun SRM 870 analizleri veya DEMO-3 lotundaki bir kolonun beş enjeksiyonu (bir tekrar grubu); Veritabanı sekmesindeki demo veritabanı yardımına bakın.
2. **Seri numaraları ve roller**: her dosya için numune kimliği, numune adı, yapıştırılan seri numarası ve bulunan seri numarası yan yana gösterilir. ✓ kolon sicilde kayıtlı, ⚠ bir işarete bakılmalı, ✗ seri numarası bilinmiyor ya da iki kaynak çelişiyor. Bir satır seçip *Seri numarasını belirle...* (gerekçeyle), *Kaydet (sicile)...* (kolonu sicile ekler), *Hariç tut...* (gerekçeyle), *Yeniden dahil et*, *Test / kör* ya da *Ölçüm değeri...* kullanın. *Seri numaralarını yapıştır...* test enjeksiyonlarının sırasıyla her satıra bir seri numarası alır; başka uzunlukta bir liste reddedilir. ✗ işaretli satır varken *İleri* kullanılamaz.
3. **İşleme ayarları**: cihaz (isteğe bağlı; dosyalardan önceden seçilir), test karışımı (bu bilgisayarda hatırlanır), analist ve geri basınçlar (her test enjeksiyonu için bir değer ya da her satırda seri numarası ve değer). Tahmini süre gösterilir. *Çalıştır* işlemeyi başlatır.
4. **İlerleme**: dosyalar bittikçe listelenir. Pencereyi kapatabilirsiniz: durum çubuğundaki rozet ilerlemeyi gösterir ve pencereyi yeniden açar. *Durdur* geçerli dosyadan sonra durdurur; *Devam et* kaldığı yerden sürdürür (biten dosyalar yeniden işlenmez).
5. **Gözden geçirme**: her kolon için bir satır (aynı seri numarasının tekrar enjeksiyonları bir grup oluşturur ve ortalama ile %RSD üzerinden değerlendirilir); her spesifikasyon, otomatik karar, işaretler ve küçük bir kromatogram. Bir satır seçip *Aç*, *Çalışma alanında aç* (elle işlemek için), enjeksiyonları *Hariç tut...*, engelleyici işaretleri *Kabul et...* (her işaret için gerekçe), *Kararı değiştir...* ("uygun değil" yapar, gerekçeyle), daha önce test edilmiş bir kolon için *Yeniden test gerekçesi...* ya da *Ölçüm değeri...* (o dosya yeniden işlenir) kullanın. Dosyası çalışma alanında açılıp oradan kaydedilen bir satırda *Elle işlendi: A-...* görünür: kayıt bu satır için o analizi kullanır. *Toplu iş raporu* "kaydedilmedi" işaretli PDF verir.

Ardından **Kaydet** ya da seçilen dillerde **Kaydet ve sertifikaları talep et**. Uygun bulunan ve engelleyici işaretleri kabul edilmiş her kolon için bir sertifika talebi oluşturulur; diğerleri gerekçesiyle listelenir. Burada sertifika düzenlenmez: onaylayıcı talepleri Onaylar sayfasında onaylar. Kayıt reddedilirse düzeltilecek satırlar listelenir; düzeltip yeniden kaydedin.

**Dosyalarda dene** (yöntem düzenleyicisinden) aynı sihirbazı taslak bir yöntem sürümüyle geçici bir klasörde çalıştırır ve hiçbir şey kaydetmez.
