### Analizler ve izlenebilirlik raporları

#### Analizleri bulma
**Filtreler**
: Serbest metin (seri numarası, lot, sipariş referansı, parça numarası, numune adı veya kimliği), ürün, lot (alt
lotlarıyla birlikte), analizin kaydedildiği veya enjekte edildiği tarih aralığı (varsayılan olarak son 30 gün), karar,
analist, cihaz, test karışımı ve yöntem sürümü. **Yalnızca geçerli analizler**, artık hesaba katılmayan analizleri
(yeniden işlenmiş, geçersiz kılınmış, yeniden test ile geçilmiş) gizler; işareti kaldırırsanız bunlar gerekçeleriyle
gri olarak görünür. **Yalnızca bağlı olmayanlar**, bir kolona bağlanmadan kaydedilmiş veya içe aktarılmış analizleri
listeler.

**Anahtar ölçütler ve pik seçiciler**
: Her biri bir pikin ölçütü olan en fazla dört sonuç sütunu. Bir çalıştırmada fazladan bir pik olduğunda pik numaraları
kaydığı için pik, her analizde bir **pik seçici** ile bulunur: toleranslı (varsayılan %3) bir alıkonma süresi (**tR**)
veya en büyük pike göre bağıl alıkonma (**RRT**), bir pik adı veya numarası ya da alıkonma faktörü k ≥ 1 olan pikler
üzerinden en küçük / en büyük değer (böylece ölü zaman işaretçisi belirleyici olmaz). Hiç pik veya iki pik içeren
bir pencere hücreyi boş bırakır ve işaretler; hücre asla yanlış pikten doldurulmaz. Varsayılan: N (USP) en küçük, Tf en
büyük ve Rs (USP) en küçük. Bir çakıştırmada bir pike tıklamak, alıkonma süresini ilk anahtar ölçüt için kullanır. Seçim
bu bilgisayarda saklanır.

#### Aç
**Aç** (tek analiz) önce onay ister ve şu anda açık olan analizin veritabanına kaydedilip kaydedilmediğini belirtir.
Arşivlenmiş dosya bu bilgisayara kopyalanır ve parmak iziyle karşılaştırılır (değiştirilmiş veya hasarlı bir dosya
reddedilir), ardından tam kaydedildiği haliyle açılır. Veritabanının belirttiği kolon bağlanır ve sayfa yeniden
yüklendikten sonra bu sayfanın filtreleri geri gelir.

**A-... analizinden değiştirildi**
: Veritabanından açılan bir analiz düzenlenebilir kalır. Bir ayar veya sonuç saklanan analizden farklı olduğu anda
etiket sarıya döner (**A-000124 analizinden değiştirildi (kaydedilmedi)**) ve 9. sekmenin PDF raporu bunu alt bilgisinde
belirtir. Yeniden kaydetmek, açıldığı analizin yeniden işlemesi olarak bağlanan yeni bir analiz oluşturur.

#### Çakıştır, Karşılaştır, Eğilim
**Çakıştır** (2 ile 50 analiz)
: Kromatogramları, bu bilgisayarda saklanan küçük iz dosyalarından tek bir grafikte. En büyük = 1'e veya bir pikin
yüksekliğine göre normalize edin, kaydırarak üst üste dizin, ürünün referans analizini (kesikli) ekleyin veya tam
çözünürlüğü arşivden okuyun.

**Karşılaştır**
: Anahtar ölçütler yan yana (satırlar: ölçüt ve pik seçici; sütunlar: analizler), CSV olarak dışa aktarılabilir.

**Eğilim**
: Seçim, lot veya ürün üzerinde bir ölçüt ve pik seçici; kayıt tarihine, enjeksiyon tarihine veya seri numarasına
karşı. Noktalar karara göre renklendirilir; pencerede tek bir pik bulunmayan analizler içi boş gösterilir. Ortalama ve
± 3 SS çizgileri ile istatistikler (n, ortalama, SS, BSS, en küçük, en büyük) gösterilir; CSV dışa aktarımı.

LCQC 1.4.0 veritabanında pik, **Yöntemin adlandırılmış piki** de olabilir (yöntemin tüm sürümlerinde aynı adlandırılmış
pik) ve **k_ratio** (bir adlandırılmış pikin k değerinin diğerininkine oranı, *Pik çifti* altında) seçilebilir.
**Kontrol kartı olarak aç**, sonucu Veritabanı > Eğilimler sayfasında açar: kolon başına bir nokta, kontrol sınırları ve
süreç yeterliliği (o sayfanın yardımına bakın).

#### Değişiklikler (her biri gerekçeyle, kaydedilir)
**Karar ver**, **Geçersiz kıl** (analiz görünür kalır ancak artık hesaba katılmaz; geri alınamaz), **Kolona bağla**
(veya bağlantıyı kaldır), **İlişkiyi düzelt** (başka bir analizin yeniden testi veya yeniden işlemesi) ve **Ürün
referansı yap**. Değişiklik sevk edilmiş bir kolonun başarılı testini ortadan kaldırabilecekse iletişim kutusu uyarır ve
kolon **Dikkat** listesine alınır. **.lcqc indir**, başlığında veritabanının güncel bağlantısını taşıyan arşivlenmiş
dosyayı verir. Analiz düzenlenmiş bir sertifikanın dayanağıysa iletişim kutusu o sertifikayı belirtir: değişiklikten
sonra sertifika gözden geçirilmelidir (yeniden düzenlenmeli veya iptal edilmelidir). Bir tekrar enjeksiyon grubundaki
analiz için **Karar ver** tüm grubun kararını verir.

#### Değerlendirmeler, tekrar enjeksiyon grupları ve sertifikalar (LCQC 1.4.0 veritabanı)
**Tablodaki işaretler**
: Karardan sonraki simge kararın kaynağını gösterir (otomatik, elle verilmiş, geçersiz kılınmış, tekrar enjeksiyon
grubundan); tıklandığında güncel spesifikasyon sonuçlarını, ayrıntıları ve onaylarıyla işaretleri ve analizin tüm
değerlendirmelerini açar. A-numarasından sonra: ✎ pikler elle düzenlendi, 1× tek seferlik spesifikasyon, tekrar
enjeksiyon grubu (G-…) ve toplu iş (B-…). **Yalnızca tek seferlik spesifikasyon**, tek seferlik spesifikasyona göre
değerlendirilmiş testleri listeler.

**Tekrar enjeksiyon istatistikleri** (tek bir kolonun analizleri)
: Her adlandırılmış pik için alıkonma süresi, alan ve yüksekliğin n, ortalama, SS ve %BSS değerleri ile yöntem
sürümünün tekrar enjeksiyon spesifikasyonları ve sonuçları. Bu kolonun bu sürümle yapılmış diğer her geçerli analizi
aynı adımda gruba eklenmeli ya da gerekçesiyle geçersiz sayılmalıdır; her biri için karar verilmeden **Tekrar enjeksiyon
grubu olarak kaydet** grubu kaydetmez. Gruptaki bir analizin kararı değişiyorsa gerekçe gerekir. Ardından dayanağı grup
olan **Sertifika talep et**. **Grubu geçersiz say** (gerekçeyle) analizlere kendi kararlarını geri verir.

**Yöntem sürümüne göre değerlendir...**
: Kayıtlı sonuçları onaylı bir sürüme göre değerlendirir (sürümsüz kaydedilmiş bir analiz veya daha yeni bir sürüm).
Önceki değerlendirmeler kalır; analizin kararı varsa gerekçe gerekir.

**Çalışma değerini düzelt** ve **Tanımlamayı çöz**
: Sonradan girilen geri basınç veya belirsiz bir yöntem piki için seçilen tespit edilmiş pik; her biri gerekçe ister
ve yeni bir değerlendirme yazar. Geçerli bir tekrar enjeksiyon grubundaki analizler için yapılamaz: önce grubu geçersiz
sayın.

**İşaretleri onayla**
: Güncel değerlendirmenin her engelleyici işareti için bir gerekçe (gruptaki bir analiz için grubun değerlendirmesi).
Elle yapılan pik düzenlemesinin gerekçesi varsayılan metin olarak önerilir.

**Spesifikasyonu değiştir…**
: Yalnızca bu test için sınırları değiştirir veya spesifikasyonları dışarıda bırakır (tek seferlik spesifikasyon);
**Yeniden kontrol et** önce otomatik kararı gösterir. Tüm testler için yeni spesifikasyon yöntem düzenleyicisinde
oluşturulur.

**Sertifika talep et** ve **Çalışma alanında aç**
: Sertifika talep et, analizin kolonu için talep iletişim kutusunu açar. Toplu işle yapılmış bir analiz kayıtlı
sonuçlar sayfasında açılır (onay gerekmez); **Çalışma alanında aç** dosyasını 1-9. sekmelerde yeniden işler.

#### LIMS için dışa aktarma ve test karışımı parametreleri (LCQC 1.4.0)
**LIMS için dışa aktar...**
: Seçili analizleri veya geçerli filtredeki tüm analizleri CSV, JSON ya da ANDI kromatogramları (bir zip dosyasında
.cdf dosyaları) olarak bir LIMS veya başka bir kromatografi programı için yazar. Veritabanı salt okunur açıkken de
çalışır. Hiçbir şey otomatik olarak dışa aktarılmaz. İletişim kutusunun kendi yardımı vardır.

**Test karışımı parametreleri**
: Standart bir test karışımından (NIST SRM 870, Engelhardt, Tanaka) yapılmış bir yöntemin analizleri için:
parametreleri bir tablo olarak (CSV ile) ve Tanaka için en fazla 8 kolonun radar grafiği.

#### İzlenebilirlik
Bir lot, seri numarası, sipariş veya iade referansı, donanım lotu, test karışımı lotu, sertifika numarası, doğrulama
kodu ya da toplu iş numarası yazın veya okutun ya da tarihlerle birlikte bir cihaz veya dolum istasyonu seçin.
Sertifika numarası veya doğrulama kodu sertifikanın kolonunu, toplu iş numarası toplu işin lotunu izler. **Sertifika
PDF'ini doğrula**, müşterinin gönderdiği bir sertifikayı veritabanıyla karşılaştırır. **İleriye doğru izleme** (bir lot, donanım lotu, test
karışımı lotu, cihaz veya dolum istasyonundan) dokunduğu her kolonu, her birinin tüm sevkiyatlarıyla, ardından
analizleri, belgeleri ve **geri çağırma listesini** listeler: bu kolonlardan herhangi birinin şimdiye kadar sevk
edildiği her sipariş ve **dikkat** gerektiren kolonlar. **Geriye doğru izleme** (bir seri numarasından veya bir sipariş
ya da iade referansından) kolondan ürününe, lotuna, analizlerine, belgelerine, sevkiyatlarına ve tüm geçmişine gider.
LCQC 1.4.0 veritabanında ikisi de toplu işleri, sertifikaları (yerine yenisi düzenlenmiş ve iptal edilmiş olanlar üstü
çizili), sertifika taleplerini ve nedenleriyle tüm değerlendirmeleri de listeler.
Sonucu CSV (Excel'de açılır) veya PDF (uygulamanın dilinde) olarak dışa aktarın ve PDF'i veritabanına kaydedin.

#### Veritabanından önce kaydedilmiş analizler
**Eski analizleri içe aktar...**, Kaydet/yükle ile kaydedilmiş .lcqc dosyalarını (veya bunları içeren bir klasörü)
okur, her birinin ne olduğunu gösterir (ne zaman ve kim tarafından kaydedildiği, LCQC sürümü, bulunan seri numarası,
yeni mi yoksa veritabanında zaten var mı, hasarlı, daha yeni biçim, güncel olmayan sonuçlar) ve bunları değiştirmeden
arşive aktarır. Seri numarası bilinmeyen analizler kolonsuz içe aktarılır. İçe aktarılan analizler LCQC'de zaten test edilmiş
bir kolonun durumunu hiçbir zaman değiştirmez.
