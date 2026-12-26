### Veritabanı: ürünler, lotlar, kolonlar ve sevkiyat

**Veritabanı** sekmesi LCQC'nin kendi kayıtlarını tutar: ürün serileri, ürünler (SKU), lotlar, kolon seri numaraları,
test yöntemleri, cihazlar, test karışımları, sevkiyatlar ve kaydedilen analizler. Hiçbir şey silinmez: kayıtlar
kullanımdan kaldırılır, lotlar kapatılır, kolonlar hurdaya ayrılır veya iptal edilir, sevkiyatlar geri alınır. Her
değişiklikte kimin, ne zaman, hangi bilgisayarda ve neden yaptığı saklanır.

Üstteki **arama kutusu** bir seri numarasını, lot numarasını, sipariş referansını, iade (RMA) referansını, parça
numarasını, donanım lotunu, test karışımı lotunu, sertifika numarasını, doğrulama kodunu, toplu iş numarasını
(*B-000012*) veya tekrar enjeksiyon grubu numarasını (*G-000034*) bulur. **Enter**'a basın (barkod okuyucu bunu sizin yerinize
yapar); tek sonuç doğrudan sayfasını açar, birden çok sonuç seçmeniz için listelenir. Büyük/küçük harf, tire ve
boşluklar dikkate alınmaz (*c18-0001*, *C18-0001*'i bulur).

#### Ürün serileri ve numara şablonları
Bir **ürün serisi** (örneğin *C18 classic*) bir **seri numarası şablonu** ve bir **lot şablonu** taşıyabilir.
Şablonlar bir numara yazıldığında, okutulduğunda veya içe aktarıldığında denetlenir ve LCQC'nin kromatogram dosya
adlarında seri numaralarını bulmasını sağlar.

**Şablon karakterleri**
: **#** bir rakam; **@** bir harf; **?** bir harf veya rakam; **YYYY** bir yıl; **YY** iki rakam; **MM** bir ay
(01-12); **WW** bir hafta (01-53); **\*** harf, rakam, - veya _ dizisi; **\x** x karakterinin kendisi. Diğer her şey
kendisini ifade eder ve büyük/küçük harf fark etmez. Örnek: *C18-YYYY######*, *C18-2026000123* ile eşleşir. Şablon
yerine **re:** ve ardından bir düzenli ifade yazabilirsiniz.

**Bir numara uymadığında**
: *Uyar ve onay iste* (varsayılan): numara onaydan sonra kaydedilir ve istisna olarak işaretlenir (*Şablona uymayan seri
numaraları* filtresi). *Reddet*: numara kaydedilemez. Şablonu değiştirmek kayıtlı numaraları hiçbir zaman değiştirmez.
Bir şablonu kaydetmeden önce denemek için **Test için bir numara yazın** alanına bir numara yazın.

#### Ürünler ve test yöntemleri
Bir **ürünün** parça numarası, adı, serisi, durağan fazı ve boyutları (uzunluk, iç çap, partikül ve gözenek boyutu)
vardır; o ürünün bir kolonu bir analize bağlandığında LCQC bunları rapora yazar. Ürün ayrıntısı, ürün için **kullanılan
tüm lotları** kolon sayılarıyla listeler. Kolonu olan bir ürünü düzenlemek bir neden gerektirir.

Bir **test yönteminin** **sürümleri** vardır. *Mevcut ayarlardan yeni sürüm*, LCQC'nin şu anda kullandığı ayarları
(Kaydet/yükle'nin bir yöntem dosyasını kaydettiği gibi) sekme 9'daki test koşulları (hareketli faz, akış hızı, sıcaklık,
enjeksiyon hacmi, sevkiyat fazı) ve bir değişiklik notuyla birlikte saklar. Seri, parça ve lot numaraları, açıklama,
operatör, belge numarası, karşı basınç ve kolon boyutları bir yöntem sürümünde asla saklanmaz; böylece başka bir
kolonun raporuna geçemezler. Bir sürüm **onaylanana** kadar **taslaktır**; bir sürümü onaylamak önceki onaylı sürümü
kullanımdan kaldırır ve onaylı bir sürüm değiştirilemez. *Uygulamaya yükle* bir sürümün ayarlarını ve test koşullarını
uygular. Ürünün **varsayılan test yöntemini** belirleyin; LCQC o ürünün her kolonu için onaylı sürümünü önerir.

#### Lotlar
**Yeni lot**: lot numarası (serisinin lot şablonuyla denetlenir), malzeme, üretim tarihi, tedarikçi ve tedarikçi lotu. Lot, dolgu malzemesi lotudur (dökme dolgu malzemesi): numarası raporlara ve
sertifikalara yazılır. Tür (*dolgu malzemesi lotu* veya *dolum lotu* = dolgulu kolonlardan oluşan bir lot) ve üst lot yalnızca
veritabanında zaten iki düzeyli lotlar, yani dolum lotları veya üst lotu olan lotlar varsa (örneğin bir içe aktarmadan sonra) gösterilir. **Sertifika ekle**, sertifika dosyasını lotla birlikte arşivler. Bir lot *açık*, *bloke* veya *kapalı*
olur: bloke bir lottan yeni kolonlar bir neden gerektirir ve sevk edilemez; kapalı bir lota yeniden açılana kadar yeni
kolon eklenemez.

Lot sayfası kolonlarını kutucuklar halinde ve **Sonuçlarını** gösterir: her kolonun geçerli testi ve anahtar metrikler
(metriği ve piki seçin: k değeri en az 1 olan pikler arasında en düşük veya en yüksek değer — böylece ölü zaman
işaretçisi asla belirleyici olmaz —, artı eksi %3'lük bir alıkonma süresi penceresi ya da bir pik numarası),
istatistikler (n, ortalama, SS, BSS %, min., maks.), ortalama ve artı eksi 3 SS çizgileriyle bir eğilim grafiği ve bir
CSV dosyası. **İleriye doğru izleme**, lottan yapılan her şeyi listeler. **Bu lotun kolonlarını test et...** lotun
kolonları için bir toplu iş başlatır: dosyalarının bulunduğu klasörü seçin, seri numarası listesini kontrol edin,
işlemi çalıştırın, sonuçları gözden geçirin, ardından kaydedin ve sertifikaları talep edin.

#### Kolonlar
**Yeni kolonlar**: ürünü ve lotu seçin (oluşturmak için yeni bir lot numarası yazın), tarihi, dolum istasyonunu,
donanım lotunu ve dolduranı girin; ardından ya **İlk seri no + adet** (LCQC serinin sıradaki boş seri numarasını önerir;
son rakam grubu basamak sayısını koruyarak artar) ya da her satıra bir tane olacak şekilde yapıştırılan veya okutulan bir
**liste** kullanın. Her seri numarası yazılmadan önce denetlenir: ✓ yeni, ⚠ şablona uymuyor, ✗ zaten var (numaranın ait
olduğu ürün de gösterilir); seri numaraları tüm şirkette benzersizdir.

Kolonlarını duruma göre renklendirilmiş **kutucuklar** halinde görmek için **bir lot** seçin: dolduruldu (gri), testte
(mavi), uygun (yeşil), uygun değil (kırmızı), sevk edildi (mor), iade edildi (turuncu). ↻ bir yeniden testi, ⚠ açık bir
dikkat işaretini gösterir. **Tablo** görünümü her filtreyi gösterir (ürün, lot, durum, dikkat, tarihler, istasyon,
donanım lotu, sipariş referansı, şablon uyumsuzluğu).

Bir kolonun durumu analizlerini otomatik olarak izler (uygun, uygun değil, testte). Elle değişiklikler (*Durumu
değiştir*) veritabanının izin verdikleriyle sınırlıdır ve çoğu bir neden gerektirir: *hurdaya ayrıldı* ya da analizi
olmayan, yanlış yazılmış bir seri numarası için *iptal edildi*. **Yeniden doldur**, uygun olmayan veya iade edilen bir
kolonu *dolduruldu* durumuna döndürür; seri numarası ve geçmişi korunur.

**Kolon kartı** (bir kutucuğa, tablo satırına veya arama sonucuna tıklayın) kolonu, sevkiyatlarını, analizlerini
(açma, indirme veya geçersiz sayma), belgelerini ve tam zaman çizelgesini gösterir. *Bu kolonu test et*, yükleyeceğiniz
bir sonraki kromatogram dosyasını bu kolona bağlar. ✎ pikleri elle düzenlenmiş bir analizi; **1× Tek seferlik
spesifikasyon** ise belirleyici testi tek seferlik bir spesifikasyona göre değerlendirilmiş bir kolonu gösterir (yalnızca
LCQC içinde; sertifikası bu limitleri basar).

#### Eğilimler, dışa aktarma ve test karışımları (LCQC 1.4.0)
* Bir ürünün ayrıntısındaki **Eğilimler**, ürünün kontrol kartlarını Veritabanı > Eğilimler sayfasında açar; bir lotun
  başlığındaki **Ürün eğiliminde** bunları bu lot vurgulanmış olarak açar.
* Bir lotun başlığındaki **LIMS için dışa aktar...**, lotun ve alt lotlarının analizlerini CSV, JSON veya ANDI
  kromatogramları olarak yazar (veritabanı salt okunur açıkken de).
* **Test karışımından yeni yöntem...** (Ürünler ve yöntemler, test yöntemleri), yerleşik bir standart test karışımından
  (NIST SRM 870, Engelhardt, Tanaka) bir test yöntemi oluşturur ve taslağını yöntem düzenleyicisinde açar.
* Kolonda standart bir test karışımının analizleri varsa kolon kartı, Tanaka radar grafiğiyle birlikte bir **Test
  karışımı profili** gösterir.

Bunların her birinin kendi yardımı vardır.

#### Sertifikalar
Her kolon yalnızca sertifikayla sevk edilir. **Toplu iş ile test et...** bir dosya klasöründen birçok kolonu test eder;
**Sertifikaları talep et...** listelenen ve uygun olup sertifikası olmayan her kolon için bir sertifika talep eder (her
kolon denetlenir; reddedilenler nedenini gösterir). **Geçti, sertifika yok**, **Onay bekliyor** ve **Sertifika gözden
geçirilmeli** filtreleri bu kolonları listeler (örneğin bir lot, ardından *Geçti, sertifika yok*, ardından
*Sertifikaları talep et...*); **Tek seferlik spesifikasyon** tek seferlik bir spesifikasyona göre test edilen kolonları
listeler. Kutucuklarda ✓ düzenlenmiş bir sertifikayı, ⧗ onay bekleyen bir sertifikayı, ! gözden geçirilmesi gereken bir
sertifikayı gösterir.

Kartın **Sertifikalar** bölümü kolonun tüm sertifikalarını numarası, revizyonu, durumu, dil kopyaları (her dil için bir
indirme bağlantısı), düzenlenme tarihi, imzalayanı ve doğrulama koduyla listeler. Düzenlenmiş bir sertifika için: **Dil
ekle** (aynı numara ve doğrulama koduyla başka bir dil kopyası), **Yeniden düzenle** (aynı numara, sonraki revizyon; yenisi
onaylanınca eskisinin yerini alır) ve **İptal et** (sertifika hiç var olmamalı). Yerini başkasına bırakmış ve iptal
edilmiş sertifikaların üstü çizilidir. Kırmızı bir şerit, sertifikanın artık kayıtla uyuşmadığını gösterir (dayandığı
bir analiz değişti): yeniden düzenleyin veya iptal edin. Onay bekleyen talepler **Geri çek** ile listelenir; **Sertifika
talep et** tüm kurallar izin verdiğinde görünür. Bir sertifika numarası veya doğrulama kodu aramak, o sertifika
işaretlenmiş olarak kolonun kartını açar.

#### Sevkiyat ve iadeler
**Sevk et**: sipariş (veya teslimat) referansını girin, ardından seri numaralarını tek tek okutun ya da bir lotun tüm
uygun kolonlarını ekleyin. Her satır ✓ ya da neden sevk edilemediğini gösterir (uygun değil, lot bloke, zaten sevk
edildi, açık dikkat işareti, bulunamadı, düzenlenmiş sertifika yok, sertifika gözden geçirilmeli, sertifika şablonu
yok). Daha önce iade edilmiş bir kolonu yeniden sevk etmek bir neden gerektirir. Sevk edilemeyen kolonlar listede kalır.
Kaydıyla uyuşan düzenlenmiş bir sertifikası olmayan bir kolonu sevk etmenin yolu yoktur.

**İade** (karttan ya da İade düğmesi ve okutma ile): tarih, RMA veya şikâyet referansı ve neden. İade sevkiyatta
saklanır. **Sevkiyatı geri al** (yanlışlıkla yapılmış bir sevkiyat) bir neden gerektirir; sevkiyat geçmişte üstü çizili
olarak kalır. Bir kolonun her sevkiyatı saklanır; böylece geri çağırmada kolonun gittiği her sipariş bulunur.

#### Dikkat
**Sevk edilmiş veya iade edilmiş** bir kolonun uygun testi sonradan uygun değil sayılırsa, geçersiz sayılırsa, başka bir
kolona bağlanırsa veya değiştirilirse kolon bir **Dikkat** işareti alır. **Dikkat** düğmesi bu kolonları listeler.
Prosedürünüze göre müşteriyi bilgilendirin, ardından kartı açın ve dikkat işaretini bir nedenle (ne yapıldığını
yazarak) **kapatın**.

#### Cihaz kalifikasyonu
Bir cihaz kalifikasyonunu taşıyabilir: **Kalifikasyon geçerlilik tarihi** (geçmiş bir tarih *süresi dolmuş* olarak
işaretlenir) ve **Kalifikasyon belgesi** (örneğin OQ/PQ rapor numarası). İkisi de isteğe bağlıdır; yalnızca *Ayarlar >
Sertifikalar* kalifiye bir cihaz gerektirdiğinde denetlenir.

#### Cihazın bant genişlemesi (LCQC 1.5.0)
Bir cihaz, kolon yerine ölü hacmi sıfır bir bağlantı parçasıyla ölçülen kendi bant genişlemesini de taşıyabilir:
**Kolon dışı hacim (µL)**, **Kolon dışı varyans (µL²)**, ölçüldüğü akış hızı ve tarih (Tanımlar, *Düzenle*; ya da
ölçümden hemen sonra 8. sekmede, Teorik Plakalar, **Bir cihaza kaydet...**). Bu cihazda çalıştırılan bir toplu iş, bu
değerleri cihaza göre düzeltilmiş plaka sayıları (Nc) için kullanır; 8. sekme bunları **Bir cihazdan...** ile alır.
Dördü de isteğe bağlıdır ve her değişiklik cihazın geçmişinde saklanır. LCQC 1.4.0 ile oluşturulmuş bir veritabanı bu
alanları yükseltildiğinde kazanır.

#### CSV veya Excel'den içe aktarma
**İçe aktar...**, ürün serilerini, ürünleri, lotları, kolonları, cihazları veya test karışımlarını bir .csv, .txt,
.xlsx veya .xls dosyasından okur. İlk satır sütun adlarını içerir; İngilizce, Rusça ve Türkçe adlar otomatik olarak
eşleştirilir (*Serial*, *S/N*, *Серийный номер*, *Seri No*...) ve her eşleştirme değiştirilebilir. Virgül veya noktalı
virgül, ondalık virgül ve UTF-8 ya da Windows metni tanınır; tarihler YYYY-AA-GG, gg.aa.yyyy, gg/aa/yyyy veya Excel
tarihleri olabilir. *Şablonu indir* beklenen başlıkları verir.
**Satırları denetle**, hiçbir şey yazılmadan önce her satırı yeni, doldurulacak, atlanacak veya hatalı olarak nedeniyle
gösterir. **İçe aktar** geçerli satırları yazar; kaynak dosya veritabanıyla birlikte arşivlenir ve içe aktarılmayan
satırlar nedenleriyle indirilebilir. Eski kolonlar durumlarıyla (uygun, uygun değil, sipariş referansıyla sevk edildi,
hurdaya ayrıldı) ve lot olmadan içe aktarılabilir.

#### Salt okunur
Veritabanı salt okunur olduğunda (yazma izni yok, daha yeni bir LCQC ile oluşturulmuş, yükseltme gerekiyor, taşınmış,
bu yolda başka bir veritabanı var ya da bu bilgisayarın daha önce gördüğünden eski) düzenleme düğmeleri soluk görünür ve
neden sayfanın üstünde gösterilir. Arama, görüntüleme ve raporlar çalışmaya devam eder.
