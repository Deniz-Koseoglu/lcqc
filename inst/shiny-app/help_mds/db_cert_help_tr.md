### Sertifikalar ve onaylar

Her kolon bir test sertifikasıyla sevk edilir. Sertifika, kolon testinin spesifikasyonuna göre **otomatik "uygun"
kararına** dayanır (yöntem sürümünün spesifikasyonu veya tek seferlik spesifikasyon); elle verilen veya değiştirilen
bir karar hiçbir zaman sertifikalandırılmaz. Sertifika önce talep edilir (**Sertifika talep et**), sonra etkin bir imza
yetkilisi tarafından onaylanır (**Onayla**). Numara talep sırasında ayrılır; PDF dil kopyaları onayda oluşturulur.

#### Sertifika talebi
**Kontroller**
: Diyalog, hiçbir şey yazılmadan önce tüm kuralları kontrol eder: sertifikanın dayandığı test (güncel, bu kolon için
kaydedilmiş, kolonun belirleyici testi), otomatik karar, engelleyici işaretler, kolon ve lotu, yöntem sürümü, test
karışımı, şablon ve dilleri, başka bir sertifika veya bekleyen talep olmaması. Her kural ✓ (sağlandı), ⚠ (izin
veriliyor, notla) veya ✗ (izin verilmiyor, nedeniyle) gösterir. **Yeniden kontrol et**, girdiklerinizle kontrolü
tekrarlar.

**Onaylanması gereken işaretler**
: Test kaydedilirken kimsenin onaylamadığı engelleyici bir işaret burada bir gerekçe ister. Elle düzenlenen pikler
için **Uygula** sırasında verilen gerekçe doldurulur ve testin elle düzenlemeler olmadan alacağı otomatik karar
gösterilir.

**Sapma**
: Testin ayarları yöntem sürümünden farklıysa veya test karışımının süresi dolmuşsa, sertifika için bir sapma
referansı (kendi numaranız, ör. DV-0042) ve gerekçe gerekir. Sertifika bu durumda sapmayla basılır.

**Gerekçe**
: Sevk edilmiş veya iade edilmiş bir kolon ya da bloke bir lot için gerekçe gerekir.

**Önizleme**, PDF'i basılacağı haliyle, "Önizleme – sertifika değildir" işaretiyle ve numarasız gösterir.

**Sertifikaları talep et (birden fazla kolon)**
: Kolonlar sayfasından: listede görünen, uygun bulunmuş ve sertifikası olmayan her kolon için kontrol sonucuyla bir
satır. Talep edilebilen kolonlar birlikte talep edilir; diğerleri
nedeniyle listede kalır.

#### Onaylar sayfası
Bekleyen talepler: otomatik karar, engelleyici işaretler ve kaçının onaylandığı, varsa sapma, talep eden ve ne kadar
önce, toplu iş. Toplu iş numarasına (B-000012, b12 veya 12), lota ve ürüne göre filtreleyin. Sekmedeki sayıyı etkin
imza yetkilileri görür.

**Onayla**
: Bir veya birden fazla talep seçin. Diyalog her biri için kararı, işaretleri ve onaylarını, spesifikasyon
sonuçlarını, varsa sapmayı ve onayınızın **kendi kendine onay** olup olmayacağını (talebi siz yaptınız veya dayandığı
testi siz kaydettiniz) gösterir. Kendi kendine onaya izin verilir ve kaydedilir; ancak **her zaman ikinci kişi** açıksa
(Ayarlar > Sertifikalar) bu talepler reddedilir ve beklemede kalır. Onaylama arka planda çalışır (ilerleme durum
çubuğunda görünür); sonunda sonuçlar listelenir ve **Sertifikaları indir (zip)** PDF'leri bir dizinle verir.

**Reddet** (imza yetkilileri) ve **Geri çek** (talep eden veya imza yetkilisi)
: Talebi bir gerekçeyle kapatır; yeni bir sertifikanın numarası geçersiz olur. Testi veya şablonu talepten sonra
değişen bir talep onaylanamaz: **Geri çek ve yeniden talep et** kullanın.

Yalnızca etkin imza yetkilileri onaylar veya reddeder. Diğerleri listeyi salt okunur görür ve kendi taleplerini geri
çekebilir.

#### Düzenlendikten sonra: yeniden düzenleme, iptal, dil ekleme
**Yeniden düzenleme**: sertifika hatalı ama test doğru (yazım hatası, şablon, yeniden test). Aynı numarayla yeni bir
revizyon talep edilir ve her talep gibi onaylanır; onaylandığında eski revizyon "yerine yenisi geçti" olur.

**İptal**: sertifika hiç var olmamalı (yanlış kolon, yanlış veri). Numarası kullanılmış olarak kalır. Sevk edilmiş
bir kolon için diyalog sevkiyatları listeler; müşterinin ne zaman ve nasıl bilgilendirildiğini kaydedin.

**Yeniden test**: yeni bir enjeksiyon, yeniden test olarak kaydedilir; sertifika ondan talep edilir (veya yeniden
düzenlenir).

**Dil ekle**: aynı sertifikanın başka bir dil kopyası; sertifikalandırılan bilgilerden, aynı numara ve doğrulama
koduyla oluşturulur. Onay gerekmez.

#### Sertifika doğrulama
Bir müşterinin sertifikası, üzerinde basılı **doğrulama kodu** veya numarasıyla arama kutusunda ya da **Sertifika
PDF'ini doğrula** (İzlenebilirlik sayfası) ile kontrol edilir: dosya bu veritabanının düzenlediği tüm kopyalarla
karşılaştırılır. "Orijinal", dosyanın düzenlenmiş bir kopya olduğu anlamına gelir. Yeniden kaydedilmiş, damgalanmış
veya değiştirilmiş bir PDF "düzenlenen kopya değildir": doğrulama koduyla kontrol edin; kod sertifikayı yine de bulur.
Yerine yenisi geçmiş veya iptal edilmiş bir sertifika bunu belirtir.

Elle yapılan pik düzenlemeleri sertifikaya veya PDF rapora hiçbir zaman basılmaz; veritabanı kaydında kalır.
