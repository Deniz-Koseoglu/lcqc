### Bir analizi kolona bağlama ve veritabanına kaydetme

Bir veritabanı kurulduğunda her analiz veritabanındaki bir **kolona** bağlanabilir ve onunla birlikte kaydedilebilir.
Analiz dosyası veritabanı arşivinde değiştirilmeden saklanır; sonuçları, kararı ve kolonun önceki testleriyle ilişkisi
kaydedilir ve kolonun durumu buna göre güncellenir.

#### Bağlantı tek bir kromatogram dosyasına aittir
**Kolonun bulunması**
: Bir kromatogram dosyası yüklendiğinde LCQC, kayıtlı bir seri numarasını sırasıyla dosyanın **Sample ID**, **Sample
Name** alanlarında ve **dosya adında** arar: metnin tamamı veya bir parçası (`_`, boşluk, nokta ve tirelerden
bölünerek), bir ürün serisinin seri numarası şablonuyla bulunan bir seri numarası ya da metnin içinde geçen en uzun
kayıtlı seri numarası. Durum çubuğundaki kolon etiketi bulunan kolonu gösterir, örneğin *C18-2026000123 · 50015-150 ·
lot L2612 · Kolon uygun (2)*. Tıklandığında kolon kartı açılır; **×** bağlantıyı kaldırır.

**Yeni bir dosya bağlantıyı sıfırlar**
: Her yeni dosya bağlantısız başlar, ardından kolon o dosya için belirlenir. Böylece B kolonunun dosyası hiçbir zaman A
kolonunun seri numarasıyla kaydedilmez. Kolon kartındaki **Bu kolonu test et**, adı ne olursa olsun yükleyeceğiniz
yalnızca bir sonraki dosyayı o kolona bağlar.

**Hiçbir şey bulunamadı**
: Etiket *Kolon yok* gösterir: seri numarasını içine yazın veya okutun ve Enter'a basın. **9. sekmedeki Kolon Seri
Numarası alanında Enter** de aynı şekilde bağlar. Bir ürün serisinin şablonuna uyan ancak kayıtlı olmayan bir seri
numarası **Kaydet ...** olarak önerilir; birden fazla kolon eşleşirse etiket seçmenizi ister.

**Bağlantının doldurduğu alanlar**
: Bağlantı kayıtta bilinenleri yazar: 9. sekmedeki seri numarası, parça numarası, açıklama (ürün adı ve boyutları) ve
parti (lot) numarası, operatör (görünen adınız, yalnızca alan boşsa) ile 8. sekmedeki kolon uzunluğu, iç çap ve
partikül boyutu. Bu alanlar izlenir: bir sonraki dosya başka bir kolona bağlandığında, hâlâ bağlantının yazdığı değeri
taşıyan bir alan yeni kolonun değeriyle değiştirilir (hiçbir şey bağlı değilse temizlenir). Sizin yazdığınız bir alan
korunur ve bir bildirimde listelenir: **Önceki dosyadan kalan rapor alanları**, **Temizle**, **Koru** ve kayıtta başka
değerler varsa **Kayıttaki değerleri kullan** düğmeleriyle.

#### Yöntemi uygula
Kolonun ürününün onaylı bir test yöntemi varsa ve geçerli ayarlar ondan farklıysa etiket **Yöntem: ... Uygula**
önerir. Uygula, yöntemin ayarlarını ve test koşullarını (hareketli faz, akış, sıcaklık, enjeksiyon hacmi, sevkiyat
fazı) yükler; çalıştırmaya özgü alanları (seri, parça ve parti numaraları, açıklama, operatör, belge numarası, karşı
basınç, kolon boyutları) asla yüklemez. Kaydet/yükle ile elle yüklenenler dahil herhangi bir yöntem yüklendikten sonra
bağlı kolonun değerleri yeniden yazılır.

#### Kaydetme
**Veritabanına kaydet** (başlıkta, Kaydet/yükle'nin yanında) iletişim kutusunu açar: kolon, ilişki, yöntem uyumu,
cihaz, test karışımı, analist, 9. sekmenin spesifikasyon metinleriyle birlikte anahtar sonuçlar, karar (**UYGUN**,
**UYGUN DEĞİL** veya **Sonra karar ver**), ek olarak 9. sekmede oluşturulan PDF raporu, amaç ve yorum. Uyarılar
**Kaydet**'e tıklamadan önce gösterilir; gerekçe gerektirenler için bir gerekçe kutusu vardır.

**Cihaz**
: Bir cihazın *eşleşme metni* dosyadaki cihaz adında (veya dosya adında) bulunursa önceden seçilir (**Cihaz
dosyadan alındı**). Aksi halde bu bilgisayarın son cihazı önceden seçilir ve **Cihaz doğrulanmadı** olarak işaretlenir.

**Rapordaki seri numarası**
: 9. sekmedeki seri numarası, analizin kaydedildiği kolondan farklıysa iletişim kutusu bunu belirtir ve bir tıklama
ister: **Raporda ... kullan** veya **Raporu olduğu gibi bırak**.

**Karar**
: Ürünün test yönteminde spesifikasyon yoksa karar sizindir; iletişim kutusu sonuçları 9. sekmenin spesifikasyon
metinlerinin yanında gösterir. Bir kararın daha sonra değiştirilmesi gerekçe gerektirir ve kaydedilir.

**Elle düzenlenen pikler**
: İletişim kutusu, yöntemin yanında 4. sekmede kaç pikin elle düzenlendiğini (*Elle düzenlenen pik sayısı: 2
(birleştirildi 1)*) ve kaç pikin hariç tutulduğunu gösterir. PDF raporu bu düzenlemeleri hiçbir zaman göstermez;
veritabanı bunları analizle birlikte saklar.

#### Spesifikasyonlarla (LCQC 1.4.0)
Ürünün test yönteminin sürümünde spesifikasyonlar varsa sonuçlar **spesifikasyon tablosuna** dönüşür: analit,
parametre, spesifikasyon, yazdırıldığı şekliyle değer, sonuç ve sorun; tablonun üstünde **otomatik karar**, altında
**işaretler** yer alır. İletişim kutusu analizi, kolon etiketindeki **Uygula** ile uygulanan yöntem sürümüne göre
denetler ve kaydeder ("uygulanan sürüm" olarak gösterilir); böyle bir sürüm yoksa ürünün varsayılan yönteminin onaylı
sürümüne göre ("onaylı sürüm"). Giden kutusunda bekletilen bir analiz, sonradan kaydedildiğinde de uygulanan sürümünü ve
değiştirilmiş spesifikasyonunu korur.

**Karar**
: Otomatik karara göre önceden seçilir. **Eksik** (bir değer eksik, örneğin karşı basınç) kararı açık bırakır.
Otomatik uygun kararına karşı **UYGUN DEĞİL** bir gerekçe gerektirir. Otomatik uygun değil kararına karşı **UYGUN**
verilemez: bunun yerine spesifikasyonu değiştirin.

**Spesifikasyonu değiştir…**
: Bu testin spesifikasyonunu düzenlemek için açar: sınırlar, ondalık basamaklar ve her satırın kullanımı (serbest bırakma
için, yalnızca bilgi amaçlı, uygulanmaz). Test hemen yeniden değerlendirilir. **Yalnızca bu kolon için kullan**
değişikliği bu analiz için saklar (tek seferlik spesifikasyon; kolon LCQC içinde bir işaret alır); **Yeni spesifikasyon
olarak kaydet** yöntemin, sizin oturum adınızla onaylanan ve sonraki testlerin kullandığı yeni bir sürümünü oluşturur.
Her ikisi de bir gerekçe veya değişiklik notu gerektirir.

**Karşı basınç**
: Spesifikasyonda bir karşı basınç sınırı varsa ve analizde değer yoksa (9. sekme) gereklidir. Yöntemin biriminde
girin; test yeniden değerlendirilir.

**İşaretler**
: Engelleyici işaretler (örneğin belirsiz bir pik veya elle düzenlenen pikler) onay gerektirir: her işaret için bir
gerekçe. Elle düzenlenen pikler için kutu, pik düzenleyicide **Uygula** sırasında verilen gerekçeyi içerir ve işaretin
ayrıntısı testin **elle düzenlemeler olmadan** alacağı kararı gösterir. "Her zaman ikinci bir kişi" açıksa, uygun değil
sonucunu uygun yapan düzenlemeleri yapan kişi bunları onaylayamaz (kutu devre dışıdır).

**Kaydettikten sonra sertifika talep et**
: Sertifika kuralları karşılanacaksa işaretlidir: otomatik uygun kararı, tüm engelleyici işaretlerin onaylanmış olması,
kolona ve lotuna sertifika verilebilmesi ve onaylanmış bir sertifika şablonunun bulunması. Aksi halde devre dışıdır ve
nedenleri listelenir. Kayıttan sonra talep oluşturulur ve numarası gösterilir; bir onaylayıcı talebi onaylar.

#### Yeniden test veya yeniden işleme
**Yeniden işleme**
: Aynı enjeksiyonun (aynı ham kromatogram dosyası) örneğin başka bir integrasyonla yeniden işlenmesi. Kolonda bu
enjeksiyonun bir analizi zaten varsa ve veritabanından açılmış ya da bu oturumda daha önce kaydedilmiş bir analizi
yeniden kaydettiğinizde önceden seçilir. Yeniden işleme, tekrarladığı analizin yerini alır; önceki analiz görünür kalır.

**Yeniden test**
: Analizleri olan bir kolonda yeni bir enjeksiyon. Belirleyici analiz önceden seçilir; çalıştırma bir yeniden test
değilse işareti kaldırın. Yeniden test, tekrarladığı testin yerine kolonun durumunu belirler. **Yeniden test nedenini**
seçin (cihaz arızası, kolon dengelenmemiş, enjeksiyon hatası, OOS araştırması, diğer); zorunludur.

**Sertifika dayanağı**
: Yeniden test edilen veya yeniden işlenen analiz, verilmiş bir sertifikanın dayanağıysa iletişim kutusu önce uyarır:
kayıttan sonra bu sertifika gözden geçirilmelidir.

#### Veritabanına ulaşılamadığında: giden kutusu
Veritabanı klasörü çevrimdışıysa, meşgulse, taşınmışsa veya dosya kopyalanırken zamanında yanıt vermezse analiz bu
bilgisayarda bekletilir (**Beklet ve sonra kaydet**): analiz dosyası ve iletişim kutusunun değerleri, hedeflendikleri
veritabanıyla birlikte LCQC veri klasöründeki giden kutusuna konur. Veritabanı yeniden erişilebilir olduğunda Veritabanı
sekmesi kaç analizin beklediğini söyler; **Şimdi kaydet** her birini aynı iletişim kutusunda önceden doldurulmuş olarak
açar, böylece yeni uyarılar normal bir kayıttaki gibi ele alınır. Başka bir veritabanı için bekletilen bir analiz
reddedilir. LCQC veri klasörü yoksa giden kutusu da yoktur: iletişim kutusu analiz dosyasını indirmeyi önerir.
