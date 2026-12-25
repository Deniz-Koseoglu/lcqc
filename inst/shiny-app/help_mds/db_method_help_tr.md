### Yöntem sürümleri: pikler ve spesifikasyonlar

Bir **test yöntemi sürümü**, kolon testi için gereken her şeyi içerir: işleme ayarları (1-8. sekmeler), test
koşulları, test karışımının **adlandırılmış pikleri**, uygun/uygun değil kararını veren **spesifikasyonlar** ve
**sertifika seçenekleri**. Sürümü *Veritabanı > Ürünler ve yöntemler > Test yöntemleri* bölümünde seçin: tanımı sürüm
bilgilerinin altında gösterilir. Taslak düzenlenebilir; onaylı veya kullanımdan kaldırılmış bir sürüm salt okunur
gösterilir (değiştirmek için yeni bir sürüm oluşturun).

#### Çalışma penceresinden yöntem oluşturma
1. İyi bir test kromatogramını 1-8. sekmelerde işleyin ve pik adlarını 9. sekmeye yazın.
2. *Geçerli ayarlardan yeni sürüm*. En yeni önceki sürümün adlandırılmış pikleri, spesifikasyonları ve sertifika
   seçenekleri aynı pik soy bağıyla kopyalanır; böylece lot istatistikleri bir piki sürümler boyunca izler.
3. **Pikler** > *Pikleri yüklü kromatogramdan al*.
4. **Spesifikasyonlar** > *Spesifikasyonları 9. sekmeden al*, ardından eksik türler için eklenen satırları doldurun veya
   silin.
5. **Sertifika**: aşağıdaki seçenekler. *Tanımı kaydet*.
6. *Dosyalarda dene...* kayıtlı taslağı herhangi bir dosyada hiçbir şey kaydetmeden çalıştırır.
7. *Onayla*.

Standart bir test karışımı (NIST SRM 870, Engelhardt, Tanaka) için Ürünler ve yöntemler sayfasındaki **Test
karışımından yeni yöntem...**, adlandırılmış pikleri ve koşulları doldurulmuş taslağı oluşturur; taslak burada açılır.
Karışımın parametreleri (örneğin Tanaka'nın hidrofobikliği ve seçicilikleri) sınır içermeyen bilgi spesifikasyonları
olarak gelir; böylece onaylı sürümün analizleri değerlendirilir (değerler kaydedilir ve trendlerde izlenir, hiçbir
zaman geçmez). **Test karışımının parametrelerini ekle** (Spesifikasyonlar) kaldırılmış parametreleri yeniden ekler
(sınırlar isteğe bağlıdır). Sınırları daha sonra ölçülen verilerden belirleyin (Veritabanı > Eğilimler, *Spesifikasyon
sınırları öner...*). Test karışımı iletişim kutusunun yardımına bakın.

#### Pikler
Her adlandırılmış pik için bir satır: numara, adlar (EN, RU, TR), **rol** (ölü hacim işaretçisi, referans pik veya
analit), **tanımlama** şekli (alıkonma süresi penceresi veya alıkonma süresiyle tanımlanan bir **dayanak pike** göre
bağıl alıkonma penceresi), **hedef** ve pencerenin **başlangıç**-**bitiş** değerleri, pencerede **birden çok aday**
olduğunda ne yapılacağı, pikin **zorunlu** olup olmadığı, **sertifikada** yazdırılıp yazdırılmayacağı ve
konsantrasyon.

*Pikleri yüklü kromatogramdan al*, 9. sekmenin piklerini ve adlarını kullanır: pencere tR +/- %3, birden çok aday
işaretlenir (hiçbiri seçilmez) ve k < 0,3 olan ilk pik ölü hacim işaretçisi olur. Tabloda aynı adla bulunan bir pik
soy bağını korur. Grafikte pencereler renkli bantlar olarak gösterilir; hiçbir pencereye girmeyen tespit edilmiş
pikler (atanmamış pikler) kırmızıdır.

#### Spesifikasyonlar
Her spesifikasyon için bir satır: **metrik** (pik, pik çifti, kolon ve tekrarlı enjeksiyonlar olarak gruplanmış), pik
ve çiftler için ikinci pik, alışıldığı gibi yazılan **limitler** (*>= 12000*, *en az 12 000*, *0,90-1,30*, *< 2*,
*<= 180 bar*; ondalık virgül kabul edilir), yazdırılan ve karşılaştırılan **ondalık basamak** (boş: limitlerdeki
kadar), **kural** (sabit limit, **B** değeriyle uyumlaştırılmış %RSDmax veya daha az enjeksiyon için JP limiti),
etiketler, birim, **kullanım** (serbest bırakma: kararı belirler; yalnızca bilgi) ve sertifikada yazdırma.

*Spesifikasyonları 9. sekmeden al*, 9. sekmenin spesifikasyon metinlerini pik başına okur (ölü hacim işaretçisi atlanır;
Rs bir pik ile ondan önceki pik arasındadır) ve henüz bulunmayan türler için boş limitli satırlar ekler: k, Rs, alfa,
pik/vadi oranı, pik sayısı, alıkonma süresi penceresi ve geri basınç. Bunları doldurun veya çarpı ile silin.

Tablonun altında her satırın **yüklü kromatogramdaki değeri** ve sonucu gösterilir. %RSD satırları n = 3 / 4 / 5 / 6
enjeksiyon için limiti gösterir. %RSDmax bir miktar tayininin sistem uygunluğu içindir; kolon test karışımı için B'yi
laboratuvar seçer ve hesaplanan limit her zaman 2 ondalık basamak kullanır.

#### Sertifika
Asimetri (%5 yükseklikte kuyruklanma faktörü veya %10 yükseklikte b/a asimetri faktörü), teorik tabaka sayısı
(yöntem; kolon başına, metre başına veya her ikisi), çözünürlük yöntemi, sertifika şablonu (boş: varsayılan şablon),
beklenen enjeksiyon sayısı ve birden çok enjeksiyonda yazdırılan değer (ortalama veya her enjeksiyon), **dedeksiyon**
(onay için zorunlu), test karışımı, basınç birimi ve sistem basıncının çıkarılıp çıkarılmadığı, atanmamış pik eşiği
(varsayılan alanın %0,5'i) ve referans analiz (referansa göre alıkonma süresi sapması için gerekir).

*Sertifika önizlemesi* filigranlı önizlemeyi çizer: kayıtlı tanıma göre yüklü analizin bağlı kolonu için veya kolon
bağlı değilse örnek bir sertifika. Önizleme hiçbir zaman numaralandırılmaz.

#### Düzenleme sırasında kontroller
Her değişiklik hemen kontrol edilir. Sorunlar üç grupta listelenir ve hücreler işaretlenir:
- **Kaydetmeden önce düzeltin**: eksik veya tekrarlanan ad, geçersiz pencere, ikinci ölü hacim işaretçisi, tablodaki
  başka bir pik olmayan dayanak, okunamayan limit, bir spesifikasyonun andığı ancak tabloda olmayan pik.
- **Onaydan önce düzeltin**: dedeksiyon boş, tekrarlı enjeksiyon spesifikasyonları daha fazla beklenen enjeksiyon
  gerektiriyor, referans analiz eksik.
- **Onay için teyit gerekir**: zorunlu piklerin örtüşen pencereleri, serbest bırakma spesifikasyonları olan ve otomatik
  seçilen (en büyük veya en yakın) pik, farmakope kuralıyla yükseklik üzerinden %RSD.

*Tanımı kaydet* üç bölümü birlikte yazar. Sürüm bu arada başka bir bilgisayarda değiştirildiyse kayıt reddedilir:
*Değişiklikleri geri al* güncel değerleri gösterir. *Onayla*, üçüncü gruptaki her maddeyi teyit etmenizi ister;
teyitler onayla birlikte kaydedilir.
