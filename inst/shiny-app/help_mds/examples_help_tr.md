### Demo veritabanı ve örnek dosyalar

LCQC, kendi veritabanınıza dokunmadan Veritabanı sekmesinin tamamını denemeniz için örnek verilerle gelir: bir **demo
veritabanı** ve ona ait **örnek dosyalar**. Tüm veriler sentetiktir ve LCQC tarafından üretilir: gerçek kolon, lot veya
müşteri yoktur.

#### Demo veritabanında neler var

* *Demo C18* ürün hattının (seri numaraları DC18-####) **DEMO-C18-150** ürünü (C18, 150 x 4,6 mm, 5 µm).
* Test karışımı ön ayarından oluşturulan **NIST SRM 870 column performance test** test yöntemi. Sürüm 1'de karışımın
  parametreleri sınır içermeyen bilgi spesifikasyonlarıdır. Onaylı sürüm 2'de bunların dördüne, ölçülen verilerden
  belirlenmiş gibi serbest bırakma sınırları konmuştur: etilbenzenin k değeri 2,85-3,25, metilen seçiciliği α
  1,470-1,540, etilbenzenin plaka sayısı N ≥ 9000 ve amitriptilinin asimetrisi As ≤ 1,80.
* Dört **Tanaka** yöntemi (karakterizasyon: yalnızca bilgi parametreleri, hiçbir zaman karar vermez).
* Varsayılan olarak ayarlanmış onaylı bir sertifika şablonu ("LCQC demo columns" şirketi) ve imza yetkilisi olarak **siz**;
  böylece sertifikaları kendiniz onaylayabilirsiniz.
* 2026 yılının temmuz, eylül ve kasım aylarında toplu test edilmiş, her birinde 8 kolon test edilmiş **DEMO-1**,
  **DEMO-2** ve **DEMO-3** lotları (DEMO-3'te ayrıca test edilmemiş DC18-0025 de var: tekrar enjeksiyon örneğinin
  kolonu). DC18-0013 plaka sayısı nedeniyle başarısız oldu. Geçen kolonların sertifikaları vardır; yalnızca
  DEMO-3'ün iki kolonu **Onaylar** sayfasında bekler. DEMO-1'in beş kolonu sevk edilmiştir (sipariş SO-DEMO-1001).
* DEMO-3 lotu **kayıyor**: alıkonması daha yüksek. Sınırları DEMO-1 ve DEMO-2 üzerinde sabitlenmiş, kaydedilmiş k
  (etilbenzen) kontrol kartında noktaları, spesifikasyon içinde kalsa da kontrol dışıdır.
* DC18-0004, DC18-0012 ve DC18-0020 kolonlarının Tanaka analizleri (her lottan bir kolon).
* **DEMO-A** lotu: DC18-0101 ile DC18-0110 arası 10 kolon; kayıtlı, henüz test edilmemiş. Örnek dosyalar onları test
  eder.

#### Örnek dosyalar

Kromatografi veri sistemlerinin üreticiden bağımsız biçimi olan ANDI dosyaları (.cdf). Her dosya kolonunu Sample ID
alanında belirtir.

* **srm870-lot-A**: DEMO-A lotunun 10 kolonunda SRM 870, kolon başına bir dosya. DC18-0107'de amitriptilin kuyruklanır
  (As 1,80'in üzerinde) ve kolon başarısız olur; diğer dokuzu geçer.
* **srm870-replicates**: bir tekrar enjeksiyon grubunun ortalaması ve %RSD'si için DC18-0025'in (DEMO-3 lotu) beş
  enjeksiyonu.
* **tanaka**: DC18-0004, DC18-0012 ve DC18-0020'nin dört Tanaka analizi.

Sekme 1'de *Örnek Veri Yükle* (veri kaynağı *Cihaz Dosyası*) SRM 870 ve Tanaka dosyalarını da sunar.

#### Adım adım

1. **Demo veritabanını açın.** Veritabanı olmadan Veritabanı sekmesinde: *Demo veritabanını aç...* (bir veritabanı
   açıksa önce *Ayarlar* > *Bağlantıyı kes*; veritabanınız değişmez). Başka bir yeni veya boş klasör seçmezseniz
   klasör *Belgeler\LCQC demo* olur; *Oluştur ve aç* yaklaşık bir dakika sürer. Orada zaten bir demo veritabanı varsa:
   *Mevcut olanı aç* veya baştan başlamak için *Yeniden oluştur* (yalnızca demonun kendi dosyaları değiştirilir).
2. **Yeni lotu test edin.** *Lotlar* > DEMO-A > *Bu lotun kolonlarını test et...*. İlk adımda *SRM 870 test
   karışımı: 10 kolonluk yeni bir lot (lot DEMO-A)* örnek setini bırakın ve *Örnek dosyaları kullan*'ı seçin: LCQC
   setin 10 dosyasını kendi klasörlerinizden birine kopyalar ve lotu seçer; yöntem sürümü (SRM 870 v2) üründen gelir.
   *Sonraki*: her dosya kolonunu Sample ID ile bulmuştur. Yeniden *Sonraki*, çalıştırma ayarlarını kontrol edin,
   ardından *Çalıştır*.
3. **İnceleme.** Dokuz kolon geçer; DC18-0107 amitriptilin asimetrisi nedeniyle başarısız olur. Kromatogram, değerler
   ve işaretler için bir satırı açın. *Toplu iş raporu* toplu işin PDF'idir.
4. **Kaydet ve sertifikaları talep et.** Toplu iş kaydedilir ve geçen her kolon için bir sertifika talep edilir.
5. **Onaylayın.** *Onaylar* sayfasında talepleri seçip *Onayla*'ya basın: imza yetkilisi sizsiniz. Ardından kolon kartı
   sertifikayı gösterir; *İzlenebilirlik* > *Sertifika PDF'ini doğrula* bir sertifika PDF'ini veritabanıyla
   karşılaştırır.
6. **Eğilimler.** *Eğilimler* > DEMO-C18-150. k (etilbenzen) kartı DEMO-3 lotunu kontrol dışı, DEMO-A'yı yeniden
   merkezde gösterir. As (amitriptilin) kartı DC18-0107'yi spesifikasyon dışında gösterir. *Spesifikasyon sınırları
   öner...* verilerden sınır önerir (örneğin bir bilgi parametresi için).
7. **LIMS için dışa aktar.** Toplu işler, Lotlar veya Analizler sayfasındaki *LIMS için dışa aktar...* CSV, JSON veya
   ANDI dosyaları yazar.
8. **Test karışımı profili.** DC18-0020'yi arayın ve kolon kartını açın: *Test karışımı profili* Tanaka parametrelerini
   ve radar grafiğini gösterir. İlk lottaki DC18-0004 ile karşılaştırın.
9. **Bir tekrar grubu.** *Toplu işler* > *Yeni toplu iş...*: *SRM 870 test karışımı: bir kolonun 5 enjeksiyonu* örnek
   setini seçin ve *Örnek dosyaları kullan*'a basın (DEMO-3 lotu seçilir). DC18-0025'in beş dosyası, enjeksiyonların
   ortalamasıyla değerlendirilen tek bir tekrar grubu oluşturur. Kaydettikten sonra Analizler sayfasında beş analizi
   seçin: *Tekrar enjeksiyon istatistikleri* her değerin ortalamasını ve %RSD'sini gösterir.

Kendi veritabanınıza dönmek için: *Ayarlar* > *Değiştir...* ile onu seçin (veya *Bağlantıyı kes*, ardından kurulum
kartında açın). Demo veritabanı klasöründe kalır: artık gerekmediğinde klasörü silin.

#### R'de

```r
lcqc_examples()                                             # örnek setleri
lcqc_example_path("srm870-replicates", copy_to = tempdir())  # toplu iş olarak çalıştırmak için bir kopya
d <- lcqc_db_demo(file.path(tempdir(), "LCQC demo"))         # demo veritabanı
```
