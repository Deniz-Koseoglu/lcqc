### Standart test karışımları

LCQC kolon testi için üç standart test karışımı bilir: **NIST SRM 870** (kolon performans test karışımı, bir serbest
bırakma testi), **Engelhardt testi** ve **Tanaka testi** (dört analiz). Son ikisi bir sabit fazı karakterize eder;
serbest bırakma testi değildir. LCQC bunlardan alıkonma faktörlerini, seçicilikleri, tabaka sayılarını ve asimetriyi hesaplar. Hiçbir miktar
tayini yapmaz.

#### Test karışımından yeni yöntem
*Veritabanı > Ürünler ve yöntemler > Test yöntemleri > Test karışımından yeni yöntem...*

1. Karışımın iyi bir analizini 1-8. sekmelerde yükleyip işleyin (isteğe bağlı, ancak pik pencerelerini ayarlar).
2. Test karışımını ve analizi seçin. Tanaka testinin her biri kendi mobil fazına sahip dört analizi vardır: her analiz
   için bir yöntem oluşturun.
3. Test karışımının adını kullanmak için adı boş bırakın veya kendi adınızı yazın.
4. İsterseniz karışım şişesini kaydedin (lot numarası, son kullanma tarihi).
5. *Yöntemi oluştur*. LCQC yöntemi ve geçerli ayarlar, karışımın test koşulları, sertifika seçimleri, adlandırılmış
   pikler (İngilizce, Rusça ve Türkçe adlar, ölü hacim işaretleyicisi) ve sınır içermeyen bilgi spesifikasyonları olarak
   karışımın parametreleriyle bir **taslak** sürüm oluşturur.

Yüklü bir analizle, ölü hacim işaretleyicisi k < 0,3 olan ilk piktir ve diğer bileşikler ondan sonraki en büyük
piklerdir, beklenen sıralarıyla; her pencere tR +/- %3'tür. Analiz yoksa veya bir bileşiğin piki yoksa, adlandırılmış
pikler yöntem düzenleyicisinde pencere olmadan açılır: pencereleri ayarlayın ve *Tanımı kaydet*'e basın.

Onaylamadan önce pencereleri her zaman kontrol edin. Bazı kolonlarda pikler yer değiştirir (SRM 870'te amitriptilin ve
kinizarin). Tanaka 3. ve 4. analizlerinde benzilamin ölü hacme yakın elüe olur: ölü hacim işaretleyicisinin ve
benzilaminin doğru piklere sahip olduğundan emin olun.

Bazı koşullar orijinal makalelerle karşılaştırılamadı (örneğin Tanaka sıcaklığı ve tampon tuzları, Engelhardt çözücü
oranı). İletişim kutusu bunları listeler: kendi prosedürünüzle doğrulayın.

#### Spesifikasyonlar: karışımın parametreleri
Bir test karışımından oluşturulan yöntem, karışımın parametrelerini (örneğin pentilbenzenin k değeri, alfa CH2, alfa
T/O, N, As) **sınır içermeyen bilgi spesifikasyonları** olarak alır: bir test karışımının sınırları yalnızca deneysel
olarak, kendi kolonlarınızda belirlenebilir. Sürüm onaylandıktan sonra onunla kaydedilen her analiz değerlendirilir:
değerleri kaydedilir ve Eğilimlerde, kolon kartının profilinde ve temel metriklerde görünür; ancak serbest bırakma
sınırı olmadan test otomatik karar almaz (*Serbest bırakma spesifikasyonu yok* işareti), bu yüzden hiçbir kolon geçmez
ve ondan sertifika düzenlenmez.

Sınırları ölçülen verilerden belirlemek için: Veritabanı > Eğilimler, parametrenin kartı, *Spesifikasyon sınırları
öner...* (doğal süreç sınırları veya gözlenen aralık). Sınırlarla bir taslak sürüm oluşturulur; onu Ürünler ve
yöntemler bölümünde onaylarsınız. Yöntem düzenleyicisinde *Spesifikasyonlar > Test karışımının parametrelerini ekle*
kaldırılmış parametreleri yeniden ekler; orada yazılan sınır isteğe bağlıdır.

Seçicilikler alıkonma faktörlerinin oranlarıdır (*k oranı* metriği): sürüm, ölü süre olarak ölü hacim
işaretleyicisiyle alıkonma faktörlerini hesaplar.

#### Bir analizi kaydetme
Karakterizasyon karışımından (Tanaka, Engelhardt) bir yöntemle yapılan analiz **Diğer** amacıyla kaydedilir (Kaydet
iletişim kutusu bunu önceden seçer), böylece bir kolonun serbest bırakılıp bırakılmayacağına hiçbir zaman karar vermez.

#### Test karışımı parametreleri (Analizler)
Analizleri seçin ve *Test karışımı parametreleri*'ne basın: her parametre için bir satır ve her analiz için bir sütun
içeren bir tablo. Tanaka testi için bir radar grafiği kolonları üst üste gösterir (en fazla 8); bir kolonun
analizlerinin ortalaması alınır. Her eksen 0'dan gösterilen en büyük değerin 1,1 katına kadar gider. *CSV dışa aktar*
tabloyu kaydeder.

Tablodaki mesajlar: *Analiz yapılmadı* (o analizin bir kaydı yok), *Pikler tanımlanmadı* (analizde karışımın
adlandırılmış pikleri yok), *Adlandırılmış pik bulunamadı* (pik penceresinde değildi), *Değer hesaplanmadı* (adım bir
değer vermedi).

#### Kolon kartı
Bir kolonun kartı, kolonun bir test karışımı analizi olduğunda bir **Test karışımı profili** bölümü gösterir: her
analiz için en yeni geçerli analiz (tekrar enjeksiyon grubunun ortalaması) ve Tanaka radar grafiği.
