### Pik Tespiti

Bu, LCQC içindeki açık ara en karmaşık modüldür ve 1 boyutlu verileri (yalnızca alıkonma süresi ve sinyal) 
kullanarak kromatografik pikleri otomatik olarak tespit etmek, filtrelemek ve sınıflandırmak için kullanılır. 
Pik tepeleri, dönüm noktaları, yükseliş noktaları ile başlangıç ve bitiş noktaları, özel ve endüstri standardı 
algoritmaların bir kombinasyonu kullanılarak belirlenir. Her yeni pik tespiti, sonraki sekmelerin sonuçlarını
(entegrasyon, dekonvolüsyon, pik simetrisi ve piklere dayalı performans metrikleri) siler; bunların yeniden
hesaplanması gerekir. Kolona özel metrikler ve viskozite korunur.

**Temel** sekmesi aşağıdaki seçenekleri içerir:
<br></br>

#### Genlik Eşiği Belirleme Yöntemi
Altında pik tespiti yapılmayan **genlik eşiğini** tahmin etmek için **bir veya birden fazla** yöntemin seçimi
(varsayılan: **Z-skorlar**). Birden fazla yöntem seçildiğinde, bunların genlik sınırlarının **ortalaması** kullanılır.
Mevcut yöntemler:

**Z-skorlar**
: Sinyalin hem hareketli ortalamasının hem de hareketli standart sapmasının global ortalama değerlerini hesaplar 
ve genlik sınırını hesaplamak için bir hassasiyet parametresi (**Genlik Limiti Hassasiyeti**, bkz. **Gelişmiş seçenekler**) kullanır:

$$ AmpLim = \overline{MX} + (1/sens)\times\overline{SD} $$

**Basit Kantiller**
: Genlik sınırı, sinyalin **Genlik Oranı** alanında verilen olasılık yüzdesindeki (**%0.001 ile %50** arası) kantili olarak belirlenir.

**Bağıl Farklılıklar**
: Önce giriş verilerinin kantil aralığını hesaplar, ardışık kantiller arasındaki maksimum farkı türetir, 
bu farkın belirli bir yüzdesinin (**Genlik Oranı**, **%0.001 ile %50** arası) aşıldığı en erken (en düşük) kantili bulur 
ve bu kantili genlik sınırı olarak kullanır.

**Genlik Oranı** (varsayılan **%5**) hem **Basit Kantiller** hem de **Bağıl Farklılıklar** tarafından kullanılır.
**Manuel Genlik Eşiği Kullan** seçeneği ise yukarıdaki yöntemlerin yerine sabit bir genlik eşiği kullanır (**Manuel Genlik
Eşiği**, 0 ile kromatogramın maksimum sinyali arasında).
<br></br>

#### Pik Kümelenmesini Tespit Et ve Azalt
Özel bir algoritma kullanarak kümelenmiş pik tepelerini tespit eder ve kaldırır (varsayılan olarak etkin): birkaç aday
tepe (ikinci türev minimumu) belirli bir minimum mesafeden (tahmini pik genişliğinin dörtte biri, ancak en az 10 veri
noktası) daha yakınsa, bunlardan yalnızca biri tutulur – eşleşen bir sinyal maksimumu olan, yoksa ortadaki.
<br></br>

#### Türev bazlı pik algılama yöntemi
Pik tespiti için kullanılacak alt (düşük) ve üst (yüksek) birinci/ikinci türev eşiklerinin hesaplanma yöntemi
(varsayılan: **Gürültü çekirdeği tahmini**). Eşikler türev **gürültüsünden**, yani z-skor algoritmasının bulduğu pik
bölgelerinin dışındaki türev değerlerinden tahmin edilir. Mevcut yöntemler:

**Gürültü çekirdeği tahmini**
: Yaygın olarak uygulanan gürültü çekirdeği yaklaşımını izler (örn. Waters Corporation, [2017](https://www.waters.com/content/dam/waters/en/library/white-papers/2007/720000494en.pdf)). 
Gürültü çekirdeği, türevlerin ortalaması $\overline{X}$'den standart sapma $SD$ cinsinden uzaklık olarak belirlenir:

$$ T=\overline{X}\pm sens1\times SD/sens2 $$

Birçok endüstri standardı yaklaşım $sens1$ için 4 değerini ($sens2 = 1$ ile) önerir ve $\pm 4SD$'nin kromatografik
gürültüyü en iyi tanımladığını belirtir.

**Vaz *et al.* ([2016](https://doi.org/10.5935/0103-5053.20160076)) yöntemi**
: Türev sinyalinin global medyanı $M_D$ ile türev sinyali arasındaki farklar hesaplanır ve bu sonuçlardan 
yeni bir medyan $M_{new}$ hesaplanır. Son olarak, alt ve üst eşikler $T$ aşağıdaki gibi hesaplanır:

$$T=M_D\pm sens1\times M_{new}/sens2$$

Burada $sens1$, arttıkça eşik aralığını genişleten ampirik bir faktördür.
Tersine, $sens2$ eşik aralığıyla ters orantılıdır.

**Z-skoruna dayalı**: Yalnızca bir medyana dayanan hafif bir varyasyon: $M_{abs}$, her türev değeri ile iki komşu
değerin ortalaması arasındaki mutlak farkların medyanıdır:

$$T=M_{abs}\pm sens1\times M_{abs}/sens2$$
<br></br>
#### Aykırı Değer Tespit Yöntemi

Bu açılır liste, eşikler hesaplanmadan önce türev gürültüsünden aykırı değerleri kaldırmak için çeşitli yöntemler
içerir (varsayılan: **Çeyrekler açıklığı**). Aşağıdaki sınırlar hesaplanırken sıfır değerleri dikkate alınmaz. Seçenekler:

**Filtreleme yok**
: Tüm gürültü değerleri korunur.

**Tüm metotlar**
: Aşağıdaki üç kriter birlikte uygulanır; bir değer yalnızca **üçü de** onu aykırı değer olarak işaretlerse kaldırılır.

**Çeyrekler açıklığı**
: $Q_1-1.5\times IQR$ ve $Q_3+1.5\times IQR$ dışındaki tüm değerler kaldırılır 
(burada $Q_1$, $Q_3$ ve $IQR$ sırasıyla birinci çeyrek, üçüncü çeyrek ve çeyrekler açıklığıdır).

**Kantil tabanlı**
: %2.5 ve %97.5 kantillerinin dışındaki tüm değerler kaldırılır.

**Standart sapmaya dayalı**
: $\overline{X}\pm 2.24\times SD$ dışındaki tüm değerler kaldırılır (burada $\overline{X}$ ve $SD$ 
sırasıyla türevlerin ortalaması ve standart sapmasıdır).
<br></br>
#### Pik Reddetme Filtreleri
İlk tespitten sonra pikleri **sinyal/gürültü (S/N) oranı**, pik **yüksekliği**, dönüm noktası **genişliği** ve pik
**alanına** göre filtrelemek için dört farklı filtre mevcuttur. Dört filtrenin tümü, pik sınırları ve pik tipleri
belirlendikten sonra uygulanır. Filtreler, her birinin kendi mantık listesi olan iki grup oluşturur: **Yükseklik/S-N
Mantığı** yükseklik ve S/N filtrelerini, **Genişlik/Alan Mantığı** ise genişlik ve alan filtrelerini birleştirir
(varsayılan **Veya**: gruptaki herhangi bir filtre reddederse grup piki reddeder; **Ve** seçildiğinde yalnızca ikisi de
reddederse). Gruplardan herhangi biri tarafından reddedilen pik kaldırılır. Kutusu boş bırakılan (veya 0 girilen) bir
filtre uygulanmaz (*Filtrelenmedi*); **Filtreleri Sıfırla** dört kutuyu da boşaltır ve her iki mantık listesini yeniden **Veya** olarak ayarlar.

- **Sinyal/Gürültü**: pik yüksekliğinin (bkz. **Minimum Yükseklik**) gürültüye bölümü; gürültü, piklerin dışındaki
  sinyalin komşu yerel maksimum ve minimumları arasındaki ortalama fark olarak tahmin edilir. Pik tablosundaki **S/N**
  sütunu aynı değeri gösterir.
- **Minimum Yükseklik**: pik tepesinin, pikin kendi taban çizgisi (pikin başlangıcı ile bitişi arasındaki düz çizgi)
  üzerindeki yüksekliği, kromatogramın birimlerinde. Yükseklik sıfır sinyalden ölçülmediği için sinyaldeki bir kayma
  (ör. Max Plot'ta olduğu gibi bir plato üzerinde duran pik veya taban çizgisi düzeltmesi yapılmamış bir kromatogram)
  ne yüksekliği ne de S/N oranını büyütür.
- **Pik Genişliği**: bir pikin iki yanındaki dönüm noktaları arasındaki mesafe (veri noktası cinsinden).
- **Pik Alanı**: pikin iki dönüm noktası arasındaki alanı.

**Pik Genişliği** veya **Pik Alanı** filtresi ayarlandığında, iki dönüm noktası birden bulunamayan bir pik bu filtreyi
geçememiş sayılır. Filtreler bir omuz veya kaynaşık piki kaldırdığında, onunla ortak bir sınırı olan ve tutulan
pik, kaldırılan pikin dış sınırını devralır (bu sınır sinyalde daha aşağıdaysa); böylece tutulan pik kendi yamacında
başlamaz veya bitmez. Bu yalnızca kaldırılan pik **küçük** olduğunda yapılır: tepesi tutulan pikin tepesinden alçaktır,
tutulan pikten geniş değildir ve yalnızca eksik bir dönüm noktası nedeniyle değil, filtrelerin kendisi tarafından reddedilmiştir.
<br></br>
#### Veri kontrolleri
Zaman veya sinyal değeri eksik (ya da sonsuz) olan veri noktaları pik tespitinden önce çıkarılır; kaç tane olduğu
**Bilgi** sekmesinde belirtilir. Alıkonma süreleri bir veri noktasından diğerine artmalıdır. Tepesi sıfır sinyalin
altında kalan pikler tutulmaz: bir kromatogramın taban çizgisi sıfırın altındaysa (bazı GC-FID çıktılarında olduğu
gibi), pik tespitinden önce **2. Temel Çizgi Düzeltme** sekmesinde bir taban çizgisi düzeltmesi uygulayın. Pik tespiti
yapılamadığında, bir mesaj nedenini ve neyin değiştirilmesi gerektiğini açıklar.
<br></br>
#### Gelişmiş seçenekler
**Gelişmiş** sekmesi, pik tespitinin ince ayarı için çeşitli parametreler içerir.

**Hassasiyet Parametreleri**
: Bu parametreler, türevlere ve sinyale (genlik sınırı) dayalı pik tespitinin hassasiyetini kontrol eder.
**1. Türev Hass.** ve **2. Türev Hass.** değerleri (aralık 1–10, varsayılan **2** ve **1**) yukarıdaki denklemlerdeki
$sens1$ ve $sens2$'ye karşılık gelir ve **hem birinci hem de ikinci** türevin eşiklerine uygulanır: daha büyük $sens1$
gürültü bandını genişletir (daha az ve daha güçlü pik tespit edilir), daha büyük $sens2$ ise daraltır (daha fazla pik tespit
edilir). **Genlik Limiti Hassasiyeti (Z-skoru)** (aralık 1–10, varsayılan **3**), **Z-skorlar** genlik eşiğinde kullanılan
$sens$ değeridir: daha büyük değerler genlik sınırını düşürür.

**Z-skoru Parametreleri**
: Z-skorları kullanarak pik bölgelerinin tespitini kontrol eden çeşitli parametreler (**Z-skorlar** seçildiğinde gösterilir).
**Hareketli Ortalama/SS Gecikmesi (veri noktalarının %'si)** parametresi (aralık 0,1–20, varsayılan **1**), hareketli ortalama
ve standart sapmanın dayandırılacağı gözlem sayısıdır; kromatogramdaki veri noktası sayısının yüzdesi olarak verilir
(6000 noktanın %1'i = 60 nokta). **Eşik** parametresi (aralık 1–6, varsayılan **3**), algoritmanın pozitif veya
negatif piklerin varlığını işaret ettiği z-skorudur (hareketli standart sapmanın çarpıldığı faktör). Uygulama, girilen
gecikme ve eşik değerlerinin %80'i ile %120'si arasındaki değerleri dener ve pikleri gürültüden en iyi ayıran kombinasyonu
tutar. Son olarak, **Ortalamaya ve standart sapmaya duyarlılık** parametresi (varsayılan **0**; 0, pikleri taban çizgisi tahmininin dışında tutar), yeni veri noktalarının
hareketli ortalama ve standart sapma hesaplamasındaki göreli etkisini/ağırlığını belirten **0 ile 1** arasında bir faktördür.
Z-skoru pik bölgeleri, türev eşikleri tahmin edilirken pikleri gürültüden ayırmak için de kullanılır.

**FastChrom Taban Çizgisi Düzeltmesi**
: Taban çizgisinden ayrık piklerin Johnsen *et al.* ([2013](https://doi.org/10.1039/c3an36276k)) tarafından geliştirilen
FastChrom algoritmasıyla ek taban çizgisi düzeltmesini etkinleştiren veya devre dışı bırakan bir seçenek (varsayılan olarak
kapalı). Taban çizgisinden ayrık her pikin (veya kaynaşık pik grubunun) başlangıcı ile bitişi arasındaki düz taban
çizgisi, altında kalan sinyal noktalarından geçmeye zorlanır ve pik (grup) daha sonra sinyalinin bu taban çizgisinin
üzerine çıktığı yerde başlar ve biter: sinyalin düz taban çizgisinin altına indiği yerlerde dış sınırlar içe doğru kayar
(asla dışa doğru değil ve asla pik tepesinin ötesine değil). **Kritik genişlik**, taban çizgisinin yeniden çizilmesine yol
açan, sinyalin taban çizgisinin altında kaldığı ardışık noktaların minimum sayısıdır. Varsayılan olarak, tek tek gürültü
noktalarının düzeltmeyi tetiklememesi için, algılanan piklerin en dar dönüm noktası genişliği olarak **otomatik
belirlenir** (Johnsen *et al.*'in önerdiği gibi, yaklaşık en dar pikin genişliği). **FastChrom kritik genişliğini** elle
girmek için **Kritik genişliği otomatik olarak belirle** kutusunun işaretini kaldırın (0 düzeltmeyi kapatır).

**Sınır Doğrulama Parametreleri**
: Tespit edilen sinyal ve türev ekstremumlarını (yani maksimum ve minimumları) onaylamak (veya reddetmek) için 
her iki tarafta incelenecek nokta sayısını belirtin (aralık 1–20, her biri için varsayılan **3**).

**ApexTrack Taban Çizgisi Genişletme Parametreleri**
: Burada kullanıcı, Waters Corporation ([2017](https://www.waters.com/content/dam/waters/en/library/white-papers/2007/720000494en.pdf)) 
tarafından geliştirilen ve açıklanan ApexTrack algoritmasının **liftoff** (**Sol sınır (%)**) ve **touchdown** (**Sağ sınır (%)**)
parametrelerini belirleyebilir. Dönüm noktalarından başlayarak bir pikin taban çizgisi, genişleyen sınırdaki eğim taban
çizgisinin eğiminden, dönüm noktasındaki eğim ile başlangıçtaki taban çizgisi eğimi arasındaki farkın **Liftoff** (sol taraf)
veya **Touchdown** (sağ taraf) yüzdesinden daha az farklı olana kadar dışarı doğru genişletilir (aralık %0–50, varsayılan
**%0** ve **%0,1**). Daha büyük değerler genişletmeyi daha erken durdurur (daha dar pikler).

**Sıfır Geçiş Parametreleri**
: Sinyal ve türevler için tespit edilen sıfır geçişlerini (aşağı ve yukarı geçişler) onaylamak (veya reddetmek) için
her iki tarafta incelenecek nokta sayısını belirtin (aralık 1–20, her biri için varsayılan **2**).

#### Pik Sınıflandırması
**Pik Tablosunda** listelenen tespit edilmiş tüm pikler **dört kategoriden birine** sınıflandırılır:

1. **B**: Taban çizgisi ayrık pikler. Sinyal, pikin **her iki** yanında taban çizgisine döner.
2. **F**: Kaynaşık pikler. Kendi sinyal maksimumu olan ve komşu bir pikle ortak bir sınırı (örn. bir vadi) paylaşan pikler.
3. **S**: Omuz pikler. Kendi sinyal maksimumu olmayan, daha büyük bir pikin yamacında omuz olarak bulunan pikler.
4. **R**: Yuvarlak pikler. Neredeyse eşit yükseklikteki pikler çok düşük (ama sıfır olmayan) çözünürlükte 
birleştiğinde ortaya çıkar.

İki komşu pikin paylaştığı bir sınır hiçbir zaman taban çizgisi (**B**) sınırı değildir, çünkü sinyal orada taban çizgisine
dönmez: böyle bir sınırı olan pikler kaynaşıktır (**F**) ya da **S** veya **R** tipini korur.

#### Manuel Pik Filtreleme
Pik tespitinden sonra **Manuel Pik Filtreleme** düğmesi, tespit edilen piklerin listesini açar; bu listede pikler
sonraki adımlardan hariç tutulabilir veya yeniden dahil edilebilir. Hariç tutulan pikler kromatogramda gri renkte
gösterilir ve en az bir pik kalmalıdır. Hariç tutulan piklerin kümesi değiştiğinde, sonraki sekmelerin sonuçları
(entegrasyon, dekonvolüsyon, pik simetrisi ve piklere dayalı performans metrikleri) başka pikler için hesaplanmış
oldukları için silinir ve 7. ve 8. sekmelerdeki pik listeleri kalan piklerle yeniden doldurulur. Entegrasyon
**5. Entegrasyon** sekmesinde yeniden uygulanana kadar 6-8. sekmeler kilitli kalır; kolona özel metrikler ve viskozite
korunur.

---

#### Kaynakça

Johnsen, L.G., Skov, T., Houlberg, U., Bro, R. (2013). 'An automated method for baseline correction, peak finding and peak grouping in chromatographic data', *Analyst* **138** (12), pp. 3502-3511. DOI: <https://doi.org/10.1039/C3AN36276K>.

Vaz, F.A.S., Neves, L.N.O., Marques, R., Sato, R.T., Oliveira, M.A.L. (2016). 'Chromophoreasy, an Excel-Based Program for Detection and Integration of Peaks from Chromatographic and Electromigration Techniques', *Journal of the Brazilian Chemical Society* **27** (10), pp. 1899-1911. DOI: <https://doi.org/10.5935/0103-5053.20160076>.

Waters Corporation (2017). *Empower Software Data Acquisition and Processing Theory Guide*, document 715005481 (Rev. A). Available at: <https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data>.
