### Pik Tespiti

Bu, LCQC içindeki açık ara en karmaşık modüldür ve 1 boyutlu verileri (yalnızca alıkonma süresi ve sinyal) 
kullanarak kromatografik pikleri otomatik olarak tespit etmek, filtrelemek ve sınıflandırmak için kullanılır. 
Pik tepeleri, dönüm noktaları, yükseliş noktaları ile başlangıç ve bitiş noktaları, özel ve endüstri standardı 
algoritmaların bir kombinasyonu kullanılarak belirlenir. Her yeni pik tespiti, sonraki sekmelerin sonuçlarını
(entegrasyon, dekonvolüsyon, pik simetrisi ve piklere dayalı performans metrikleri) siler; bunların yeniden
hesaplanması gerekir. Kolona özel metrikler ve viskozite korunur. Pikler, 2. ve 3. sekmelerde uygulanan baz çizgisi
düzeltmesi ve yumuşatma ile tespit edilir. Uzun kromatogramlarda (örneğin 100.000'den fazla veri noktalı bir GC
analizinde) pik tespiti bir dakika veya daha uzun sürebilir.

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
Taban çizgisi düzeltmesi yapılmadığında seçilen yöntem(ler) yerel taban çizgisinin (yaklaşık üç pik genişliğinde kayan medyan)
üzerinde ikinci bir sınır da verir: bir pik tepesi iki sınırdan birini aşarsa kabul edilir; böylece düşen (ör. gradyan) bir
taban çizgisinin alçak kısmındaki küçük pikler kaybolmaz. Grafiklerde çizilen genlik sınırı birinci sınırdır.
**Manuel Genlik Eşiği Kullan** seçeneği ise yukarıdaki yöntemlerin yerine sabit bir genlik eşiği kullanır (**Manuel Genlik
Eşiği**, 0 ile kromatogramın maksimum sinyali arasında). En az bir yöntem seçilmeli ya da manuel eşik kullanılıp
kutusu doldurulmalıdır; aksi halde **Pik Noktası Algılamayı Uygula** düğmesi devre dışı kalır.
<br></br>

#### Pik Kümelenmesini Tespit Et ve Azalt
Özel bir algoritma kullanarak kümelenmiş pik tepelerini tespit eder ve kaldırır (varsayılan olarak etkin): birkaç aday
tepe (ikinci türev minimumu) belirli bir minimum mesafeden (yumuşatma otomatik tahmin edildiğinde 10 veri noktası ile tahmin edilen pik genişliğinin dörtte biri, yani tipik bir pikin yaklaşık 2,4 standart sapması, arasından büyük olanı) daha yakınsa, bunlardan yalnızca en
yüksek olanı tutulur. Her birinin kendi sinyal maksimumu olan ve aralarında gerçek bir vadi bulunan adaylar ayrı pikler
olarak tutulur.
<br></br>

#### Türev bazlı pik algılama yöntemi
Pik tespiti için kullanılacak alt (düşük) ve üst (yüksek) birinci/ikinci türev eşiklerinin hesaplanma yöntemi
(varsayılan: **Gürültü çekirdeği tahmini**). Eşikler türev **gürültüsünden**, yani z-skor algoritmasının bulduğu pik
bölgelerinin dışındaki türev değerlerinden tahmin edilir. Mevcut yöntemler:

**Gürültü çekirdeği tahmini**
: lcqc'nin kendi gürültü çekirdeği tahmini. (Waters'ın ApexTrack algoritması bunu kullanmaz: orada algılama eşiği, taban
çizgisinin piksiz bölümlerindeki tepeden tepeye gürültünün eğriliğe çevrilmiş halidir; Waters Corporation, 2017.) Birinci türev
eşikleri gürültünün ortalaması $\overline{X}$'in (kayan taban çizgisinin eğimi) iki yanında, standart sapması $SD$ ile belirlenen uzaklıktadır:

$$ T=\overline{X}\pm sens1\times SD/sens2 $$

Bir taban çizgisinin (kayan bir taban çizgisinin de) ikinci türevi sıfır etrafında toplandığından eşikleri her zaman sıfır
etrafındaki aynı bandı da kapsar (aksi halde, az sayıda taban çizgisi noktası kaldığında ve 'gürültü' çoğunlukla pik
yamaçlarının eğriliği olduğunda alt eşik sıfıra yaklaşıyor ve gürültü dalgalanmaları pik olarak algılanıyordu):

$$ T_I=\min(\overline{X},0)-sens1\times SD/sens2,\quad T_S=\max(\overline{X},0)+sens1\times SD/sens2 $$

Bu alt eşik verinin en yüksek tepesini reddedecekse ("gürültünün" tamamen pik yamaçlarının eğriliği olduğu kısa, kalabalık
kayıtlarda), o tepenin eğriliğinin hemen üzerine yükseltilir, ancak ortalamaya göre ortalanmış eşiğin üzerine çıkmaz.

**Negatifleri Kaldır** ile yapılan bir taban çizgisi düzeltmesinden sonra tam sıfırlar gürültüye katılmaz (sıfıra kırpılan bölümler gürültü değildir).

**Vaz *et al.* ([2016](https://doi.org/10.5935/0103-5053.20160076)) yöntemi**
: Türev sinyalinin global medyanı $M_D$ ile türev sinyali arasındaki farklar hesaplanır ve bu farkların mutlak değerlerinden 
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
#### Desteklenmeyenler
Negatif pikler (taban çizgisinin altına inen çukurlar) tespit edilmez; bir pikin sinyalinin taban çizgisini geçip negatif
bir pike dönüştüğü kesişim (X) sınırları da tespit edilmez: LCQC yalnızca taban çizgisinin üzerine yükselen pikleri bulur.
Zamanlanmış entegrasyon olayları, elle eklenen veya düzenlenen pikler ve bir zaman penceresiyle sınırlı kesimler (skim)
de yoktur.
<br></br>
#### Pik Reddetme Filtreleri
İlk tespitten sonra pikleri **sinyal/gürültü (S/N) oranı**, pik **yüksekliği**, dönüm noktası **genişliği** ve pik
**alanına** göre filtrelemek için dört farklı filtre mevcuttur. Dört filtrenin tümü, pik sınırları ve pik tipleri
belirlendikten sonra uygulanır. Filtreler, her birinin kendi mantık listesi olan iki grup oluşturur: **Yükseklik/S-N
Mantığı** yükseklik ve S/N filtrelerini, **Genişlik/Alan Mantığı** ise genişlik ve alan filtrelerini birleştirir
(varsayılan **Veya**: gruptaki herhangi bir filtre reddederse grup piki reddeder; **Ve** seçildiğinde yalnızca ikisi de
reddederse). Gruplardan herhangi biri tarafından reddedilen pik kaldırılır. Kutusu boş bırakılan (veya 0 girilen) bir
filtre uygulanmaz (*Filtrelenmedi*); **Filtreleri Sıfırla** dört kutuyu da boşaltır ve her iki mantık listesini yeniden **Veya** olarak ayarlar.
0 veya daha büyük herhangi bir değer girilebilir. Her kutunun yanındaki gri aralık yalnızca yol göstericidir: uygun
bir sınırın kolayca seçilebilmesi için bu büyüklüğün, diğer ayarlar aynıyken filtresiz yapılan son pik tespitindeki
pikler (böyle bir tespit yoksa gösterilen pikler) arasındaki aralığını gösterir.

- **Sinyal/Gürültü**: Avrupa Farmakopesi ve USP'deki gibi S/N = 2H/h. H pik yüksekliği (bkz. **Minimum Yükseklik**),
  h ise piklerin dışındaki sinyalin tepeden tepeye gürültüsüdür ve taban çizgisi düzeltmesi ile yumuşatmadan önceki
  sinyal üzerinde ölçülür. Piklerin dışındaki sinyalin her bölümü (en az 10 nokta) içinden geçen bir doğru etrafında
  alınır (böylece kayma gürültü sayılmaz), tipik yarı yükseklik pik genişliğinin 5 katından uzun olmayan parçalar
  halinde; parçalar birleştirilip bu uzunlukta dilimlere bölünür (piksiz bu kadar uzun bir bölüm yoksa daha kısa),
  böylece kalabalık bir kromatogramdaki pikler arasındaki kısa bölümler de sayılır, ve h bu dilimlerdeki sinyal
  aralığının medyanıdır (bu medyan, her pikin yanında kuyruğunun hâlâ sürdüğü bir tipik yarı yükseklik genişliği dışarıda bırakılarak bir kez daha alınır ve küçük olan değer kullanılır). Gürültüsünden daha kaba basamaklarla kaydedilmiş bir sinyal dilimlerin çoğunda düzdür: h o
  zaman bir kayıt basamağıdır, böyle bir sinyalin gösterebileceği en küçük gürültü. **Bilgi** sekmesi h'yi, dilim
  uzunluğunu ve dilim sayısını verir ve h yalnızca bir veya iki dilime dayandığında uyarır. Pik tablosundaki **S/N**
  sütunu aynı değeri gösterir.
  **Gürültü Penceresi (× W½)**, parça uzunluğunu yarı yükseklikteki pik genişliği cinsinden belirler (varsayılan 5: USP <621> ve Ph. Eur. 2.2.46 en az 5 ister). Bir **Kör Enjeksiyon** (numuneyle aynı şekilde kaydedilmiş bir kör kromatogramı) verildiğinde h, farmakopelerin tanımladığı gibi ölçülür: her pik için, pikin çıktığı yere ortalanmış gürültü penceresi üzerinde körün tepeden tepeye aralığı (pikin yarı yükseklik genişliği, dönüm noktası genişliğinin 1.18 katı olarak alınır). Kör, numuneyle aynı adlı kanalı kullanır (yoksa numunenin zaman ve yoğunluk sütunlarını, yoksa ilk kromatogramını); penceresini körün kapsamadığı bir pikin S/N oranı olmaz. Kör, kaydedilmiş bir analizde saklanır; yükledikten veya kaldırdıktan sonra pik tespitini yeniden uygulayın.
- **Minimum Yükseklik**: pik tepesinin taban çizgisi üzerindeki yüksekliği, kromatogramın birimlerinde (pik tablosunun
  **Pik yüksekliği** sütunu); taban çizgisi düzeltmesinden sonraki, ancak yumuşatmadan önceki sinyal üzerinde ölçülür
  (yumuşatma dar piklerin tepelerini alçaltır). Her pik tipinde taban çizgisi, Empower ve farmakopelerdeki gibi, pikin
  kaynaşık pik grubunun (kümesinin) taban çizgisidir: grubun başlangıcından bitişine, sinyalin altından çizilen düz
  çizgi (sinyalin bu çizginin altına indiği yerlerde, ör. taban çizgisi düzeltmesi yapılmamış kayan bir sinyalde, taban
  çizgisi bu en alçak noktalardan geçer). Taban çizgisinden ayrık bir pik kendi başına bir gruptur. Bu nedenle kaynaşık,
  omuz veya yuvarlak bir pikin yüksekliği yanındaki vadiye değil, grubunun altındaki taban çizgisine kadar uzanır.
  Yükseklik sıfır sinyalden ölçülmediği için sinyaldeki bir kayma (ör. Max Plot'ta olduğu gibi bir plato üzerinde duran
  pik veya taban çizgisi düzeltmesi yapılmamış bir kromatogram) ne yüksekliği ne de S/N oranını büyütür.
- **Pik Genişliği**: bir pikin iki yanındaki dönüm noktaları arasındaki mesafe (veri noktası cinsinden).
- **Pik Alanı**: pikin yalnızca iki dönüm noktası arasındaki alanı (pikin tamamı değil: Gauss pikinde alanının yaklaşık
  üçte ikisi), grup taban çizgisinin üzerinde, sinyal birimi çarpı dosyanın zaman birimi cinsinden (ör. mAU x dk) (pik
  tablosunun **Pik tepesinin alanı** sütunu).

**Pik yüksekliği**, **Sinyal-Gürültü Oranı** veya **Pik tepesinin alanı** sütunundaki bir **tire** (-), değerin
ölçülemediği anlamına gelir: değer, ölçüldüğü taban çizgisinin üzerinde değildir (ör. bir omzun tepesi grubunun en alçak
noktaları üzerindedir veya dönüm noktaları kayan bir sinyalde çok uzakta yer alır). Böyle bir değer pikin bir özelliği
değil, bir ölçüm hatasıdır; bu nedenle ona ait filtre piki asla kaldırmaz. **Bilgi** sekmesi bunun kaç piki ilgilendirdiğini
belirtir. Tepesi kendi başlangıcı ile bitişi arasındaki düz çizginin üzerine çıkmayan taban çizgisinden ayrık veya
kaynaşık bir pik adayı gerçek bir pik değildir (komşusuyla arasında çukur olmayan bir tümsektir - kendi tepesi olmayan ve böyle bir çukur gösteren bir aday bunun yerine omuz, S, olarak listelenir -, bir pikin yamacındaki gürültüdür veya
kayan bir sinyaldeki bir çöküntüdür): hiçbir filtre ayarlanmamışken de her zaman, sınırını paylaştığı komşu pikle birleştirilir (böylece sinyalin hiçbir kısmı kaybolmaz) ya da kaldırılır ve **Bilgi** sekmesi kaç
tane olduğunu belirtir. Tepesi sıfır sinyalin altında kalan ve yüksekliği h gürültüsünün üzerine çıkmayan (S/N en fazla 2) pikler de kaldırılır (**Bilgi** sekmesi bunları listeler; gerçek bir pik sinyal düzeyi ne olursa olsun tutulur):
taban çizgisi sıfırın altındaysa taban çizgisi düzeltmesi uygulayın. Yalnızca **Sinyal-Gürültü Oranı** sütunundaki bir
tire (yükseklik gösterilirken), kromatogramın gürültüsünün tahmin edilemediği anlamına gelir (piklerin dışında en az 10
noktalık bir sinyal bölümü yoktur veya sinyal orada hiç gürültü içermez); bu durumda **Sinyal/Gürültü** filtresi
uygulanmaz ve **Bilgi** sekmesi bunu belirtir.

Filtreler, pik tespitinin son temizliğinden önce ölçülen yükseklikleri, S/N oranlarını ve alanları kullanır. Pik
tablosundaki değerler, pik sınırları kesinleştiğinde yeniden ölçülür: tutulan bir pik kaldırılan bir komşusunun sınırını
devralabilir ve kenarındaki bir pik kaldırıldığında (bir filtreyle veya başlangıcı ya da bitişi bulunamayan pikleri
çıkaran temizlikle, yani hiçbir filtre ayarlanmamışken de) bir pik grubu daralır. Tablodaki bir değer o zaman filtrenin
kullandığı değerden farklı olabilir. Bir omuz veya yuvarlak pike yalnızca sinyalin dönüm noktaları arasında grup taban
çizgisinin üzerine çıkan kısmı aittir; bu nedenle alanı, taban çizgisinden ayrık piklerin alanlarına göre çoğu zaman
küçüktür: bir **Pik Alanı** filtresi ayarladığınızda gereken omuzları koruduğunu kontrol edin.

**Pik Genişliği** veya **Pik Alanı** filtresi ayarlandığında, iki dönüm noktası birden bulunamayan bir pik (**Dönüm
noktası genişliği** sütununda da bir tire) bu filtreyi geçememiş sayılır; yuvarlak pikler hariç: yuvarlak piklerin
çoğunlukla dönüm noktası yoktur, bu yüzden genişlikleri ve alanları ölçülemez ve bu filtreler onları asla kaldırmaz
(kaç pik olduğu **Bilgi** sekmesinde belirtilir). Filtreler bir omuz veya kaynaşık piki kaldırdığında, onunla ortak bir sınırı olan ve tutulan
pik, kaldırılan pikin dış sınırını devralır (bu sınır sinyalde daha aşağıdaysa); böylece tutulan pik kendi yamacında
başlamaz veya bitmez. Bu yalnızca kaldırılan pik **küçük** olduğunda yapılır: tepesi tutulan pikin tepesinden alçaktır,
tutulan pikten geniş değildir ve yalnızca eksik bir dönüm noktası nedeniyle değil, filtrelerin kendisi tarafından reddedilmiştir.
<br></br>
#### Veri kontrolleri
Zaman veya sinyal değeri eksik (ya da sonsuz) olan veri noktaları pik tespitinden önce çıkarılır; kaç tane olduğu
**Bilgi** sekmesinde belirtilir. Alıkonma süreleri bir veri noktasından diğerine artmalıdır. Tepesi sıfır sinyalin
altında kalan küçük pikler (S/N en fazla 2) tutulmaz: bir kromatogramın taban çizgisi sıfırın altındaysa (bazı GC-FID çıktılarında olduğu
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
girmek için **Kritik genişliği otomatik olarak belirle** kutusunun işaretini kaldırın (0 düzeltmeyi kapatır). Değiştirmek için bir nedeniniz yoksa otomatik değeri kullanın: elle girilen küçük bir değer (örneğin 5, piklerin dönüm noktaları arasındaki nokta sayısından az) taban çizgisinin pikler arasındaki gürültü çukurlarını izlemesine yol açar ve küçük piklerin alanlarını büyütür.

**Sınır Doğrulama Parametreleri**
: Tespit edilen sinyal ve türev ekstremumlarını (yani maksimum ve minimumları) onaylamak (veya reddetmek) için 
her iki tarafta incelenecek nokta sayısını belirtin (aralık 1–20, her biri için varsayılan **3**).

**ApexTrack Taban Çizgisi Genişletme Parametreleri**
: Burada kullanıcı, Waters Corporation ([2007](https://www.waters.com/content/dam/waters/en/library/white-papers/2007/720000494en.pdf)) 
tarafından geliştirilen ve açıklanan ApexTrack algoritmasının **liftoff** (**Sol sınır (%)**) ve **touchdown** (**Sağ sınır (%)**)
parametrelerini belirleyebilir. Dönüm noktalarından başlayarak bir pikin taban çizgisi, genişleyen sınırdaki eğim taban
çizgisinin eğiminden, dönüm noktasındaki eğim ile başlangıçtaki taban çizgisi eğimi arasındaki farkın **Liftoff** (sol taraf)
veya **Touchdown** (sağ taraf) yüzdesinden daha az farklı olana kadar dışarı doğru genişletilir (aralık %0–50, varsayılan
**%0** ve **%0,1**). Daha büyük değerler genişletmeyi daha erken durdurur (daha dar pikler); %0'da kuyruklu bir pikin sonu kuyruğun çok uzağında olabilir.
Değerler her pike uygulanır. Tek durdurma ölçütü eğim farkıdır, bu yüzden sınır araması sinyalin düzgün kaymasına
bağlı değildir (otomatik yumuşatma yine de onunla değişebilir). Eşikler, eğimin gürültü düzeyinin (kromatogram boyunca
medyan mutlak sapmasının) altına hiçbir zaman inmez; ancak küçük bir pikte, kuyruğunu koruması için, pikin kendi dönüm noktasındaki eğim farkının %1'ini aşmaz: %0'da genişletme, eğim farkının taban çizgisi gürültüsüne karıştığı yerde biter.
Düzeltilmemiş eğri bir taban çizgisinde (örneğin geniş bir tümsek) sınırlar düz bir taban çizgisindekinden yine de daha
dışarıda olabilir; bu durumda taban çizgisi düzeltmesi kullanın. Bu şekilde bulunan komşu pik taban çizgileri örtüşürse pikler birleşir: ortak taban çizgileri ilk pikin
başlangıcından son pikin sonuna uzanır ve ilk pikin Liftoff'u ile son pikin Touchdown'u (kendi dönüm noktası eğim
farklarının yüzdeleri olarak) ile daha da genişletilir; iki birleşik pik arasındaki vadi ayırma çizgisi, sinyalin bu ortak
taban çizgisi üzerindeki en alçak noktasına yerleştirilir.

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
dönmez: böyle bir sınırı olan pikler kaynaşıktır (**F**) ya da **S** veya **R** tipini korur. İki komşu pik arasındaki
sinyal taban çizgisine döndüğünde ise (iki pikten düşük olanın yüksekliğinin %5'i, gürültünün 3 standart sapması veya
S/N oranındaki gibi tahmin edilen tepeden tepeye gürültü *h* kadar yakın), her iki pik de taban çizgisi ayrıktır: türevlerin oradaki şekli ne olursa olsun, ilki sinyalinin taban
çizgisine döndüğü yerde biter, sonraki ise sinyalin ondan yeniden ayrıldığı yerde başlar (asla dönüm noktalarının içinde
değil); böylece aralarındaki taban çizgisi parçası hiçbir pike ait olmaz.

Bir omuz (veya yuvarlak) pik, ancak ikisi arasındaki sinyalde gerçek bir çukur varsa komşusundan ayrılır: sinyal,
aralarındaki doğrunun altına, pik gruplarının yüksekliğinin en az %1'i kadar inmelidir. Daha küçük dalgalanmalar
(örneğin büyük, öne kuyruklanan (aşırı yüklenmiş) bir GC pikinin ön yamacında) omuz olarak bildirilmez.

Bulunan her pike bir tip verilir. Tüm pik sınırlarının dışında kalan ilk veya son pik (örneğin verinin başı veya sonuyla
kesilmiş bir pik), sinyalin öncesinde veya sonrasında düşmeyi bıraktığı yerde (sinyal verinin başına veya sonuna doğru yükseliyorsa ilk veya son veri noktasında) başlar veya biter. Başlangıcı veya bitişi
yine de bulunamayan bir pik kaldırılır; bir bildirim ve **Bilgi** sekmesi
bunların sayısını ve alıkonma sürelerini belirtir.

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

Waters Corporation (2007). *ApexTrack Integration: Theory and Application*, white paper 720000494EN. Available at: <https://www.waters.com/content/dam/waters/en/library/white-papers/2007/720000494en.pdf>.

Waters Corporation (2017). *Empower Software Data Acquisition and Processing Theory Guide*, document 715005481 (Rev. A). Available at: <https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data>.
