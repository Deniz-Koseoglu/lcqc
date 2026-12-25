### Veri İçe Aktarma

Bu modül, kromatografi veri dosyalarının LCQC'ye aktarılmasını sağlar. Başlangıçtaki **Veri Kaynağı** açılır listesi, 
iki içe aktarma modu arasında seçim yapmak için kullanılır (başlangıçta **CSV Dosyası** seçilidir):


**CSV Dosyası**
: **Alıkonma süresi** ve **sinyal** olmak üzere iki zorunlu sütun içeren basit bir kromatogram metin dosyası.

**Cihaz Dosyası**
: Kromatograf yazılımının oluşturduğu bir veri dosyası. Desteklenen türler:

* **Shimadzu ikili veri dosyaları**: **.lcd** (HPLC, LabSolutions veya LCsolution), **.gcd** (GC, LabSolutions) ve **.qgd**
  (GC-MS, GCMSsolution). Bunlar cihazın kaydettiği orijinal veri dosyalarıdır; dışa aktarma gerekmez. Kromatogram türü
  otomatik olarak belirlenir.
* LabSolutions veya GCMSsolution'dan **Shimadzu ASCII çıktıları** (**.txt**).
* **ANDI/AIA dosyaları** (**.cdf**): çoğu kromatografi yazılımının (örn. Waters Empower, Agilent OpenLab/ChemStation,
  Thermo Chromeleon) dışa aktarabildiği, üreticiden bağımsız bir format. Diğer üreticilerin cihazları için bu yolu
  kullanın. Hem kromatografi (ANDI) hem de GC-MS (ANDI-MS) çıktıları okunur; ANDI-MS dosyalarından Toplam İyon Akımı
  (TIC) içe aktarılır ve .qgd dosyalarında olduğu gibi seçilmiş iyon kromatogramları istenebilir. Yalnızca ANDI
  çıktılarının kullandığı klasik netCDF formatı desteklenir, netCDF-4/HDF5 desteklenmez.

En fazla 1 GB boyutundaki dosyalar yüklenebilir. Verileri kesik veya hasarlı bir dosya (örneğin yarım kalmış bir kopya)
yüklenmez; bunu belirten bir mesaj gösterilir ve orijinal dosya yeniden kopyalanmalıdır. Buna boş veya sıfırlarla
üzerine yazılmış ya da verileri içeriden hasarlı (örneğin okunamayan bir PDA spektrumu veya GC veri noktası ya da analiz
bitmeden sona eren veriler) bir Shimadzu veri dosyası (.lcd, .gcd, .qgd) da dahildir: böyle bir dosya hiçbir zaman
kısaltılmış veya boşluklu olarak yüklenmez. Yalnızca bir .lcd dosyasındaki 2B dedektörün (UV-Vis, ...) hasarlı bir
kanalı farklı ele alınır: atlanır veya yalnızca okunabilen başlangıç kısmı kullanılır ve bir bildirim bunu belirtir. Yarıda kesilmiş bir Shimadzu
ASCII çıktısı (.txt); dosyanın başındaki bilgi bölümlerinde, kromatogramlarından önce bir satırın ortasında, bir
kromatogramın başlığının ya da başlık satırlarının içinde veya bir kromatogramın veri noktaları arasında son sayısından
önce bitiyorsa bu şekilde reddedilir. İlk kromatogramından önce, tablolarının içinde veya arasında bir satırın sonunda
biten bir çıktı ya aynı şekilde reddedilir ya da yalnızca tablo içeren bir çıktı gibi kromatogram içermiyor olarak
bildirilir. Bazı kesikler eksiksiz bir çıktıdan ayırt edilemez ve hiçbir mesaj gösterilmez. Kromatogramlarından
birinin tam sonunda (son sayısının içinde, hemen ardında veya onu izleyen boş satırda) kesilmiş bir çıktı, kesikten
sonraki kromatogramlar (dalga boyları, kanallar veya iyonlar) olmadan yüklenir ve bu son sayı kısalmış olabilir.
Kromatogramlardan sonra gelen ve okunmayan kısımlardaki (PDA 3B verileri, kütle spektrumları) bir kesik hiçbir şeyi
değiştirmez. Bir dalga boyu, kanal veya iyon eksikse orijinal dosyayı yeniden kopyalayın. **Cihaz Dosyası** olarak
seçilen başka herhangi bir dosya (örneğin düz bir metin tablosu) da yüklenmez; mesajda desteklenen dosya türleri
listelenir.

**Örnek Veri Yükle:** **Veri Kaynağı** listesinin yanındaki ikinci liste, LCQC ile birlikte gelen örnek dosyaları sunar
(CSV dosyası olarak simüle edilmiş ve gerçek HPLC kromatogramları veya **Cihaz Dosyası** için GC-FID, GC-MS ve HPLC
analizlerinin Shimadzu ASCII çıktıları). Birini seçip **Yükle** düğmesine tıklayın: veri kaynağı buna göre değiştirilir
ve örnek, yüklenmiş bir dosya gibi okunur (durum çubuğunda örnek olarak işaretlenir). Ardından bir dosya yüklemek
örneğin yerini alır. **Cihaz Dosyası** listesinde SRM 870 ve Tanaka test karışımlarının ANDI dosyaları (.cdf) da
vardır: demo veritabanının örnek dosyaları (Veritabanı sekmesi, *Demo veritabanını aç...*).
<br/><br/>
#### CSV Dosyası içe aktarma

**Gözat** düğmesi kullanılarak bir .CSV dosyası seçildikten sonra, zaman ve sinyal sütunları ilgili açılır listeler 
kullanılarak seçilebilir. Yeni yüklenen bir dosyada, adı zamana benzeyen ilk sütun (örn. Time, R_Time, Retention veya
RT), yoksa ilk sütun zaman olarak seçilir; adı sinyale benzeyen diğer ilk sayı sütunu (örn. Signal, Intensity,
Absorbance veya mAU), yoksa değerleri değişen diğer ilk sayı sütunu sinyal olarak seçilir. Seçiminiz, aynı dosya
yeniden okunduğu (örn. bir ayırıcı değiştirildikten sonra) veya yeniden seçildiği sürece korunur. Metin içeren bir
sütun (örn. numune adları) zaman veya sinyal olamaz: bir mesaj başka bir sütun seçmenizi ister.

**Zaman birimi:** LCQC alıkonma sürelerini **dakika** cinsinden kullanır (ölü zaman, doğrusal hız ve diğer kolon
metrikleri dakika varsayar). Zaman sütununun altındaki **Zaman Birimi** listesi, dosyadaki sürelerin **Dakika**
(varsayılan) mı yoksa **Saniye** mi olduğunu LCQC'ye bildirir; saniye cinsinden süreler dosya okunurken 60'a bölünür,
böylece kromatogram, RT kesim değerleri ve sonraki tüm sekmeler dakika cinsindendir. Yeni yüklenen bir dosyanın zaman
sütununun adı birimini belirtiyorsa (örn. `Time (s)`, `RT_sec` veya `Time [min]`), Zaman Birimi buna ayarlanır ve bir
mesaj bunu bildirir. Ad birimi belirtmiyorsa, önceki bir dosya için bu şekilde seçilen Saniye yeniden Dakika olur;
sizin seçtiğiniz Saniye korunur ve siz kapatana kadar ekranda kalan bir uyarı bunu hatırlatır. Dakika olarak okunan süreler 200'ü geçtiğinde de bir
mesaj görünür; bu genellikle sürelerin saniye cinsinden olduğu anlamına gelir. Aynı dosyanın başka bir zaman sütununu
seçtiğinizde de aynısı yapılır; bu dosya için Zaman Birimini kendiniz ayarladıysanız o korunur ve sütun adı diğer
birimi belirtiyorsa bir uyarı bunu bildirir. Sütun adı birimi göstermiyorsa Zaman Birimini her zaman kontrol edin.

Alt ve üst **Alıkonma Süresi (RT)** kesim değerleri (dakika cinsinden) de belirtilebilir. Son olarak, **Gelişmiş**
sekmesi **Sütun Ayırıcı** (Virgül, Noktalı virgül veya Sekme; varsayılan Virgül), **Ondalık Ayırıcı** (Nokta veya
Virgül; varsayılan Nokta) ve **Başlık Satırı** seçeneğini (varsayılan olarak açık) içerir. Dosya ANSI metni (bir Windows kod
sayfasında: Batı Avrupa, Türkçe veya Kiril metni tanınır, diğer metinler bu bilgisayarın kod sayfasında okunur), UTF-8
veya UTF-16 ("Unicode") metni olabilir; UTF-8 değilse, bir mesaj kullanılan kodlamayı belirtir (sütun adlarındaki harfler
yanlış görünüyorsa, dosya başka dil ayarına sahip bir bilgisayarda kaydedilmiştir). `NA`, `n.a.` veya `-` gibi eksik değer işaretleri eksik değer olarak okunur. Kromatogram, dosyadaki
en büyük sayı satırları bloğudur: sütun adlarının üstünde birkaç satır (numune adı, dedektör, ...) bulunan bir dosya,
sütun adlarının bulunduğu satırdan itibaren okunur ve kromatogramdan sonra başka sayı satırları (örn. küçük bir pik
tablosu) bulunan bir dosya bunlar olmadan okunur; bir mesaj hangi satırların okunduğunu belirtir. Dosya en az iki sayı
sütunu içeren bir tablo olarak okunamazsa, bir mesaj kontrol edilmesi gereken ayarları veya dosyanın kullandığı
anlaşılan ayırıcıları belirtir. Seçilen ayırıcılar dosyaya uymadığı hâlde yine de bir tablo (yanlış sayılarla)
veriyorsa ya da ilk satırı sayılardan oluşan bir dosyada **Başlık Satırı** açıksa, bir uyarı bunu bildirir. Burada
seçilen bir cihaz dosyası (bir Shimadzu dosyası veya çıktısı ya da bir ANDI/AIA dosyası) okunmaz; mesaj bunun yerine
**Cihaz Dosyası** veri kaynağını seçmenizi ister.
<br/><br/>
#### Cihaz Dosyası içe aktarma

Bu içe aktarıcı, Shimadzu Corporation'ın [LabSolutions](https://www.shimadzu.com/an/products/software-informatics/labsolutions-series/index.html), 
LCsolution ve GCMSsolution yazılımlarının veri dosyalarını (ikili veya ASCII) ve herhangi bir üreticinin ANDI/AIA (.cdf)
çıktılarını okur. **CSV Dosyası** içe aktarıcısındaki tüm seçenekler korunur; bunlar arasında **Zaman Sütunu** ve
**Yoğunluk Sütunu** seçicileri, **Alıkonma Süresi** kesim limitleri ile **ondalık ve sütun ayırıcıları** (yalnızca ASCII
dosyaları; ikisi de varsayılan olarak **Otomatik algıla** konumundadır) bulunur.

* **Fotodiyot dizisi (PDA) verisi içeren HPLC dosyalarında** kromatogramlar, LabSolutions'ın analiz için listelediği
  PDA kanalları için (ASCII çıktısında ve raporlarında olduğu gibi Ch1, Ch2, ... ve aynı sırayla) 3B veriden çıkarılır;
  ayrıca her zaman noktasındaki en yüksek absorbansı gösteren bir **Max Plot** eklenir. Aynı dalga boyundaki iki kanal
  kanal numaralarıyla ayırt edilir, örn. `250 (PDA-Ch1)` ve `250 (PDA-Ch2)`. LabSolutions'da olduğu gibi 3B veriler ilk
  spektruma göre sıfırlanır ve her kromatogram, dalga boyu ± bant genişliği aralığındaki ortalama absorbanstır (örneğin
  4 nm bant genişliğiyle 254 nm, 250-258 nm aralığının ortalamasıdır); bu ortalama, LabSolutions'ın verilerle birlikte
  kaydedilen PDA metodu için yaptığı gibi hesaplanır: güncel metotlarda (LC-2050/2060 ve SPD-M40 verileri) interpole
  edilmiş spektrumun ortalaması, eski LabSolutions metotlarında (örn. SPD-M10Avp, SPD-M30A verileri) bant içindeki
  diyotların düz ortalaması. Başka dalga boyları **Gelişmiş** sekmesinden istenebilir. PDA yoğunlukları µAU
  cinsindendir. Dalga boyu olmayan (0 nm) listelenmiş bir kanal bir bildirimle atlanır. Hiçbir kanalın dalga boyu yoksa
  veya dosyada dalga boyu (kanal) tablosu yoksa 254 nm'de bir kromatogram çıkarılır ve bir bildirim gösterilir. Eski
  LCsolution .lcd dosyalarından yalnızca PDA verileri ve numune bilgileri okunur (pik tabloları okunmaz); bu dosyalarda
  dosyada tanımlı her dalga boyunda bir kromatogram çıkarılır (dalga boyu olmayan bir kanal bildirim olmadan atlanır) ve
  Max Plot eklenir. LCsolution .lcd dosyaları PDA metodu saklamadığından, dedektörden bağımsız olarak bunlar için
  interpole edilmiş ortalama kullanılır (bu, LCsolution verileriyle doğrulanmamıştır).
* **Diğer HPLC dedektörlerinde** (UV-Vis, kırılma indisi, ...) ve **GC dedektörlerinde** (FID, ...) yoğunluklar,
  LabSolutions pik tablolarında ve ASCII çıktılarında olduğu gibi dedektörün temel birimindedir (µV; kırılma indisi
  dedektörleri için nRIU). Birim, meta verilerde **Intensity Units** olarak listelenir.
* **GC-MS dosyalarında** (.qgd ve ANDI-MS .cdf çıktıları) Toplam İyon Akımı (TIC) okunur; seçilmiş iyon
  kromatogramları **Gelişmiş** sekmesinden istenebilir. .qgd dosyalarında, GCMSsolution'da olduğu gibi dedektör taban
  seviyesi çıkarılır; böylece TIC, GCMSsolution'ın gösterdiği ve dışa aktardığı TIC ile örtüşür (çoğu dosyada birebir;
  bazı dosyalarda taban çizgisi düzeyinin yaklaşık %1,3'üne kadar küçük farklar kalabilir). Sıfırın biraz altındaki
  değerler oluşabilir ve korunur. Dosyada bulunmayan bir iyon, bir bildirim ve tamamı sıfır olan bir kromatogram verir.
* LabSolutions'da integre edilmiş pik tabloları .lcd ve .gcd dosyalarından okunur. HPLC pik tabloları dedektör
  kanalına göre adlandırılır, örn. *Peak Table(Detector A Channel 1)* veya *Peak Table(PDA-Ch1): 254 nm*; GC pik
  tabloları ise verilerinin kanalına göre, örn. *Peak Table(Ch1)*. Pik içermeyen pik tabloları listelenmez. Pik
  **adları** ikili pik tablosunda saklanmaz. LabSolutions'ın türev kromatogram üzerinde (i-PDeA) veya spektral olarak
  işlenmiş bir kromatogram üzerinde (i-DReC, i-PDeA II) integre ettiği tablolar buna göre etiketlenir (örn.
  *..., 1st derivative x2*, *... (i-PDeA II dekonvolüsyonu)* veya *... (işlenmiş: i-DReC/i-PDeA II)*) ve bir bildirim,
  çıkarılan kromatogramların düz absorbans olduğunu, bu nedenle bu tablolardaki yükseklik ve alanların onlarla
  eşleşmeyebileceğini açıklar. GC-MS pik tabloları ve kütüphane arama sonuçları yalnızca ASCII (.txt) çıktılarından
  alınabilir.
* **Shimadzu ASCII çıktılarından** her kromatogramın tüm veri noktaları, çıktının ilk zaman noktasından başlayarak
  okunur. LabSolutions'ın bir 2B dedektör kanalı (örn. UV-Vis) için oluşturduğu çıktılarda ilk nokta (0 dk'da) ilk
  kaydedilen değeri tekrarlar; bu nedenle böyle bir kromatogram, ikili dosyadan okunan aynı kanaldan bir nokta fazladır.
* Alıkonma süresi sınırları kromatogramı kestiğinde, pik tablosunun **Area_Percent** sütunu kalan piklere göre yeniden
  hesaplanır.
* **Meta veriler** (numune ve dosya bilgileri): Shimadzu dosyalarında üreticinin ASCII çıktısındaki alanları izler.
  Shimadzu ikili dosyalarında tarih ve saatler UTC farkıyla gösterilir, örn. `03.02.2001 04:05:06 (UTC+01:00)`; ASCII
  çıktılarında çıktıdaki gibi, ANDI/AIA dosyalarında ise dosyada kayıtlı olduğu gibi (örn. `20010203040506+0100`)
  gösterilir. İkili ve ANDI/AIA dosyalarında **Data File Name**, yüklenen dosyanın adıdır.

**Alıkonma süresi sınırları.** Bir dosya yüklendiğinde boş **RT Alt Sınır** / **RT Üst Sınır** kutuları dosyanın tüm
zaman aralığıyla doldurulur. Boş bir kutu, o tarafta sınır olmadığı anlamına gelir. Sizin girdiğiniz (veya kayıtlı
ayarlardan yüklediğiniz) sınırlar sonra yüklediğiniz dosyalar için de geçerli kalır ve bir dosyayı kestiklerinde bir
bildirim gösterilir; kromatogramın tamamını görmek için bunları temizleyin. İki sınır arasında hiç veri noktası yoksa
(örneğin alt sınır üst sınırdan büyükse veya her ikisi de dosyanın zaman aralığının dışındaysa) bir bildirim gösterilir
ve siz sınırları değiştirene veya temizleyene kadar sonraki sekmeler kilitli kalır. Bir dosya yüklenemediğinde,
otomatik olarak doldurulmuş sınırlar temizlenir.

**Yeni bir kromatogram yeni bir analiz başlatır.** Başka bir dosya yüklemek ya da veri kaynağını, kromatogramı, RT
sınırlarını veya zaman ve sinyal sütunlarını değiştirmek, sonraki tüm adımların sonuçlarını (taban çizgisi düzeltmesinden
performans metriklerine kadar) siler, çünkü bunlar önceki kromatograma aittir; adımların ayarları korunur. Adımlar yeni
kromatogram için yeniden çalıştırılana kadar 3-9. sekmeler yeniden kilitlenir: 2. sekmede **Taban Çizgisini Hesapla**
(veya **Atla**), 3. sekmede **Yumuşatma Uygula** (veya **Atla**), 4. sekmede **Pik Noktası Algılamayı Uygula** ve
ardından sonraki sekmelerin gerektirdiği adımlar. 8. sekmede hesaplanan kolona özel metrikler ve viskozite kromatograma
bağlı değildir ve korunur.

Seçenekler iki sekmede düzenlenmiştir:

#### Temel sekmesi
1. **Kromatogram Modu:** Verilerin alındığı kromatograf türünün seçimi (GC-FID, GC-MS veya HPLC). Shimadzu dosyaları
için otomatik olarak ayarlanır; ANDI/AIA dosyaları için kendiniz seçin.
2. **Kromatogram Seç:** Görüntülenecek ve işlenecek kromatogramı seçer (örn. bir dedektör kanalı, bir PDA dalga boyu,
Max Plot, TIC veya seçilmiş bir iyon). Yeni yüklenen bir dosya ilk kromatogramıyla açılır; seçiminiz, aynı dosya yeniden
okunduğu sürece korunur (örn. RT sınırları, dalga boyları veya okuma seçenekleri değiştirildikten sonra).
3. **Pik Tablosu Seç:** Kullanıcının hangi pik tablosunu görüntüleyeceğini seçmesine olanak tanır (tespit edilenler arasından).
Pik tablosu kromatogramı izler: yeni yüklenen bir dosya veya **Kromatogram Seç** listesinden seçilen başka bir
kromatogram, o kromatogramın pik tablosuyla açılır ve seçilen tablonun pikleri grafikte işaretlenir. Kendi pik tablosu
olmayan bir kromatogram (Max Plot, sizin girdiğiniz bir dalga boyu, bir GC-MS dosyasının m/z kromatogramı veya tablosu
dışa aktarılmamış bir kanal) **Pik tablosu yok** seçeneğiyle açılır ve pik işaretleri olmadan gösterilir; piklerini
göstermek için listeden bir tablo seçin. **Pik tablosu yok**, işaretlerini kapatmak için başka herhangi bir kromatogram
için de seçilebilir. Bir kromatogram için kendiniz seçtiğiniz seçenek (bir tablo veya **Pik tablosu yok**), aynı dosya
kullanıldığı sürece o kromatogram için korunur. **Pik Tablosu Çıkar** kapalıysa veya dosyada pik tablosu yoksa, liste
bunu belirtir.

#### Gelişmiş sekmesi: Ayırıcılar
Shimadzu ASCII çıktılarının **Sütun Ayırıcı** (Otomatik algıla, Virgül, Noktalı virgül veya Sekme) ve **Ondalık
Ayırıcı** (Otomatik algıla, Nokta veya Virgül) ayarları. **Otomatik algıla** (varsayılan) standart çıktı düzenlerinde
çalışır; belirli bir ayırıcıyı yalnızca bunu geçersiz kılmak için seçin. Çıktıya uymayan bir ayırıcı, değiştirilmesi
gereken ayarı belirten bir mesaj verir. İkili ve ANDI/AIA dosyalarında kullanılmazlar.

#### Gelişmiş sekmesi: Ek Seçenekler
4. **Pik İşaretçilerini ve Adlarını Göster** (varsayılan olarak açık): Seçilen pik tablosundaki piklerin işaretçilerini
ve adlarını kromatogram grafiğinde gösterir veya gizler.
5. **Benzerlik Tablosu Çıkar (Yalnızca GC-MS):** MS ile tespit edilen pikler için **benzerlik puanlarını** içeren tablonun 
alınıp alınmayacağını seçin (yalnızca Shimadzu ASCII çıktıları).
6. **Pik Tablosu Çıkar**: Niteliksel pik tablosunun alınıp alınmayacağını seçin.
7. **Pik Adlarını Al**: Pik adları ayrı olarak çıkarılmalı mı?
8. **CAS Numaralarını Al (Yalnızca GC-MS)**: CAS numaraları ayrı olarak alınmalı mı (yalnızca Shimadzu ASCII çıktıları)?
9. **Meta Verileri Al**: Analiz meta verileri alınmalı mı?
10. **Sütun Adlarını Düzelt**: Sütun adları sözdizimsel olarak doğru hale getirilmeli mi?
11. **Sütunları Filtrele**: **Pik tablosundan** en alakalı olanlar dışındaki tüm sütunları kaldırır (yalnızca Shimadzu
ASCII çıktıları).

Bu seçeneklerin tümü varsayılan olarak açıktır.

#### Gelişmiş sekmesi: İkili Dosya Seçenekleri
12. **PDA Dalga Boyları (nm)**: Shimadzu PDA verilerinden ±4 nm aralığındaki ortalama absorbans olarak (LabSolutions
terimleriyle 4 nm bant genişliği) kromatogram çıkarılacak dalga boyları, virgülle ayrılmış (örn. `254, 280`;
`254 nm, 280 nm` de kabul edilir). LabSolutions'ın analiz için listelediği kanalları (eski LCsolution dosyalarında:
dosyada tanımlı her dalga boyunu), onlar için ayarlanan bant genişlikleriyle kullanmak için boş bırakın. Kaydedilen
aralığın dışındaki bir dalga boyu bir bildirimle atlanır. Her
zaman bir **Max Plot** eklenir.
13. **GC-MS İyonları (m/z)**: Shimadzu GC-MS (.qgd) verilerinden ve ANDI-MS (.cdf) dosyalarından TIC'ye ek olarak seçilmiş
iyon kromatogramı (her değerin ±0,5 m/z aralığındaki iyonların toplamı) oluşturulacak m/z değerleri, virgülle ayrılmış
(örn. `93, 136`). Yalnızca TIC'yi okumak için boş bırakın.

Bu iki alandaki sayı olmayan girdiler (örn. `250-260`) bir bildirimle yok sayılır. Dalga boyları yalnızca PDA verisi
içeren .lcd dosyalarına, m/z değerleri ise yalnızca .qgd ve ANDI-MS dosyalarına uygulanır; diğer dosyalarda (ASCII
çıktıları dahil) kullanılmazlar ve bunu belirten bir bildirim gösterilir. Değişiklik, Enter tuşuna bastığınızda veya
alanın dışına tıkladığınızda uygulanır.

#### Çıktı sekmeleri
Bir CSV dosyası için ana panelde **Kromatogram** grafiği gösterilir. Bir cihaz dosyası için ayrıca **Kromatogram
Verileri** (seçilen kromatogramın veri noktaları), **Pik Tablosu**, **Benzerlik Tablosu**, **Pik adları** ve **Meta
Verileri** sekmeleri bulunur; son dördü, ilgili **Çıkar** / **Al** seçeneği kapalıyken devre dışıdır. Kromatogram
verileri, pik tablosu ve meta veriler, üstlerindeki düğmelerle kopyalanabilir veya CSV, Excel ya da PDF olarak
kaydedilebilir.
