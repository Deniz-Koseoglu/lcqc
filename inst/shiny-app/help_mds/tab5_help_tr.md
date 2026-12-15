### Entegrasyon

Bu modül, bireysel pikler için taban çizgilerini hesaplamak ve alanlarını yamuk kuralıyla entegre etmek için
tasarlanmıştır. İş akışı, pikleri çözünürlüklerine göre değerlendirir. İlk olarak, tamamen ayrılmış pikler için taban
çizgileri FastChrom algoritmasıyla hesaplanır (bkz. Johnsen *et al.*, [2013](https://doi.org/10.1039/c3an36276k)).
Ayrılmamış pik grupları için ortak taban çizgileri de aynı şekilde türetilir.

**Kritik genişliği otomatik olarak belirle** (varsayılan olarak etkin)
: FastChrom algoritması bir kritik genişlik kullanır: taban çizgisinin yeniden çizilmesine yol açan, sinyalin taban
çizgisinin altında kaldığı ardışık noktaların minimum sayısı (daha büyük değerler daha az katı bir taban çizgisi düzeltmesi
verir). Kutu işaretliyse, tespit edilen pikler arasındaki en küçük dönüm noktası genişliği (veri noktası cinsinden)
kullanılır; değilse **Kritik Genişlik** elle girilir (1 ile veri noktası sayısının beşte biri arasında bir tam sayı;
varsayılan **5**). Değiştirmek için bir nedeniniz yoksa otomatik değeri kullanın: elle girilen küçük bir değer (örneğin 5, piklerin dönüm noktaları arasındaki nokta sayısından az) taban çizgisinin pikler arasındaki gürültü çukurlarını izlemesine yol açar ve küçük piklerin alanlarını büyütür.

**Temel** sekmesi, Waters Corporation'ın Empower teori kılavuzunda ([2017](https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data))
adı geçen birkaç entegrasyon yöntemi sunar (**Entegrasyon Yöntemi**, varsayılan **Dik Düşüş**); kılavuz sıyırma
kriterleri veya oluşturma ayrıntıları vermez. **Sıyırma Oranı** Agilent Technologies (2016), **Dyson Kriteri** ise
Dyson (1998) kaynaklıdır. Her ayrılmamış
pik çifti arasındaki sınır basit bir **Dik Düşüş** çizgisiyle ayrılabilir. Dik Düşüş, çözünürlük azaldıkça pik alanlarını
giderek daha fazla bozma eğilimindedir. Alternatif olarak, pik sınırları üç "sıyırma" taban çizgisi yaklaşımından birine
uygunluk açısından test edilir: **Teğet Sıyırma**, **Üstel Sıyırma** veya **Gauss Sıyırma**. Bu, bir dizi koşulun
değerlendirilmesiyle yapılır:

1. Pik sınırı kaynaşık veya omuz olarak mı sınıflandırılmış?
2. Değerlendirilen çiftteki en az bir pik kaynaşık (veya taban çizgisi ayrık) bir pik mi, yani iki pik de omuz veya
yuvarlak pik değil mi?

Bu başlangıç koşullarından herhangi biri sağlanmazsa **sıyırma denenmez**. Aksi takdirde ek koşullar değerlendirilir:

3. Daha erken çıkan pik ana pik mi yoksa alt pik mi (pik maksimumlarının yüksekliğine göre belirlenir; daha yüksek pik
ana piktir)? Bu, **ön** veya **kuyruk** sıyırmasının uygulanacağını belirler.

4. Alt pikin tepesi, ana pikin (x ekseni boyunca) en yakın dönüm noktasından daha mı alçak?
Bu koşul sağlanmazsa **Üstel veya Gauss** sıyırma denenmez.

5. *Sıyırma-Vadi oranı* (**alt pik yüksekliğinin pikler arası sınır/vadi yüksekliğine oranı**), **Sıyırma Oranı**ndan
(Gelişmiş sekmesi, 0.001–50, varsayılan **10**) daha mı düşük?

6. Ana pikin alt pike yükseklik oranı **Dyson Kriteri**nden (Gelişmiş sekmesi, 0.001–100, varsayılan **10**) daha mı
yüksek? Dyson'ın tanımındaki gibi her iki yükseklik de taban çizgisinden ölçülür. Tepesi ana pikin yamacında duran bir
omuzda bu yükseklik yamacı da içerir; bu yüzden oran düşük çıkar ve omuzlar nadiren sıyrılır. Oran kriterden
büyük olmalıdır: ana pikin tam onda biri yüksekliğindeki bir alt pik, varsayılan 10 değerinde sıyrılmaz.
Koşul 5 veya koşul 6 sağlanmazsa **sıyırma yapılmaz**. Boş bırakılan **Sıyırma Oranı** veya **Dyson Kriteri** kutusu
o testi atlar; grafiğin altındaki bilgi bunu belirtir.

7. Alt pikin dış sınırı pikler arası sınırdan daha yüksek (veya aynı yükseklikte) mi, ya da yuvarlak pik sınırı mı?
Öyleyse teğet sıyırma mümkün değildir.

Diğer sınırı zaten bir kuyruk sıyırması olan bir pike ön sıyırma da uygulanmaz (iki sıyırma da aynı alt pik sinyalini
alırdı). Her komşu pik çifti kendi başına değerlendirilir: bir ana pik üzerinde birkaç alt pik varsa ikinci alt pik ana
pikle değil, birinci alt pikle (komşusuyla) karşılaştırılır.
Bu koşullar ayrıca ana ve alt pikin hangisi olduğunu ve her pik çifti için uygun sıyırma türünü (ön veya kuyruk) belirler.
Böylece, bir sınır yukarıdaki koşullara göre uygun bulunursa, seçilen türde sıyırma taban çizgisinin oluşturulması ve
optimizasyonu denenir. Sıyırmanın mümkün olmadığı her durumda bunun yerine Dik Düşüş kullanılır.

Ana pikten ön teğet sıyırma için, pikler arası sınırdan alt pikin başlangıcı ile maksimumu arasındaki her noktaya
(bu durumda alt pik daha erken çıkar) düz çizgiler çizilir. Kuyruk teğet sıyırma için ise çizgiler pikler arası sınır ile
alt pikin maksimumu ve sonu arasındaki her nokta arasında çizilir (alt pik artık daha geç çıkan piktir). Herhangi bir
noktada sinyalin, alt pik maksimumunun **%2**'sinden daha fazla üzerinde kalan çizgiler atılır. Geri kalanlar arasından,
bitiş noktası (teğet noktası) alt pikin dış sınırına en yakın olan çizgi seçilir; teğet noktasının ötesinde sıyırma
sinyali izler. Çizgi, pikler arası sınır ile teğet noktası arasındaki değerlerinin **%40'tan azı** karşılık gelen
kromatografik sinyal değerinin **%1**'i içinde kalıyorsa kullanılır.
Teğet çizgisi simetrik (Gauss) bir ana pikin inen yamacının üzerinde kalır; bu yüzden oradaki bir alt pik alan kaybeder.
Teğet ve üstel sıyırma, kuyruklanan bir ana pikin kuyruğundaki alt pikler için uygundur.

**Üstel Sıyırma** için, ana pikin pikler arası sınıra en yakın dönüm noktasından alt pikin başlangıcına (ön sıyırma)
veya sonuna (kuyruk sıyırma) doğru uzanan üstel bir eğri oluşturmak için aşağıdaki denklem kullanılır.

$$ H_{ex} = H_0\times e^{B\times(t_R-t_0)} $$

Burada $H_{ex}$ üstel eğri değeri, $H_0$ pikler arası sınırdaki (örn. vadi) yükseklik (sinyal), $B$ üstel
büyüme/azalma sabiti (**ön** sıyırmada pozitif veya sıfır, **kuyruk** sıyırmada negatif veya sıfır), $t_R$ ve $t_0$ ise
sırasıyla $H_{ex}$'teki ve pikler arası sınırdaki alıkonma süreleridir. Sinyal grup taban çizgisine göre zaten
düzeltilmiş olduğundan eğrinin taban çizgisi eğimi veya ofseti terimlerine ihtiyacı yoktur (ve dedektör kaymasıyla
eğilmez). $B$, eğri ile orijinal kromatografik sinyal arasındaki mutlak farkların toplamı **ana pik bölgesinde** (en
yakın dönüm noktasından pikler arası sınıra kadar) en küçük olacak şekilde uydurulur: bir değer aralığı taranır ve en iyi
değer iyileştirilir; böylece sonuç yalnızca bu farka bağlıdır ve verideki küçük değişikliklerle az değişir. Pikler arası
sınırdan alt pikin dış sınırına uzanan eğrinin en düşük noktası sıfırdan ana pik maksimumunun **%1**'i kadar veya daha
fazla farklıysa bunun yerine Dik Düşüş kullanılır; değilse eğri (negatif değerler sıfıra, sinyalin üzerindeki değerler
sinyale eşitlenerek) sıyırma taban çizgisi olarak kullanılır.

**Gauss Sıyırma** için, ana pikin bir modelini oluşturmak üzere Gauss eğrisinin aşağıdaki biçimi kullanılır.

$$ H_{gs} = H_p\times e^{-\left(\frac{t_R-t_0}{2\sigma}\right)^2} $$

Burada $H_{gs}$ Gauss eğrisi değeri, $H_p$ ana pikin maksimum sinyali, $t_0$ karşılık gelen alıkonma süresi, $t_R$
$H_{gs}$'deki alıkonma süresi ve $\sigma$, Gauss eğrisinin standart sapmasının $\sqrt{2}$'ye bölümüne eşit bir genişlik
parametresidir (başlangıç değeri, ana pik tepesi ile alt pik tarafındaki dönüm noktası arasındaki mesafeden elde edilir).
$H_p$, $t_0$ ve $\sigma$, ortaya çıkan eğri ile ana pik arasındaki mutlak farkların toplamı en küçük olana kadar optimize
edilir (L-BFGS-B, Nelder-Mead ve CG algoritmalarıyla; en iyi sonuç tutulur). Ana pikin yalnızca alt pikin ulaşmadığı
kısmı kullanılır: ana pikin tepesinden alt pike doğru, alt pikin bir tahmininin (yüksekliği ve yarı genişliğiyle bir Gauss
eğrisi) sinyalin **%1**'ini aştığı ilk noktaya kadar ve en az ana pikin alt pik tarafındaki dönüm noktasına kadar; böylece
alt pikin yükselen kenarı modeli gereğinden geniş yapmaz. Ardından nihai eğri, optimize edilmiş parametrelerle **ana** pikin tepesi ile **alt** pikin dış
sınırı arasında oluşturulur. Model daha sonra iki koşul açısından kontrol edilir:

1. Gauss eğrisinin en düşük noktası ana pik maksimumunun **%1**'inden yüksek mi?
2. Eğrinin **alt** pik bölgesindeki herhangi bir noktası orijinal sinyalin üzerinde mi (yani eğri kromatogramı kesiyor mu)?

Yukarıdakilerden herhangi biri doğruysa Gauss eğrisi reddedilir, başka sıyırma denenmez ve bunun yerine bir Dik Düşüş
çizgisi oluşturulur. Aksi takdirde Gauss eğrisi, **ana** pik tarafında orijinal kromatogramın üzerine çıktığı yerde
(en geç ana pikin dönüm noktasında) kesilir; böylece sıyırma taban çizgisi sinyalin altında kalır.
Gauss modeli simetrik olduğundan, güçlü kuyruklanma gösteren (ön sıyırmada ise güçlü önden yayılma gösteren) bir ana
pikin yavaş inen tarafının altında kalır; bu nedenle o taraftaki alt pik gereğinden fazla alan alır. Bu durumda
**Üstel Sıyırma** genellikle daha doğrudur. Bu hatayı azaltmak için, asimetrik bir ana pikin yavaş tarafında (yarı yüksekliği alt
pik tarafında tepeden, diğer taraftakinin 1,1 katından daha uzaktaysa) model, ana pikin tepesinden pikler arası sınıra
kadar olan bölgenin tamamına uydurulur.

Bir pik çifti için kabul edilebilir bir sıyırma oluşturulamazsa (teğet çizgisi, üstel veya Gauss eğrisi yukarıdaki
kontrolleri geçemezse ya da uydurma bir hatayla durursa), o çift için Dik Düşüş kullanılır ve grafiğin altındaki bilgi
çifti iki tepesinin alıkonma süreleriyle listeler.

Tüm taban çizgileri oluşturulduktan sonra, tüm pikleri entegre etmek ve pik alanlarını ($PA$) hesaplamak için
**Yamuk Kuralı** kullanılır.

$$ PA = \sum{(x_{i+1}-x_i)\times(y_{i+1}+y_i)/2} $$

Bir grubun pik alanlarının toplamı her zaman sinyal ile grup taban çizgisi arasındaki alana eşittir; bu nedenle sinyali
kısmen taban çizgisinin altında kalan (gürültü) küçük bir pik, Dik Düşüş ile hafifçe negatif bir alan alabilir.

**Sonuç Tablosu**, her pikin entegrasyon türünü **B** (taban çizgisi ayrık pik), **PD** (Dik Düşüş), **TS** (Teğet
Sıyırma), **ES** (Üstel Sıyırma) veya **GS** (Gauss Sıyırma) olarak sınıflandırır. Tür, pikin her iki sınırından
belirlenir: sınırlardan biri sıyırmaysa sıyırma türü (ana ve alt pik için), değilse sınırlardan biri dik düşüşse **PD**.
Sınır entegrasyon türleri **B**
(taban çizgisi), **PD** ya da yöntem harfinden (**T**, **E** veya **G**) sonra **F** (ön sıyırma) veya **T** (kuyruk
sıyırma) gelen bir sıyırma türüdür; örn. **ET**, üstel kuyruk sıyırmasıdır. Bunlar LCQC'nin kendi kodlarıdır: **TT**
teğet kuyruk sıyırmasıdır, Empower'daki "tangent-to-tangent" pik etiketi değildir.
**Pik Yüksekliği** grup taban çizgisinden ölçülür: sıyrılmamış bir pik için **4. Pik Algılama** sekmesindeki **Pik yüksekliği** değeridir; sıyrılmış bir alt pikin yüksekliği ve doğru tepe alıkonma süresi
(alanı gibi) sıyırma çizgisinin üzerinden ölçülür ve **8. Performans Metrikleri** sekmesi bunları Alan-Yükseklik tabak
sayısı için kullanır. Yalnızca alt pikin dönüm noktaları arasındaki noktalar aranır; bunların en yükseği bir dönüm noktasındaysa
(sinyal eksi sıyırma çizgisi orada hâlâ yükseliyorsa, örneğin bir omzun vadisine doğru), tepe alıkonma süresi korunur ve
yükseklik o anda alınır. En yüksek nokta alt pikin tepesinden yukarı tırmanılarak bulunur; tepeden dönüm noktası genişliğinin dörtte
birinden daha uzakta olan veya alt pikin grup taban çizgisi üzerindeki yüksekliğinden daha yüksek olan bir nokta ana pike aittir ve
kullanılmaz (yükseklik o zaman tepede alınır). Grafikteki tepe işaretleri, tepeyi grup taban çizgisinin üzerinde gösterir.

LCQC her pik çiftine tek bir entegrasyon yöntemi uygular. Zamanlanmış entegrasyon olayları (örn. yalnızca bir zaman
aralığında sıyırma), elle eklenen veya düzenlenen pikler ve negatif pikler desteklenmez.

**4. Pik Algılama** sekmesinde **Manuel Pik Filtreleme** ile hariç tutulan pikler sonuçlarda gösterilmez. Tüm pikler
birlikte entegre edilir; böylece diğer pikler tüm piklerle bulunan sınırlarını ve taban çizgilerini korur (ayrılmamış bir
pik grubunda komşu bir pikin hariç tutulması alanlarını değiştirmez); hariç tutulan pikler daha sonra tablodan ve
grafikten çıkarılır. Hariç tutulan pikler değiştiğinde entegrasyon sonuçları silinir ve entegrasyonun yeniden
uygulanması gerekir.

---

#### Kaynakça

Agilent Technologies (2016). *Agilent OpenLAB CDS Data Analysis Reference Guide*, document M8410-90031. Available at: <https://www.agilent.com/cs/library/usermanuals/public/DataAnalysisReferenceGuide.pdf>.

Dyson, N. (1998). *Chromatographic Integration Methods*, The Royal Society of Chemistry (RSC Chromatography Monographs series), Herefordshire, United Kingdom.

Johnsen, L.G., Skov, T., Houlberg, U., Bro, R. (2013). 'An automated method for baseline correction, peak finding and peak grouping in chromatographic data', *Analyst* **138** (12), pp. 3502-3511. DOI: <https://doi.org/10.1039/C3AN36276K>.

Waters Corporation (2017). *Empower Software Data Acquisition and Processing Theory Guide*, document 715005481 (Rev. A). Available at: <https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data>.
