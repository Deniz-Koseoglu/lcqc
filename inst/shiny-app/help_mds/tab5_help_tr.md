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
varsayılan **5**).

**Temel** sekmesi, çoğu Waters Corporation ([2017](https://www.waters.com/content/dam/waters/en/library/white-papers/2007/720000494en.pdf))
tarafından açıklanan birkaç entegrasyon yöntemi sunar (**Entegrasyon Yöntemi**, varsayılan **Dik Düşüş**). Her ayrılmamış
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
yüksek? Alt pik vadiden yüksekse, vadinin üzerindeki yükseklikler karşılaştırılır.
5. ve 6. koşullardan herhangi biri sağlanmazsa **sıyırma yapılmaz**.

7. Alt pikin dış sınırı pikler arası sınırdan daha yüksek (veya aynı yükseklikte) mi, ya da yuvarlak pik sınırı mı?
Öyleyse teğet sıyırma mümkün değildir.

Diğer sınırı zaten bir kuyruk sıyırması olan bir pike ön sıyırma da uygulanmaz.
Bu koşullar ayrıca ana ve alt pikin hangisi olduğunu ve her pik çifti için uygun sıyırma türünü (ön veya kuyruk) belirler.
Böylece, bir sınır yukarıdaki koşullara göre uygun bulunursa, seçilen türde sıyırma taban çizgisinin oluşturulması ve
optimizasyonu denenir. Sıyırmanın mümkün olmadığı her durumda bunun yerine Dik Düşüş kullanılır.

Ana pikten ön teğet sıyırma için, pikler arası sınırdan alt pikin başlangıcı ile maksimumu arasındaki her noktaya
(bu durumda alt pik daha erken çıkar) düz çizgiler çizilir. Kuyruk teğet sıyırma için ise çizgiler pikler arası sınır ile
alt pikin maksimumu ve sonu arasındaki her nokta arasında çizilir (alt pik artık daha geç çıkan piktir). Herhangi bir
noktada sinyalin, alt pik maksimumunun **%2**'sinden daha fazla üzerinde kalan çizgiler atılır. Geri kalanlar arasından,
bitiş noktası alt pikin dış sınırına en yakın olan çizgi seçilir; bu çizgi, değerlerinin **%40'tan azı** karşılık gelen
kromatografik sinyal değerinin **%1**'i içinde kalıyorsa kullanılır.

**Üstel Sıyırma** için, ana pikin pikler arası sınıra en yakın dönüm noktasından alt pikin başlangıcına (ön sıyırma)
veya sonuna (kuyruk sıyırma) doğru uzanan üstel bir eğri oluşturmak için aşağıdaki denklem kullanılır.

$$ H_{ex} = H_0\times e^{B\times(t_R-t_0)} + A\times t_R + C $$

Burada $H_{ex}$ üstel eğri değeri, $H_0$ pikler arası sınırdaki (örn. vadi) yükseklik (sinyal), $B$ üstel
büyüme/azalma sabiti (**ön** sıyırmada pozitif veya sıfır, **kuyruk** sıyırmada negatif veya sıfır), $A$ ana pikin taban
çizgisinin eğimi, $C$ ana pikin taban çizgisi ofseti, $t_R$ ve $t_0$ ise sırasıyla $H_{ex}$'teki ve pikler arası sınırdaki
alıkonma süreleridir. Başlangıç üstel eğrisi $B$ ve $C$ değerlerinin her ikisi de **0** olacak şekilde oluşturulur.
Ofset sabiti $C$ daha sonra sonuç ile pikler arası sınırdaki sinyal arasındaki farkla belirlenir ve üstel uyumun $B$
sabiti, eğri ile orijinal kromatografik sinyal arasındaki mutlak farkların toplamı **ana pik bölgesinde** (en yakın dönüm
noktasından pikler arası sınıra kadar) en küçük olacak şekilde optimize edilir. Son olarak, optimize edilmiş $B$ ve $C$
sabitleriyle pikler arası sınırdan alt pikin dış sınırına uzanan üstel eğri çizilir. Bu eğrinin en düşük noktası sıfırdan
ana pik maksimumunun **%1**'i kadar veya daha fazla farklıysa bunun yerine Dik Düşüş kullanılır; değilse eğri (negatif
değerler sıfıra, sinyalin üzerindeki değerler sinyale eşitlenerek) sıyırma taban çizgisi olarak kullanılır.

**Gauss Sıyırma** için, ana pikin tepesi ile pikler arası sınır arasında bir model oluşturmak üzere Gauss eğrisinin
aşağıdaki biçimi kullanılır.

$$ H_{gs} = H_p\times e^{-\left(\frac{t_R-t_0}{2\sigma}\right)^2} $$

Burada $H_{gs}$ Gauss eğrisi değeri, $H_p$ ana pikin maksimum sinyali, $t_0$ karşılık gelen alıkonma süresi, $t_R$
$H_{gs}$'deki alıkonma süresi ve $\sigma$ bir genişlik parametresidir (başlangıç değeri, ana pik tepesi ile alt pik
tarafındaki dönüm noktası arasındaki mesafedir). $H_p$, $t_0$ ve $\sigma$, ortaya çıkan eğri ile orijinal ana pik
arasındaki mutlak farkların toplamı en küçük olana kadar optimize edilir (L-BFGS-B, Nelder-Mead ve CG algoritmalarıyla;
en iyi sonuç tutulur). Ardından nihai eğri, optimize edilmiş parametrelerle **ana** pikin tepesi ile **alt** pikin dış
sınırı arasında oluşturulur. Model daha sonra iki koşul açısından kontrol edilir:

1. Gauss eğrisinin en düşük noktası ana pik maksimumunun **%1**'inden yüksek mi?
2. Eğrinin **alt** pik bölgesindeki herhangi bir noktası orijinal sinyalin üzerinde mi (yani eğri kromatogramı kesiyor mu)?

Yukarıdakilerden herhangi biri doğruysa Gauss eğrisi reddedilir, başka sıyırma denenmez ve bunun yerine bir Dik Düşüş
çizgisi oluşturulur. Aksi takdirde Gauss eğrisi, **ana** pik tarafında orijinal kromatogramın üzerine çıktığı yerde
(en geç ana pikin dönüm noktasında) kesilir; böylece sıyırma taban çizgisi sinyalin altında kalır.

Tüm taban çizgileri oluşturulduktan sonra, tüm pikleri entegre etmek ve pik alanlarını ($PA$) hesaplamak için
**Yamuk Kuralı** kullanılır.

$$ PA = \sum{(x_{i+1}-x_i)\times(y_{i+1}+y_i)/2} $$

**Sonuç Tablosu**, her pikin entegrasyon türünü **B** (taban çizgisi ayrık pik), **PD** (Dik Düşüş), **TS** (Teğet
Sıyırma), **ES** (Üstel Sıyırma) veya **GS** (Gauss Sıyırma) olarak sınıflandırır. Sınır entegrasyon türleri **B**
(taban çizgisi), **PD** ya da yöntem harfinden (**T**, **E** veya **G**) sonra **F** (ön sıyırma) veya **T** (kuyruk
sıyırma) gelen bir sıyırma türüdür; örn. **ET**, üstel kuyruk sıyırmasıdır.

**4. Pik Algılama** sekmesinde **Manuel Pik Filtreleme** ile hariç tutulan pikler entegre edilmez. Hariç tutulan bir pik
bir ayrılmamış pik grubunun pikleri arasında yer alıyorsa, iki yanındaki pikler ayrı gruplar olarak ele alınır. Hariç
tutulan pikler değiştiğinde entegrasyon sonuçları silinir ve entegrasyonun yeniden uygulanması gerekir.

---

#### Kaynakça

Johnsen, L.G., Skov, T., Houlberg, U., Bro, R. (2013). 'An automated method for baseline correction, peak finding and peak grouping in chromatographic data', *Analyst* **138** (12), pp. 3502-3511. DOI: <https://doi.org/10.1039/C3AN36276K>.

Waters Corporation (2017). *Empower Software Data Acquisition and Processing Theory Guide*, document 715005481 (Rev. A). Available at: <https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data>.
