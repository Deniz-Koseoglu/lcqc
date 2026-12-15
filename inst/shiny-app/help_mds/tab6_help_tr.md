### Dekonvolüsyon

Bu modül, kromatografik piklerin modellenmesi için **Yinelemeli Eğri Uydurma (ICF)** uygular. ICF, birkaç Gauss ve
değiştirilmiş Gauss modelini tek bir kromatografik pike veya bir pik grubuna uydurur ve ortaya çıkan modelin hatasını
(aşağıya bakın) yinelemeli optimizasyonla en aza indirir. Böylece, seçilen modelin sınırları içinde gerçek kromatografik
sinyale olabildiğince benzeyen bir model elde edilir. ICF, orta derecede veya tamamen kaynaşmış pikler için bir pik
dekonvolüsyon yöntemi olarak özellikle yararlıdır.

Mevcut seçenekler aşağıda açıklanmıştır.
<br></br>
#### Dekonvolüsyon Yöntemi
İş akışı şu anda **4 popüler ICF modeli** uygular ve incelenen her pik veya en fazla **5 kaynaşık pikten** oluşan her
grup için en uygun modeli otomatik olarak seçer. Bir veya daha fazla model seçilebilir; **Tüm yöntemler** (varsayılan)
dört modelin hepsini uydurur. 5'ten fazla pik içeren gruplar modellenmez: pikleri olduğu gibi entegre edilir (model
türü *none*) ve bu pikler bir mesajda listelenir. Mevcut modeller aşağıda açıklanmıştır.

**Basit Gauss**
: Aşağıdaki denkleme dayanan en basit model (Nikitas *et al.*, [2001](https://doi.org/10.1016/S0021-9673(01)00524-6)):

$$ H_{GS} = H_m\times e^{-((t_R-t_m)/2\sigma)^2} $$ 

Burada $H_m$ ve $t_m$ sırasıyla pik maksimumundaki sinyal ve alıkonma süresi, $t_R$ geçerli alıkonma süresi ve $\sigma$
eğrinin genişlik parametresidir; başlangıç değeri, dönüm noktaları arasındaki pik genişliğinin yarısıdır (denklemin bu
biçiminde eğrinin standart sapması $\sqrt{2}\sigma$'dır). Gauss modelinin optimize edilmesi gereken yalnızca 3
parametresi vardır ve bu nedenle hesaplama açısından ucuzdur, ancak kromatografik verilerde sıkça görülen **önde
yayılma (fronting) veya kuyruklanma (tailing) olaylarını karşılayamaz**.

**Üstel Olarak Değiştirilmiş Gauss (EMG)**
: EMG modeli (örn. Li, [1995](https://www.doi.org/10.1093/chromsci/33.10.568);
Nikitas *et al.*, [2001](https://doi.org/10.1016/S0021-9673(01)00524-6);
Caballero *et al.*, [2002](https://doi.org/10.1016/S0021-9673(02)00194-2);
Kalambet *et al.*, [2011](https://doi.org/10.1002/cem.1343)), bir Gauss fonksiyonunun üstel azalma fonksiyonuyla
konvolüsyonudur ve kuyruklanma ile önde yayılma gösteren kromatografik pikleri modellemede açık ara en popüler
yaklaşımdır. Standart EMG kullanılır:

$$ H_{EMG} = \frac{A}{\tau}\times e^{0.5\times(\sigma/\tau)^2 - (t_R-t_0)/\tau}\times\Phi\left(\frac{t_R-t_0}{\sigma} - \frac{\sigma}{\tau}\right) $$

Burada $\Phi$ standart normal dağılımın birikimli dağılım fonksiyonudur. Bazen şu şekilde de yazılır (Li, [1997](https://www.doi.org/10.1021/ac970481d)):

$$ H_{EMG} = \frac{A}{2\tau}\times e^{\sigma^2/(2\tau^2) + (t_0-t_R)/\tau}\times\left(1+erf\left(\frac{t_R-t_0}{\sqrt{2}\sigma} - \frac{\sigma}{\sqrt{2}\tau}\right)\right) $$ 

Burada yeni parametreler $A$ ve $\tau$ sırasıyla pik alanı ve üstel zaman sabitidir; $t_0$ ve $\sigma$ ise Gauss
bileşeninin merkezi ve standart sapmasıdır. $\tau$ kuyruklanan pikler için pozitiftir; negatif bir $\tau$, **önde
yayılan** bir pikin ayna görüntüsü eğrisini verir. Uydurma $\tau = \sigma$ değerinden başlar. EMG modelinin
hesaplanması GS veya EGH'den daha uzun sürer.

**Üstel-Gauss Hibrit (EGH)**
: EGH modeli (Lan & Jorgenson, [2001](https://doi.org/10.1016/S0021-9673(01)00594-5);
Li, [2002](https://doi.org/10.1016/S0021-9673(02)00090-0)), denkleme kesik bir üstel bileşen ekleyerek önde yayılan ve
kuyruklanan pikleri de karşılayan basitleştirilmiş bir ampirik denklemdir:

$$ H_{egh} = H_m\times e^{-(t_{R2}-t_0)^2/(2\sigma^2 + \tau\times(t_{R2}-t_0))} $$

Burada $t_{R2}$, $(2\sigma^2 + \tau\times(t_R-t_0)) > 0$ olan alıkonma süreleridir (diğer noktalarda eğri sıfırdır).
EGH, EMG'den **önemli ölçüde daha hızlı yakınsar**, ancak önde yayılan pikleri modellemede biraz daha az esnektir.

**Ampirik Olarak Dönüştürülmüş Gauss (ETG)**
: Son olarak, ETG modeli (Li, [1995](https://www.doi.org/10.1093/chromsci/33.10.568),
[1997](https://www.doi.org/10.1021/ac970481d), [2002](https://doi.org/10.1016/S0021-9673(02)00090-0)), sırasıyla pikin
**ön** ($k_l$, $\lambda_l$ ve $\alpha$) ve **arka** ($k_r$, $\lambda_r$ ve $\beta$) kenarlarını tanımlayan 6 parametre
içermesiyle benzersizdir. Pik yüksekliği $H_m$ ile birlikte toplam 7 parametre optimize edilir. Ayrıca fonksiyon, her
pik için sabit kalan ve optimize edilmeyen sol ve sağ dönüm noktası sürelerinin ($t_l$ ve $t_r$) tahminlerini gerektirir:

$$ H_{etg} = (2H_me^{0.5})/((1 + \lambda_l e^{k_l(t_l - t)})^\alpha + (1 + \lambda_r e^{k_r(t - t_r)})^\beta - 1) $$

ETG modeli, ön ve arka pik kenarlarının tanımları arasında yalnızca bir pik genliği parametresiyle (pik yüksekliğinden
türetilir) kurulan gevşek bir bağlantı sunma avantajına sahiptir. Ayrıca **7 parametrenin** yinelemeli optimizasyonuna
rağmen uydurma işlemi hızla yakınsar (hesaplama açısından pahalı **değildir**).

Bir pikin modellenen eğrisi hiçbir model için negatif olmaz, dolayısıyla uydurulan pik alanları negatif olamaz.
Yukarıdaki fonksiyonların tümü, sinyal ile model arasındaki farkı ölçen bir ceza fonksiyonuyla yinelemeli optimizasyona
tabi tutulur:

$$ E = \frac{1}{n}\sum{|y_i - \hat{y}_i|} $$

Burada $y_i$, $\hat{y}_i$ ve $n$ sırasıyla orijinal sinyal, modellenen eğri ve örneklem büyüklüğüdür (orijinal verideki
nokta sayısı) (yani ortalama mutlak hata; sonuç tablosunda **RMSE hatası** olarak verilir). Bu hata ölçütü model
performansını değerlendirmek ve GS, EMG, EGH ve ETG arasından **en uygun modeli seçmek** için kullanılır: her pik grubu
için en düşük hatayı veren model ve optimizasyon yöntemi tutulur. Pik alanları daha sonra piklerin modellenen eğrileri
yamuk kuralıyla entegre edilerek elde edilir.

Bir uyum yalnızca makulse tutulur: her pikin modellenen eğrisinin maksimumu o pikin içinde (başlangıcından bitişine,
her iki yanda yaklaşık bir dönüm noktası yarı genişliği payıyla) olmalı ve her eğrinin alanı pikin dik düşüş alanının
en az %10'u olmalıdır. Bir pikin eğrisinin komşu piki üstlendiği veya alanının yalnızca küçük bir kısmını koruduğu bir uyum, hatası en
düşük olsa bile reddedilir; kalan uyumların en iyisi kullanılır. Hiçbir modelin makul bir uyumu yoksa o grubun pikleri
bunun yerine **dik düşüş** ile entegre edilir (model türü *none*); bir bildirim ve özet bilgilerdeki bir satır bu
pikleri belirtir.

#### Diğer temel seçenekler

**Kritik genişliği otomatik olarak belirle**
: İş akışı, her pik için taban çizgisi oluşturmak üzere FastChrom algoritmasını (Johnsen *et al.*, [2013](https://doi.org/10.1039/c3an36276k))
kullanır. Algoritma, arttıkça taban çizgisi düzeltme kurallarını gevşeten bir kritik genişlik parametresi kullanır. Kutu
işaretliyse (varsayılan), tespit edilen pikler arasındaki en küçük dönüm noktası genişliği (veri noktası cinsinden)
kullanılır; değilse **Kritik Genişlik** elle ayarlanır (1 ile veri noktası sayısının beşte biri arasında bir tam sayı;
varsayılan **5**). Değiştirmek için bir nedeniniz yoksa otomatik değeri kullanın: elle girilen küçük bir değer (örneğin 5, piklerin dönüm noktaları arasındaki nokta sayısından az) taban çizgisinin pikler arasındaki gürültü çukurlarını izlemesine yol açar ve küçük piklerin alanlarını büyütür.

**Taban Çizgisi Ayrık Pikleri Modelle**
: Varsayılan olarak, taban çizgisi ayrık pikler modellenmez, çünkü pik alanlarını doğru şekilde entegre etmek için
bu gerekli değildir. Ancak bu onay kutusu etkinleştirilerek modellenebilirler. Kutu kapalıyken kalan tüm pikler taban
çizgisi ayrıksa **Dekonvolüsyon Uygula** devre dışı kalır.

**Dekonvolüe edilecek pikler**
: Grupları dekonvolüe edilecek pikler. Kutu, dekonvolüe edilebilen tüm piklerle doldurulur: 2–5 pikli grupların kaynaşık
pikleri ve **Taban Çizgisi Ayrık Pikleri Modelle** işaretliyse taban çizgisinden ayrık pikler (**Manuel Pik Filtreleme**
ile hariç tutulan pikler hiçbir zaman). **Detaylı Seçim**, **7. Pik Simetrisi** sekmesindekiyle aynı pik seçiciyi her
pikin grubuyla birlikte açar; dekonvolüe edilemeyen pikler gri gösterilir. **Tüm pikleri dahil et** kutuyu yeniden
doldurur. Kaynaşık pikler birlikte uydurulur; bu nedenle bir grubun tek bir pikini seçmek tüm grubu modeller. Seçili piki
olmayan gruplar olduğu gibi integre edilir (model türü **NONE**) ve özet bunları listeler. Daha az pik seçmek, uzun süren
bir dekonvolüsyonu hızlandırmanın en basit yoludur.
<br></br>
#### Gelişmiş seçenekler
**Gelişmiş** sekmesi ek seçenekler sunar:

**Optimizasyon Metodu**
: Yinelemeli uydurma sırasında yakınsamaya ulaşmak için kullanılan algoritma(lar). Seçenekler arasında **Nelder-Mead**,
**Broyden-Fletcher-Goldfarb-Shanno (BFGS)** ve sınırlı varyantı (**L-BFGS-B**) ile **Benzetilmiş Tavlama** bulunur.
Varsayılan olarak tüm algoritmalar kullanılır ve her pik grubu için yukarıdaki hataya göre en iyi performansı gösteren
seçilir. Sınırlı varyant için parametre sınırları yalnızca **EMG** modelinde uygulanır (pik alanı 0 ile grubun alanının
1.5 katı arasında, merkez tepeden $\pm 5\sigma$ içinde, $\sigma$ tahminin 1/20'si ile 10 katı arasında, $\tau$ $-10\sigma$
ile $10\sigma$ arasında); diğer modellerde sınırsız çalışır.

**EMG Temsili**
: EMG denkleminin biçimini seçer; **EMG1** varsayılandır, **EMG2** ise Li ([1997](https://www.doi.org/10.1021/ac970481d))
tarafından yazılan biçimdir. Daha fazla ayrıntı için yukarıdaki EMG denklemlerine bakın. İki biçim matematiksel olarak
özdeştir, dolayısıyla her iki seçenek de aynı eğriyi verir.

#### Dekonvolüsyonun çalıştırılması
**Dekonvolüsyon Uygula**, uydurmayı ayrı bir arka plan R sürecinde çalıştırır; böylece uygulama yanıt vermeye devam eder.
Seçilen her pik grubu her model ve her optimizasyon yöntemi için bir kez uydurulur: varsayılan ayarlarla (dört modelin ve
dört optimizasyon yönteminin tümü) bu, grup başına 16 uydurma demektir ve 4–5 kaynaşık pikten oluşan geniş bir grubun tek
bir uydurması birkaç saniye sürebilir. Düğmenin altındaki **Tahmini süre**, uydurma sayısını ve bunların bu bilgisayarda
yaklaşık ne kadar süreceğini gösterir (paketle gelen örneklerde ölçülmüş ve uygulama tahmine ilk ihtiyaç duyduğunda
yapılan kısa bir hız testiyle ölçeklenmiştir). Tahmin 2 dakikayı aşarsa **Dekonvolüsyon Uygula** önce **Ayarları
değiştir** (**Detaylı Seçim** ile daha az pik ya da daha az model veya optimizasyon yöntemi) veya **Yine de çalıştır**
seçeneklerini sunar. Çalışırken bir iletişim kutusu ilerlemeyi (**Model uydurma k / N**) ve kalan süreyi gösterir;
**İptal** düğmesi dekonvolüsyonu durdurur.

Bir pik grubunun uydurması başarısız olursa, bir mesaj bunu bildirir (biliniyorsa o grubun pikleriyle birlikte) ve neyin
denenebileceğini önerir: başka modeller veya optimizasyon yöntemleri ya da elle ayarlanmış bir kritik genişlik.

**4. Pik Algılama** sekmesinde **Manuel Pik Filtreleme** ile hariç tutulan pikler sonuçlarda gösterilmez. Başka pikler
de içeren bir grup yine tüm pikleriyle birlikte modellenir; böylece diğer pikler tüm piklerle bulunan modellerini korur
(ayrılmamış bir pik grubunda komşu bir pikin hariç tutulması alanlarını değiştirmez); hariç tutulan pikler daha sonra
tablodan ve tek tek modellerin grafiğinden çıkarılır. Tüm pikleri hariç tutulmuş bir grup modellenmez. Hariç tutulan pikler değiştiğinde dekonvolüsyon sonuçları silinir ve yeni bir dekonvolüsyondan
önce entegrasyonun yeniden uygulanması gerekir.

---

#### Kaynakça

Caballero, R.D., García-Álvarez-Coque, M.C., Baeza-Baeza, J.J. (2002). 'Parabolic-Lorentzian modified Gaussian model for describing and deconvolving chromatographic peaks', *Journal of Chromatography A* **954** (1), pp. 59-76. DOI: <https://doi.org/10.1016/S0021-9673(02)00194-2>.

Johnsen, L.G., Skov, T., Houlberg, U., Bro, R. (2013). 'An automated method for baseline correction, peak finding and peak grouping in chromatographic data', *Analyst* **138** (12), pp. 3502-3511. DOI: <https://doi.org/10.1039/C3AN36276K>.

Kalambet, Y., Kozmin, Y., Mikhailova, K., Nagaev, I., Tikhonov, P. (2011). 'Reconstruction of Chromatographic Peaks using the Exponentially Modified Gaussian Function', *Journal of Chemometrics* **25** (7), pp. 352-356. DOI: <https://doi.org/10.1002/cem.1343>.

Lan, K., Jorgenson, J.W. (2001). 'A Hybrid of Exponential and Gaussian Functions as a Simple Model of Asymmetric Chromatographic Peaks', *Journal of Chromatography A* **915** (1), pp. 1-13. DOI: <https://doi.org/10.1016/S0021-9673(01)00594-5>.

Li, J. (1995). 'A Simplified Exponentially Modified Gaussian Function for Modeling Chromatographic Peaks', *Journal of Chromatographic Science* **33**, pp. 568-572. DOI: <https://doi.org/10.1093/chromsci/33.10.568>.

Li, J. (1997). 'Development and Evaluation of Flexible Empirical Peak Functions for Processing Chromatographic Peaks', *Analytical Chemistry* **69**, pp. 4452-4462. DOI: <https://doi.org/10.1021/ac970481d>.

Li, J. (2002). 'Comparison of the Capability of Peak Functions in Describing Real Chromatographic Peaks', *Journal of Chromatography A* **952** (1), pp. 63-70. DOI: <https://doi.org/10.1016/S0021-9673(02)00090-0>.

Nikitas, P., Pappa-Louisi, A., Papageorgiou, A. (2001). 'On the Equations Describing Chromatographic Peaks and the Problem of the Deconvolution of Overlapped Peaks', *Journal of Chromatography A* **912** (1), pp. 13-29. DOI: <https://doi.org/10.1016/S0021-9673(01)00524-6>.
