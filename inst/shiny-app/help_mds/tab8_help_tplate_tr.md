### Teorik Plakalar

Bu modül, uyumlaştırılmış **USP/EP/JP**'nin **yarı yükseklik genişliği** (**USP**), 2022 öncesi USP'nin **teğet genişliği** (**TAN**), **5-sigma** (**S5**), Alan-Yükseklik (**AH**), **Üstel Modifiye Gauss** (**EMG**) ve **istatistiksel momentler** (**MOM**) gibi çeşitli yöntemler kullanarak teorik plaka sayısı $N$, **Teorik Plakaya Eşdeğer Yükseklik ($HETP$)**, indirgenmiş plaka yüksekliği $h$ ve ayırma empedansı $E$'yi hesaplar; isteğe bağlı olarak cihaza göre düzeltme ve gradyan pik kapasitesi de hesaplanır (aşağıya bakın).

Teorik plaka sayısı $N$, daha yüksek teorik plaka sayısının daha iyi kolon verimliliğini temsil ettiği yaygın olarak kullanılan bir kolon performans indeksidir. LCQC'de birkaç hesaplama yöntemi uygulanmaktadır.

**USP** yöntemi, ABD, Avrupa ve Japon Farmakopelerinin uyumlaştırılmış kromatografi bölümlerinin (USP <621>, Ph. Eur. 2.2.46 ve JP 2.00; Aralık 2022'den beri yürürlükte) plaka sayısıdır. Yarı yükseklikteki pik genişliğini ($W_{50}$) ve alıkonma süresi $t_R$'yi, farmakopelerin verdiği **5.54** katsayısıyla kullanır (tam Gauss değeri $8\ln 2 = 5.545$'tir). Avrupa Farmakopesi (EP) plaka sayısıyla ve güncel kromatografi veri sistemlerinin "USP plaka sayısı" ile aynıdır.

$$ N_{USP} = 5.54(t_R/W_{50})^2 $$

**Teğet (TAN)** yöntemi, **2022 öncesi** USP'nin plaka sayısıdır (eski kromatografi veri sistemlerinin "USP plaka sayısı" ve LCQC'nin 1.1 sürümüne kadarki **USP** yöntemi). **Teğet genişliğini** $W_{tan}$ kullanır: pikin iki **dönüm noktasından** (yükselen ve alçalan kenarlarının en dik noktaları) teğetler çizilir ve $W_{tan}$, bu teğetlerin pikin taban çizgisini kestiği noktalar arasındaki uzaklıktır (taban çizgisinden ayrılmış bir pik için başlangıçtan bitişe düz çizgi, kaynaşmış bir pik grubu için grubun ortak taban çizgisi).

$$ N_{TAN} = 16(t_R/W_{tan})^2 $$

Bir tarafında dönüm noktası olmayan (örneğin daha büyük bir pikin yamacındaki omuz) ya da teğetleri taban çizgisini kesmeyen bir pikin teğet genişliği yoktur: $N_{TAN}$ değeri boş (NA) bırakılır ve sonuçların altındaki bilgi bu piki ve nedenini belirtir.

**Tam Genişlik (FW)** yöntemi aynı denklemi **%13.4 pik yüksekliğindeki** pik genişliği $W_b$ ile kullanır; mükemmel bir Gauss piki bu yükseklikte tam olarak teğet genişliği ($4\sigma$) kadar geniştir. **Bu yalnızca Gauss pikleri için geçerlidir**: kuyruklanan bir pik %13.4 yükseklikte teğet genişliğinden daha geniştir, bu nedenle $N_{FW}$ teğet değerinden düşüktür (üstel modifiye Gauss piki için, üstel zaman sabiti standart sapmaya eşitken yaklaşık %10, iki katıyken yaklaşık %27). Eski kromatografi yazılımlarının teğet plaka sayısıyla karşılaştırmak için **TAN** yöntemini kullanın.

$$ N_{FW} = 16(t_R/W_b)^2 $$

**5-sigma (S5)** yöntemi, mükemmel bir Gauss pikin **%4.4 yükseklikte** tam olarak 5-sigma (yani 5 standart sapma) genişliğinde olduğu gerçeğini kullanır (Bidlingmeyer & Warren Jr., [1984](https://www.doi.org/10.1021/ac00278a002); Villalon, [2023](https://doi.org/10.1021/acs.jchemed.2c00588)) ve genişliği belirlemek için 5-sigma ölçüsünü kullanır. Bu, kromatografide sıkça karşılaşılan ve piki Gauss şeklinden bozan tailing ile başa çıkmaya yardımcı olur.

$$ N_{5\sigma} = 25(t_R/W_{5\sigma})^2 $$

Alternatif bir denklem, *yaklaşık* **%60.7** pik yüksekliğindeki teorik Gauss dönüm noktası genişliğini kullanır.

$$ N_{inf} = 4(t_R/w_{60.7})^2 $$

Adından da anlaşılacağı gibi, **Alan-Yükseklik (AH)** yöntemi $N$'yi hesaplamak için pik alanı $A$ ve yükseklik $H$'yi kullanır.

$$ N_{AH} = 2\pi(t_RH/A)^2 $$

Yukarıdaki tüm yöntemler, pratik kromatografide neredeyse hiç karşılaşılmayan gerçek Gauss pik şekline dayanmaktadır. Tailing ve (daha az yaygın olan) fronting olayları pik şeklini bozar ve hesaplamada hatalara neden olur. Foley & Dorsey ([1983](https://www.doi.org/10.1021/ac00255a033)) tarafından önerilen ve Üstel Modifiye Gauss (EMG) modeline dayanan basit bir denklem, "yaklaşık olarak doğru" (Meyer, [2010](https://www.doi.org/10.1002/0470032677)) $N$ değerleri verir. Denklem, pik genişliğini ($W_{10}$) ve %10 yükseklikteki yarı genişlikleri (sırasıyla arka ve ön genişlik için $b$ ve $a$) kullanır. Bu denklemle elde edilen teorik plaka sayısı genellikle diğer yöntemlerden daha düşüktür.

$$ N_{EMG} = (41.7(t_R/W_{10})^2)/(b/a + 1.25) $$

Ayrıca plaka yüksekliği hesaplanır; **Teorik Plakaya Eşdeğer Yükseklik (HETP)** olarak da bilinen bu değer, kromatografik dengenin sağlandığı mm (veya µm) cinsinden mesafedir. Bu basitçe $N$ ve kolon uzunluğu $L$ ile ilişkilidir:

$$ HETP = L/N $$

HETP'den, sabit fazın ortalama partikül boyutu $d_p$ (µm cinsinden) biliniyorsa, indirgenmiş plaka yüksekliği $h$ de hesaplanabilir; $h$ boyutsuz bir parametredir ve farklı uzunluk ve partikül boyutundaki kolonları daha kolay karşılaştırmak için kullanılabilir. $h$ değerleri **2 ile 5 arasında olmalıdır (düşük daha iyidir)**. Örneğin, 3 değerinde, 3 sabit faz katmanı üzerinde tam kromatografik denge elde edilir (Meyer, [2010](https://www.doi.org/10.1002/0470032677)).

$$ h = HETP/d_p $$

Son olarak, Ayırma Empedansı $E$, geri basınç ($\Delta p$), teorik plaka sayısı, hareketli fazın dinamik viskozitesi ($\eta$, mPas cinsinden) ve geçiş süresini içeren bir kolon "kalitesi" (verimlilik) ölçüsüdür. $E$ boyutsuzdur ve **değer ne kadar düşükse o kadar iyidir**: çok iyi paketlenmiş kolonlar yaklaşık **2000** değerine ulaşırken, **10000**'in çok üzerindeki değerler kötü bir kolonu gösterir (Meyer, [2010](https://www.doi.org/10.1002/0470032677)). LCQC'de $E$, **Empedans Hesaplama Yöntemi** **Bireysel** seçeneğini içerdiğinde her bir bireysel $N$ değeri için ayrı ayrı hesaplanabilir ($HETP$ ve $h$ gibi). Bu durumda, aşağıdaki denklem kullanılır:

$$ E = (\Delta p t_0)/(N^2\eta) $$

Ek olarak, yöntem **Evrensel** (varsayılan) olarak ayarlandığında $N$'den bağımsız evrensel bir denklem kullanılabilir.

$$ E = (10^8/5.54^2)\times(\Delta p t_0/\eta)\times(W_{50}/t_R)^4 $$

Ölü zaman $t_0$ (bu sekmede bir pik olarak veya dakika cinsinden ayarlanır, sıfırdan büyük; varsayılan olarak ilk pik) kullanılan tüm piklerden önce gelmelidir. Bir pik daha erken elüe oluyorsa bunu belirten bir mesaj gösterilir: daha erken bir ölü zaman seçin ya da **4. Pik Algılama** sekmesindeki **Manuel Pik Filtreleme** ile daha önceki pikleri hariç tutun. Ölü zaman bir pik olarak ayarlandığında, kutunun yanındaki etiket hesaplamanın kullandığı ölü zamanı 3 ondalık basamakla gösterir: o pikin tepesinin veri noktaları arasında uydurulmuş zamanı; bu, pik tablosundaki alıkonma süresinden biraz farklı olabilir. **AH** yöntemi **5. Entegrasyon** sekmesindeki pik alanlarını kullanır ve bu alanlar aynı piklere ait olmalıdır: Manuel Pik Filtreleme ile hariç tutulan pikler değiştiğinde entegrasyon ve bu sekmenin sonuçları silinir ve entegrasyonun yeniden uygulanması gerekir; **AH** ile hesaplanan plaka sayıları, entegrasyon yeniden uygulandığında da (örneğin başka bir yöntemle) silinir. Hariç tutulan pikler sonuçlarda gösterilmez; diğer piklerin plaka sayıları tüm piklerle bulunan sınırlar ve taban çizgileriyle hesaplanır, bu nedenle komşu bir pikin hariç tutulması onları değiştirmez. Alanı sıfır veya eksik olan bir pik **AH** değeri almaz. Genel olarak, sıfır veya sonsuz çıkacak bir plaka sayısı (dejenere bir pik, örneğin yüksekliği veya genişliği sıfır olan) **NA** olarak raporlanır; ondan türetilen $HETP$, $h$ ve $E$ değerleri de NA olur.

#### İstatistiksel momentler (MOM)

**İstatistiksel momentler (MOM)** yöntemi pik şekli hakkında hiçbir varsayım yapmaz. Pikin başlangıcı ile sonu arasında (birleşik pikler için dik bölme çizgileri arasında) taban çizgisi düzeltilmiş pikin ağırlık merkezini $M_1$ (birinci moment) ve varyansını $M_2$ (ikinci merkezi moment) kullanır:

$$ N_{MOM} = M_1^2/M_2 $$

Böylece kuyruklanan bir pik, yarı yükseklik yöntemlerinin olduğundan yüksek verdiği değer yerine gerçek, daha düşük plaka sayısını alır. Momentler gürültüye ve pikin nerede kesildiğine duyarlıdır: iyi ayrılmış ve sinyal/gürültü oranı iyi olan piklerde kullanın. MOM adıyla seçilir; **Tümü** içinde yer almaz, ancak onunla birlikte seçilebilir.

#### Cihazın bant genişlemesi için düzeltme (Nc)

Enjektör, borular ve dedektör hücresi her piki genişletir. Pikleri yalnızca birkaç µL genişliğinde olan, küçük partiküllü kısa ve dar kolonlarda ölçülen plaka sayısı kolonun kendi değerinin %20-50 altında olabilir. Varyanslar toplanır; bu yüzden kolonun kendi plaka sayısı, her pikin varyansından cihazın varyansı $\sigma^2_{ec}$, alıkonma süresinden de cihazın gecikmesi $t_{ec} = V_{ec}/F$ çıkarılarak bulunur ($F$ akış hızıdır):

$$ N_c = (t_R - t_{ec})^2/(t_R^2/N - \sigma^2_{ec}) $$

Düzeltilmiş plaka sayıları seçilen her yöntem için **Nc** olarak eklenir (MOM için tam, genişliğe dayalı yöntemler için yaklaşık). Cihaz bir pikin varyansının %90'ını veya daha fazlasını oluşturuyorsa pik **NA** alır: fark o zaman çoğunlukla gürültüdür.

Cihazı ölçmek için kolonu ölü hacmi sıfır bir bağlantı parçasıyla değiştirin ve kolon testinin akış hızında, enjeksiyon hacminde ve dedektör ayarlarında küçük, tutulmayan bir işaretleyici (örneğin urasil) enjekte edin. Bu çalışmayı yükleyin, pikini bulun, akış hızını **Ek Performans Metrikleri** altında girin ve **Bu kromatogramdan ölç** düğmesine tıklayın: **Kolon dışı hacim (µL)** ve **Kolon dışı varyans (µL²)** pikin momentlerinden doldurulur. Borular, dedektör hücresi veya akış hızı değiştiğinde yeniden ölçün.

Bu iki değer yönteme değil cihaza aittir: bir analizle birlikte kaydedilirler ama yöntem sürümünde asla saklanmazlar; bir yöntem uygulandığında bu bilgisayarın değerleri korunur. Bir toplu iş, veritabanında toplu işin cihazı için kayıtlı değerleri, bunlar yoksa bu sekmedeki değerleri kullanır. Düzeltilmiş bir plaka sayısı için spesifikasyon varsa (örneğin *Plaka sayısı N, cihaz düzeltmeli (USP)*), sertifika düzeltilmiş değeri gösterir.

Veritabanı ile değerler cihaz başına saklanabilir: **Bir cihaza kaydet...** bu sekmenin iki değerini, ölçümün akış hızı ve tarihiyle birlikte veritabanındaki bir cihaza kaydeder (yüklü dosyanın cihazı önceden seçilidir ve yerine geçeceği değerler gösterilir); **Bir cihazdan...** ise bunları bir cihaz için kaydedilmiş değerlerle doldurur. Veritabanının **Tanımlar** sayfası da bunları gösterir ve düzenler; cihazın geçmişi her değişikliği saklar. Varyans hacim biriminde (µL²) saklanır, bu yüzden başka akış hızlarında da geçerlidir.

#### Pik kapasitesi (gradyan testleri)

Gradyan testi için **Gradyan süresi (dk)** girin. Pik kapasitesi, yani birim çözünürlükte yan yana gradyana sığan pik sayısı, raporlanan piklerin ortalama $4\sigma$ genişliğinden $\bar{w}$ hesaplanır ($4\sigma = 1.699\,W_{50}$, yarı yükseklikteki genişlikten):

$$ n_c = 1 + t_g/\bar{w} $$

Özet bilgide gösterilir ve analizle birlikte *Pik kapasitesi (gradyan)* olarak kaydedilir; böylece bir spesifikasyon, trend veya sertifikada kullanılabilir. İzokratik test için alanı boş bırakın.

---

#### Kaynakça

Bidlingmeyer, B.A., Warren, F.V.Jr. (1984). 'Column Efficiency Measurement', *Analytical Chemistry* **56** (14), pp. 1583A-1596A. DOI: <https://doi.org/10.1021/ac00278a002>.

Foley, J.P., Dorsey, J.G. (1983). 'Equations for calculation of chromatographic figures of merit for ideal and skewed peaks', *Analytical Chemistry* **55** (4), pp. 730-737. DOI: <https://doi.org/10.1021/ac00255a033>.

Gritti, F., Guiochon, G. (2011). 'Accurate measurements of peak variances: importance of this accuracy in the determination of the true corrected plate heights of chromatographic columns', *Journal of Chromatography A* **1218**, pp. 4452-4461.

Meyer, V.R. (2010). *Practical High-Performance Liquid Chromatography*, 5th Edition, John Wiley & Sons. DOI: <https://doi.org/10.1002/0470032677>.

Neue, U.D. (2005). 'Theory of peak capacity in gradient elution', *Journal of Chromatography A* **1079**, pp. 153-161. DOI: <https://doi.org/10.1016/j.chroma.2005.03.008>.

Villalon, G.C. (2023). 'Characterization of Chromatographic Peaks with Excel', *Journal of Chemical Education* **100**, pp. 928-932. DOI: <https://doi.org/10.1021/acs.jchemed.2c00588>.

