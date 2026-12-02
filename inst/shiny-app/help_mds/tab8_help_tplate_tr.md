### Teorik Plakalar

Bu modül, **5-sigma** (**S5**), **Avrupa/İngiliz Farmakopesi** (**EP**), Alan-Yükseklik (**AH**) ve **Üstel Modifiye Gauss** (**EMG**) gibi çeşitli yöntemler kullanarak teorik plaka sayısı $N$, **Teorik Plakaya Eşdeğer Yükseklik ($HETP$)**, indirgenmiş plaka yüksekliği $h$ ve ayırma empedansı $E$'yi hesaplar.

Teorik plaka sayısı $N$, daha yüksek teorik plaka sayısının daha iyi kolon verimliliğini temsil ettiği yaygın olarak kullanılan bir kolon performans indeksidir. LCQC'de birkaç hesaplama yöntemi uygulanmaktadır. **Tam Genişlik (FW)** yöntemi, **%13.4 pik yüksekliğinde** oluşan mükemmel bir Gauss piki için teğet çizgilerinin baz çizgisi kesişimleri olarak tanımlanan Gauss pikin taban genişliği $W_b$'yi kullanır.

$$ N_{FW} = 16(t_R/W_b)^2 $$

**5-sigma (S5)** yöntemi, mükemmel bir Gauss pikin **%4.4 yükseklikte** tam olarak 5-sigma (yani 5 standart sapma) genişliğinde olduğu gerçeğini kullanır (Bidlingmeyer & Warren Jr., [1984](https://www.doi.org/10.1021/ac00278a002); Villalon, [2023](https://doi.org/10.1021/acs.jchemed.2c00588)) ve genişliği belirlemek için 5-sigma ölçüsünü kullanır. Bu, kromatografide sıkça karşılaşılan ve piki Gauss şeklinden bozan tailing ile başa çıkmaya yardımcı olur.

$$ N_{5\sigma} = 25(t_R/W_{5\sigma})^2 $$

**Avrupa Farmakopesi (EP)** yöntemi muhtemelen en popüler olanıdır ve yarı yükseklikteki pik genişliğini ($W_{50}$) alıkonma süresi $t_R$ ile birlikte kullanır. Kullanılan katsayı Alman (DAB), İngiliz (BP) ve Avrupa (EP) Farmakopelerinde **5.55**'ten Japon Farmakopesi'nde (*Rev. 15, Nisan 2006*) **5.54**'e kadar değiştiğinden, burada bunların ortalaması (**5.545**) uygulanmıştır.

$$ N_{EP} = 5.545(t_R/W_{50})^2 $$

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

Son olarak, Ayırma Empedansı $E$, geri basınç ($\Delta p$), teorik plaka sayısı, hareketli fazın dinamik viskozitesi ($\eta$, mPas cinsinden) ve geçiş süresini içeren bir kolon "kalitesi" (verimlilik) ölçüsüdür. Bir sıvı kromatografi işleminin "yüksek performanslı" kabul edilmesi için **>10000** değerleri zorunludur (Meyer, [2010](https://www.doi.org/10.1002/0470032677)). LCQC'de $E$, **Empedans Hesaplama Yöntemi** **Bireysel** seçeneğini içerdiğinde her bir bireysel $N$ değeri için ayrı ayrı hesaplanabilir ($HETP$ ve $h$ gibi). Bu durumda, aşağıdaki denklem kullanılır:

$$ E = (\Delta p t_0)/(N^2\eta) $$

Ek olarak, yöntem **Evrensel** (varsayılan) olarak ayarlandığında $N$'den bağımsız evrensel bir denklem kullanılabilir.

$$ E = (10^8/5.54^2)\times(\Delta p t_0/\eta)\times(W_{50}/t_R)^4 $$

Ölü zaman $t_0$ (bu sekmede bir pik olarak veya dakika cinsinden ayarlanır; varsayılan olarak ilk pik) kullanılan tüm piklerden önce gelmelidir. Bir pik daha erken elüe oluyorsa bunu belirten bir mesaj gösterilir: daha erken bir ölü zaman seçin ya da **4. Pik Algılama** sekmesindeki **Manuel Pik Filtreleme** ile daha önceki pikleri hariç tutun. Ölü zaman bir pik olarak ayarlandığında, kutunun yanındaki etiket hesaplamanın kullandığı ölü zamanı 3 ondalık basamakla gösterir: o pikin tepesinin veri noktaları arasında uydurulmuş zamanı; bu, pik tablosundaki alıkonma süresinden biraz farklı olabilir. **AH** yöntemi **5. Entegrasyon** sekmesindeki pik alanlarını kullanır ve bu alanlar aynı piklere ait olmalıdır: Manuel Pik Filtreleme ile hariç tutulan pikler değiştiğinde entegrasyon ve bu sekmenin sonuçları silinir ve entegrasyonun yeniden uygulanması gerekir. Alanı sıfır veya eksik olan bir pik **AH** değeri almaz. Genel olarak, sıfır veya sonsuz çıkacak bir plaka sayısı (dejenere bir pik, örneğin yüksekliği veya genişliği sıfır olan) **NA** olarak raporlanır; ondan türetilen $HETP$, $h$ ve $E$ değerleri de NA olur.

---

#### Kaynakça

Bidlingmeyer, B.A., Warren, F.V.Jr. (1984). 'Column Efficiency Measurement', *Analytical Chemistry* **56** (14), pp. 1583A-1596A. DOI: <https://doi.org/10.1021/ac00278a002>.

Foley, J.P., Dorsey, J.G. (1983). 'Equations for calculation of chromatographic figures of merit for ideal and skewed peaks', *Analytical Chemistry* **55** (4), pp. 730-737. DOI: <https://doi.org/10.1021/ac00255a033>.

Meyer, V.R. (2010). *Practical High-Performance Liquid Chromatography*, 5th Edition, John Wiley & Sons. DOI: <https://doi.org/10.1002/0470032677>.

Villalon, G.C. (2023). 'Characterization of Chromatographic Peaks with Excel', *Journal of Chemical Education* **100**, pp. 928-932. DOI: <https://doi.org/10.1021/acs.jchemed.2c00588>.

