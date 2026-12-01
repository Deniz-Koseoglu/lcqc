### Baz Çizgisi Düzeltmesi

Bu modül, çeşitli algoritmalar kullanarak içe aktarılan kromatogram üzerinde baz çizgisi düzeltmesi yapar. 
**Temel** sekmesi, çeşitli düzeltme yöntemleri arasında seçim yapmak için bir açılır liste içerir:

**Yinelemeli Asimetrik En Küçük Kareler (ALS)**
: 2. dereceden sonlu fark cezası ile ağırlıklı Eilers (yani Whittaker-Henderson) yumuşatmasına dayanan yinelemeli 
yakınsama (Eilers, [2003](https://doi.org/10.1021/ac034173t)). Ayrıntılı açıklama ve örnekler için örneğin 
Peng *et al.* ([2010](https://www.doi.org/10.1016/j.aca.2010.08.033)) çalışmasına bakınız.

**Chang Yöntemi**
: Chang *et al.* ([2007](https://doi.org/10.1016/j.jmr.2007.05.008)) tarafından geliştirilen, sinyal yoğunluğu 
yüksek kromatogramlar ve spektrumlar için gürbüz bir algoritma.

**Kök Hata Ayarlamalı Yinelemeli Yumuşatma Spline'ları (ISREA)**
: Baz çizgisini tahmin etmek için yumuşatma spline'larını kullanır (Xue *et al.*, [2021](https://www.doi.org/10.1177/0003702820955245)).

**Modifiye Polinom Uyumu (ModPolyFit)**
: Lieber & Mahadevan-Jansen ([2003](https://www.doi.org/10.1366/000370203322554518)) tarafından geliştirilen, 
otomatik polinom uydurmasına dayanan yinelemeli baz çizgisi düzeltme algoritması.

Baz çizgisi düzeltmesi, **Yok** (varsayılan) seçilerek tamamen atlanabilir.
<br></br>
#### Gelişmiş seçenekler

**Gelişmiş** sekmesi, seçilen düzeltme yöntemine göre bağlamsal olarak değişir ve çeşitli yönteme özgü 
seçenekler içerir:

1. **ALS** seçenekleri ikinci türev kısıtlamasını (**Lambda**), pozitif artıkların ağırlıklarını (**p**), 
yakınsamaya ulaşmak için gereken hata toleransını (hassasiyet) (**prec**) ve maksimum yineleme sayısını 
(**Maks. Yineleme**) içerir.

2. **Chang Yöntemi** seçenekleri, baz çizgisinin gürültü bileşenine göre konumunu (**Eşik**), yüksek geçiren 
filtre parametresini (**alpha**), baz çizgisi olarak kabul edilen filtrelenmiş sinyalin düşük yoğunluklu 
parçalarının oranını (**Baz Çizgisi Oranı**), filtrelenmiş sinyalin bölüneceği segment sayısını (**Segmentler**), 
nokta cinsinden sinyal penceresi boyutunu (**Sinyal Penceresi**) ve baz çizgisi uydurma yöntemini 
(doğrusal veya kübik; **Uydurma Yöntemi**) içerir.

3. **ISREA** seçenekleri **0.0001** ile **10** arasında yakınsama kriterini (**Eta**) ve maksimum yineleme 
sayısını (**Maks. Yineleme**) içerir.

4. **ModPolyFit** seçenekleri polinom uydurma derecesini (**Derece**), yakınsama için gereken hassasiyeti 
(**Hassasiyet**) ve maksimum yineleme sayısını (**Maks. Yineleme**) içerir.

Tüm yöntemler ayrıca düzeltilmiş sinyalden negatif değerlerin kaldırılması (**Negatifleri Kaldır**) seçeneğini 
içerir, böylece baz çizgisi sinyal değerleri hiçbir zaman orijinal değerleri aşmaz.

---

#### Kaynakça

Chang, D., Banack, C.D., Shah, S.L. (2007). 'Robust baseline correction algorithm for signal dense NMR spectra', *Journal of Magnetic Resonance* **187**, pp. 288-292. DOI: <https://doi.org/10.1016/j.jmr.2007.05.008>.

Eilers, P.H.C. (2003). 'A perfect smoother', *Analytical Chemistry* **75**, pp. 3631-3636. DOI: <https://doi.org/10.1021/ac034173t>.

Lieber, C.A., Mahadevan-Jansen, A. (2003). 'Automated Method for Subtraction of Fluorescence from Biological Raman Spectra', *Applied Spectroscopy* **57** (11), pp. 1363-1367. DOI: <https://doi.org/10.1366/000370203322554518>.

Peng, J., Peng, S., Jiang, A., Wei, J., Li, C., Tan, J. (2010). 'Asymmetric Least Squares for Multiple Spectra Baseline Correction', *Analytica Chimica Acta* **683** (1), pp. 63-68. DOI: <https://doi.org/10.1016/j.aca.2010.08.033>.

Xu, Y., Du, P., Senger, R., Robertson, J., Pirkle, J.L. (2021). 'ISREA: An Efficient Peak-Preserving Baseline Correction Algorithm for Raman Spectra', *Applied Spectroscopy* **75** (1), pp. 34-45. DOI: <https://doi.org/10.1177/0003702820955245>.

