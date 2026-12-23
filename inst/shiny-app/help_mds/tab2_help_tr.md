### Taban Çizgisi Düzeltme

Bu modül, çeşitli algoritmalar kullanarak içe aktarılan kromatogram üzerinde taban çizgisi düzeltmesi yapar. 
**Temel** sekmesi, çeşitli düzeltme yöntemleri arasında seçim yapmak için **Taban Çizgisi Düzeltme Yöntemi** açılır
listesini içerir:

**Yinelemeli Asimetrik En Küçük Kareler (ALS)**
: 2. dereceden sonlu fark cezası ile ağırlıklı Eilers (yani Whittaker-Henderson) yumuşatmasına dayanan yinelemeli 
yakınsama (Eilers, [2003](https://doi.org/10.1021/ac034173t)). Her yinelemede mevcut taban çizgisinin üstündeki noktalar
**p**, altındakiler ise 1 − **p** ağırlığını alır; böylece küçük bir **p** değeri taban çizgisini piklerin altında tutar.
Ayrıntılı açıklama ve örnekler için örneğin Peng *et al.* ([2010](https://www.doi.org/10.1016/j.aca.2010.08.033))
çalışmasına bakınız.

**Chang Yöntemi**
: Chang *et al.* ([2007](https://doi.org/10.1016/j.jmr.2007.05.008)) tarafından geliştirilen, sinyal yoğunluğu 
yüksek kromatogramlar ve spektrumlar için gürbüz bir algoritma. Sinyal yüksek geçiren bir filtreden geçirilir ve
segmentlere bölünür; gürültü düzeyi standart sapması en düşük segmentlerden tahmin edilir, bu düzeyin iki katını aşan
noktalar (ve çevrelerindeki bir pencere) sinyal kabul edilir ve taban çizgisi kalan noktalardan enterpole edilir.

**Kök Hata Ayarlamalı Yinelemeli Yumuşatma Spline'ları (ISREA)**
: Taban çizgisini tahmin etmek için yumuşatma spline'larını kullanır (Xu *et al.*, [2021](https://www.doi.org/10.1177/0003702820955245)).

**Modifiye Polinom Uydurma (ModPolyFit)**
: Lieber & Mahadevan-Jansen ([2003](https://www.doi.org/10.1366/000370203322554518)) tarafından geliştirilen, 
otomatik polinom uydurmasına dayanan yinelemeli taban çizgisi düzeltme algoritması.

Taban çizgisi düzeltmesi, **Seçilmemiş** (varsayılan) seçilerek tamamen atlanabilir.

Bu adımı çalıştırmak için **Taban Çizgisini Hesapla** düğmesine (**Seçilmemiş** seçiliyse **Atla** düğmesine) tıklayın;
düğme her iki sekmede de bulunur. Ardından grafikte **Orijinal Sinyal**, **Taban Çizgisi** ve **Düzeltilmiş Sinyal**
(orijinal sinyal eksi taban çizgisi) gösterilir ve **Yumuşatma** sekmesinin (3. sekme) kilidi açılır. Yeniden hesaplamak
için ayarları değiştirip düğmeye tekrar tıklayın. Pik algılama (4. sekme), burada hesaplanan taban çizgisi düzeltmesini
hesaplandığı ayarlarla (**Negatifleri Kaldır** dahil) kullanır; sonradan değiştirilen bir ayar ancak taban çizgisi yeniden
hesaplandığında etkili olur. Farklı bir taban çizgisi hesaplamak yumuşatma, pik algılama ve sonraki sekmelerin sonuçlarını
siler; bu adımların yeniden çalıştırılması gerekir.
<br></br>
#### Gelişmiş seçenekler

**Gelişmiş** sekmesi **Mevcut Yöntem:** bilgisini gösterir, seçilen düzeltme yöntemine göre bağlamsal olarak değişir
ve yönteme özgü seçenekler içerir (varsayılan değerler parantez içindedir):

1. **ALS** seçenekleri, üs olarak girilen yumuşatma gücünü (**Lambda**, 6) içerir: kullanılan ikinci türev cezası
10<sup>Lambda</sup> olduğundan, daha yüksek değerler daha sert ve daha düzgün bir taban çizgisi verir (aralık 0-12). Diğer
seçenekler pozitif artıkların ağırlığı (**p**, 0,001; aralık 0,001-0,999; LCQC negatif pikleri
algılamaz, bkz. Pik Tespiti yardımı), yakınsamaya ulaşmak için gereken hata toleransı (**Hassasiyet**, 1e-8; aralık 1e-12 ile 1 arası) ve maksimum
yineleme sayısıdır (**Maksimum Yineleme**, 50; aralık 1-10000).

2. **Chang Yöntemi** seçenekleri, taban çizgisinin gürültü bileşenine göre konumunu (**Eşik**, 0,5; aralık 0-1: 0,5 baz
çizgisini gürültünün ortasına yerleştirir, daha düşük değerler onu aşağı, daha yüksek değerler yukarı, gürültü standart
sapmasının en fazla iki katı kadar kaydırır), yüksek geçiren filtre parametresini (**Alfa**, 0,95; aralık 0-1), baz
çizgisi olarak kabul edilen filtrelenmiş sinyalin düşük yoğunluklu segmentlerinin oranını (**Taban Çizgisi Oranı**, 0,2;
aralık 0,01-1), filtrelenmiş sinyalin bölüneceği segment sayısını (**Segmentler**, 100), nokta cinsinden sinyal
penceresi boyutunu (**Sinyal Penceresi**, 10; tek bir değer bir sonraki çift sayıya yükseltilir) ve taban çizgisi uydurma
yöntemini (**Uydurma Yöntemi**: varsayılan **Doğrusal** enterpolasyon veya çok daha yavaş olan **Kübik** yumuşatma
spline'ı) içerir. **Segmentler** 2'den, **Sinyal Penceresi** 1'den başlayarak kromatogramın veri noktası sayısının
onda birine kadar olabilir.

3. **ISREA** seçenekleri yakınsama kriterini (**Eta**, 10; aralık **0,1** ile **10** arası; daha düşük değerler daha
fazla yineleme gerektirir) ve maksimum yineleme sayısını (**Maksimum Yineleme**, 100; aralık 1-10000) içerir.

4. **ModPolyFit** seçenekleri polinom uydurma derecesini (**Derece**, 4; aralık 1-12), yakınsama için gereken
hassasiyeti (**Hassasiyet**, 0,001; aralık 1e-8 ile 1 arası) ve maksimum yineleme sayısını (**Maksimum Yineleme**, 100;
aralık 1-10000) içerir.

Tüm yöntemler ayrıca düzeltilmiş sinyalden negatif değerlerin kaldırılması (**Negatifleri Kaldır**, varsayılan olarak
açık) seçeneğini içerir: hesaplanan taban çizgisinin orijinal sinyalin üstünde kaldığı her yerde taban çizgisi sinyale
indirilir; böylece taban çizgisi hiçbir zaman orijinal sinyali aşmaz ve düzeltilmiş sinyal hiçbir zaman negatif olmaz.

Her değer siz yazarken kontrol edilir: aralığı dışındaki bir değer veya boş bir kutu işaretlenir ve düzeltilene kadar **Taban Çizgisini
Hesapla** düğmesi devre dışı kalır.

---

#### Kaynakça

Chang, D., Banack, C.D., Shah, S.L. (2007). 'Robust baseline correction algorithm for signal dense NMR spectra', *Journal of Magnetic Resonance* **187**, pp. 288-292. DOI: <https://doi.org/10.1016/j.jmr.2007.05.008>.

Eilers, P.H.C. (2003). 'A perfect smoother', *Analytical Chemistry* **75**, pp. 3631-3636. DOI: <https://doi.org/10.1021/ac034173t>.

Lieber, C.A., Mahadevan-Jansen, A. (2003). 'Automated Method for Subtraction of Fluorescence from Biological Raman Spectra', *Applied Spectroscopy* **57** (11), pp. 1363-1367. DOI: <https://doi.org/10.1366/000370203322554518>.

Peng, J., Peng, S., Jiang, A., Wei, J., Li, C., Tan, J. (2010). 'Asymmetric Least Squares for Multiple Spectra Baseline Correction', *Analytica Chimica Acta* **683** (1), pp. 63-68. DOI: <https://doi.org/10.1016/j.aca.2010.08.033>.

Xu, Y., Du, P., Senger, R., Robertson, J., Pirkle, J.L. (2021). 'ISREA: An Efficient Peak-Preserving Baseline Correction Algorithm for Raman Spectra', *Applied Spectroscopy* **75** (1), pp. 34-45. DOI: <https://doi.org/10.1177/0003702820955245>.
