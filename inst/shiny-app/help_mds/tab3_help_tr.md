### Yumuşatma

Bu modül, taban çizgisi düzeltmesi yapıldıktan sonra (yapılmışsa) sinyal ile birinci ve ikinci türevlerin 
yumuşatılması için tasarlanmıştır. **Temel** sekmesi iki açılır liste içerir:

* **Sinyal Yumuşatma Yöntemi**: **Seçilmemiş** (yumuşatma yok), **Dikdörtgen**, **Üçgen** (varsayılan) veya iki
  Savitzky-Golay filtresinden biri (**Kuadratik** veya **Kuartik**). 2. sekmede taban çizgisi düzeltilmiş sinyale
  uygulanır.
* **Türev Yumuşatma Yöntemi**: **Seçilmemiş**, **Dikdörtgen** veya **Üçgen** (varsayılan). Pik algılamanın (4. sekme)
  ve yumuşatma nokta ve geçiş sayısının otomatik tahmininin dayandığı sinyalin birinci ve ikinci türevleri için
  kullanılır. Savitzky-Golay filtreleri türevler için kullanılamaz.

Pik algılama (4. sekme) tam olarak bu seçimleri kullanır: sinyal için **Seçilmemiş** seçildiğinde pikler yumuşatılmamış
sinyalde aranır, türevler ise burada seçilen türev yumuşatma yöntemiyle yine yumuşatılır.

Adından da anlaşılacağı gibi, **Dikdörtgen** yumuşatma, her noktayı birkaç komşu noktanın ortalamasıyla 
değiştiren basit bir *dikdörtgen kutu* algoritmasıdır. Örneğin, 3 noktalı yumuşatma için:

$$S_j=\frac{Y_{j-1}+Y_j+Y_{j+1}}{3}$$

**Üçgen** yumuşatma daha karmaşık bir ağırlıklı algoritma uygular. Örneğin, 5 noktalı yumuşatma:

$$S_j=\frac{Y_{j-2}+2Y_{j-1}+3Y_j+2Y_{j+1}+Y_{j+2}}{9}$$

Bu iki yöntemde kromatogramın her iki ucundaki birkaç nokta (her geçişte pencere genişliğinin yarısı) yumuşatılmış bir
değer almaz.

Son olarak, dijital yumuşatma polinom filtreleri olarak da bilinen Savitzky-Golay (Savitzky & Golay, 
[1964](https://doi.org/10.1021/ac60214a047)) yumuşatma yöntemleri, her nokta penceresine en küçük kareler yöntemiyle
**kuadratik** veya **kuartik** bir polinom uydurur; bu, ağırlıklı bir hareketli ortalamaya eşdeğerdir. Aynı nokta
sayısında kuartik filtre dar piklerin yüksekliğini ve genişliğini daha iyi korur, ancak gürültüyü daha az giderir.

Bu adımı çalıştırmak için **Yumuşatma Uygula** düğmesine (sinyal yöntemi **Seçilmemiş** ise **Atla** düğmesine)
tıklayın; düğme her iki sekmede de bulunur. Ardından grafikte **Orijinal Sinyal**, **Düzeltilmiş Sinyal** (taban çizgisi
düzeltmesinden sonra) ve **Yumuşatılmış Sinyal** gösterilir ve **Pik Algılama** sekmesinin (4. sekme) kilidi açılır.
Pik algılama, bu düğmeyle uygulanan yumuşatma ayarlarını kullanır (sonradan değiştirilen bir ayar ancak yumuşatma
yeniden uygulandığında etkili olur). Farklı bir yumuşatma uygulamak pik algılama ve sonraki sekmelerin sonuçlarını
siler; bu adımların yeniden çalıştırılması gerekir.
<br></br>
### Gelişmiş seçenekler

**Gelişmiş** sekmesi seçili sinyal ve türev yumuşatma yöntemlerini gösterir. Varsayılan olarak yumuşatma nokta ve
geçiş sayısı, LCQC için geliştirilen ve ortalama pik genişliğine dayanan yinelemeli bir algoritma ile otomatik olarak
belirlenir (**Yumuşatma Nokta ve Geçiş Sayısını Otomatik Belirle**); optimizasyona başlamak için tahmini bir nokta ve
geçiş sayısı sağlanmalıdır (**Otomatik Yumuşatma için Başlangıç Nokta Sayısı**, varsayılan 7, ve **Otomatik Yumuşatma
için Başlangıç Geçiş Sayısı**, varsayılan 1). Bu tahmin için net, düzgün biçimli bir pik bulunamazsa yumuşatma
yapılmaz ve bir mesaj, otomatik tahmini kapatıp nokta ve geçiş sayılarını kendiniz girmenizi ister. Bu tahmin için gürültü dalgalanmaları değil, yalnızca belirgin pikler (gürültünün belirgin biçimde üzerine
çıkan maksimumlar) kullanılır; böylece geniş pikler için yumuşatma penceresi de buna uygun olarak genişler. Genişlikler iki kat daha geniş bir deneme yumuşatmasında da kontrol edilir: (yumuşatmanın kendi yaptığı genişleme hesaba katıldığında) hâlâ güçlü biçimde (2,5 kattan fazla) büyüyorlarsa, geniş veya sık örneklenmiş piklerin tepelerindeki gürültü dalgalanmalarından kaynaklanmışlardır ve daha geniş yumuşatma kullanılır.

Otomatik belirleme kapatıldığında, yumuşatma **Noktalar** (pencere genişliği) ve **Geçişler** (filtrenin kaç kez
uygulanacağı) sayısı doğrudan ayarlanır (varsayılan 3 ve 3). Pencere en az 3 olan tek sayıda noktadan oluşmalıdır
(çift bir sayı bir artırılır) ve kromatogramın veri noktası sayısının yarısını aşamaz; 1 ile 10 arasında geçişe izin
verilir. Aralığı dışındaki bir değer işaretlenir ve düzeltilene kadar **Yumuşatma Uygula** düğmesi devre dışı kalır.

---

#### Kaynakça

Savitzky, A., Golay, M.J.E. (1964). 'Smoothing and Differentiation of Data by Simplified Least Squares Procedures', *Analytical Chemistry* **36** (8), pp. 1627-1639. DOI: <https://doi.org/10.1021/ac60214a047>.
