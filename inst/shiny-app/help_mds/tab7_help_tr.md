### Pik Simetrisi

Kromatografik veriler için Birleşik Devletler Farmakopesi (USP)/Avrupa Farmakopesi (EP) **Kuyruklama Faktörü** ($T_f$) ve **Asimetri Faktörü** ($A_s$) dahil olmak üzere yaygın asimetri metriklerini hesaplar. Ek olarak, **taban çizgisinde ayrılmış** pikler için Wahab *et al.* ([2017](https://doi.org/10.1016/j.chroma.2017.06.031)) tarafından önerilen **Toplam Pik Analizi (TPA)** iş akışı da uygulanmaktadır.

**Temel** sekmesi, kullanıcıya aşağıdakileri içeren bir **Modelleme Yöntemi** seçimi sunar (aşağıdaki yöntemlerden biri veya birkaçı ya da **Tüm yöntemler**):

**Asimetri Faktörü $A_s$ (%10)**
: Pikin **arka** ($B_{10}$) ve **ön** ($A_{10}$) kenarlarında %10 pik yüksekliğindeki yarı genişliklerin oranı olarak hesaplanır. Bu nedenle, **1'den büyük** değerler kuyruklanmayı (tailing), 1'den küçük değerler önden yayılmayı (fronting) gösterir; tam olarak 1 olan bir değer ise mükemmel simetrik bir pikin özelliğidir.

$$ A_s = B_{10}/A_{10} $$

**Simetri (Kuyruklama) Faktörü $T_f$ (%5)**: USP <621> ve Ph. Eur. 2.2.46'nın simetri faktörü (orada $A_S$ olarak gösterilir)
: **%5 pik yüksekliğindeki** yarı genişlikleri kullanan başka bir yaygın metriktir (yani %5 yükseklikteki pik genişliği $W_{0.05} = A_5+B_5$, ön yarı genişliğin iki katına bölünür).

$$ T_f = \frac{(A_5+B_5)}{2A_5} $$

Dejenere bir pik için (örneğin tepesi başlangıcında veya bitişinde olduğundan bir yarı genişliği sıfır olan ya da ölçülemeyen pik) $A_s$ ve $T_f$, sonsuz bir değer yerine **NA** olarak raporlanır.

**Toplam Pik Analizi (TPA)**
: $T_f$ veya $A_s$'den hangisi kullanılırsa kullanılsın, çeşitli farmakopelerde belirtilen kabul kriterleri **0.8-1.8** aralığını kabul edilebilir olarak listeler. Uygulamada, tipik test analitleri için **0.9-1.2** değerleri rutin olarak elde edilir ve tercih edilir. Hem $T_f$ hem de $A_s$ yalnızca kuyruklanmanın veya önden yayılmanın **göreli** miktarı hakkında bilgi verir, ancak ikisinin birlikte bulunduğu durumları hesaba katamaz. Örneğin, hem kuyruklanma hem de önden yayılma içeren genişlemiş bir pik (sözde *Eyfel Kulesi* etkisi), Gauss profilinden büyük ölçüde sapmış olmasına rağmen 1'e yakın $T_f$ ve $A_s$ değerlerine sahip olabilir. Kuyruklanma ve önden yayılmanın toplam pik şekline mutlak ve göreli katkılarını ayrı ayrı ölçmek ve sonuçları etkili bir şekilde görselleştirmek için bu modül, Wahab *et al.* ([2017](https://doi.org/10.1016/j.chroma.2017.06.031)) tarafından basit bir görsel ve nicel değerlendirme aracı olarak geliştirilen **Toplam Pik Analizi (TPA)** iş akışını da uygular. İlk olarak Gauss standart sapması $\sigma$, maksimum sinyali **bire normalize edilmiş** bir pikten, pik yüksekliğinin $H$ kesrindeki pik genişliği $W_H$ kullanılarak tahmin edilir (LCQC $H = 0.85$, yani pik yüksekliğinin %85'ini kullanır):

$$ \sigma = W_H/(2\sqrt{2\ln(1/H)}) $$

$\sigma$ tahmini, kromatografik piklerin tepelerinin (pik yüksekliğinin **%80-85**'inin üzerinde) ciddi biçimde bozulmuş piklerde bile genellikle Gauss dağılımını yakından izlediği gerçeğinden yararlanır. Böylece tahmin edilen $\sigma$, 1'e eşit bir pik maksimumu ve gerçek pik alıkonma süresi kullanılarak bir Gauss modeli oluşturulur. Ardından kısıtlamalı bir optimizasyon yöntemi (bkz. **Optimizasyon Yöntemi**), Gauss modelinin tepe kısmı gerçek kromatografik pike eşit olacak veya onun içinde kalacak şekilde $\sigma$'yı iyileştirir. Pik yüksekliğinin %80'i ile %90'ı arasında hiç veri noktası yoksa (çok az veri noktası olan pikler), $\sigma$'yı iyileştirecek veri yoktur; bu durumda $\sigma$ aynı şekilde, az sayıda noktanın daha doğru ölçtüğü, pik yüksekliğinin %60'ındaki pik genişliğinden hesaplanır. Son olarak mutlak ve göreli (%) kalıntılar, pikin ön ve arka kenarları için ayrı ayrı hesaplanır ve önden yayılma ile kuyruklanma derecesinin ayrı nicel ölçülerini verir. TPA **yalnızca taban çizgisinde ayrılmış pikler** için sunulur; seçilen diğer pikler için yalnızca $A_s$/$T_f$ hesaplanır. Modellenemeyen bir pik (yüksekliğinin %85'inde veya %60'ında ölçülebilir bir genişliği olmayan) atlanır ve atlanan pikleri listeleyen bir bildirim gösterilir. Her pik ayrıca pik tepesinin solundaki ve sağındaki kalıntı toplamlarına göre TPA'ya uygunluk açısından değerlendirilir. Gauss modelinin tamamen orijinal kromatografik pikin içinde kalması beklenir, ancak bu nadiren böyledir ve modelin pikin üzerinde kaldığı yerlerde negatif kalıntılar oluşur. Pik tepesinin herhangi bir tarafında kalıntıların **>%50**'si negatifse, toplamları negatifse **ve** model o taraftaki kendi alanının **%8**'inden fazlası kadar pikin üzerinde kalıyorsa, pik TPA için uygun kabul edilmez (sonuç tablosunda ✖). %8'lik tolerans, yuvarlama hatalarının ve taban çizgisi gürültüsünün düzgün şekilli pikleri uygunsuz göstermesini önler: modelle örtüşen bir pikte kalıntılar çok küçüktür ve yaklaşık yarısı rastlantısal olarak negatiftir. Bu toleransla Gauss pikleri ile hafif kuyruklanma veya önden yayılma gösteren pikler ($A_s$ yaklaşık 0.67-1.5) uygundur. Bir tarafta modelden belirgin biçimde daha dik olan pikler (daha güçlü kuyruklanma veya önden yayılma; iki taraf da aynı şekilde değerlendirilir), düz tepeli pikler ve benzer yükseklikte iki maksimumu olan pikler uygun değildir. Model pik tepesini kaçırdığında da pik uygunsuz çıkabilir: pik tepesindeki gürültü, modelin ortalandığı tepe konumunu kaydırır; bu nedenle sınıra yakın pikler ($A_s$ yaklaşık 1.3-1.5 veya yaklaşık 0.67-0.77), olağan gürültü düzeylerinde bile (bir kalite kontrol standardındaki gibi birkaç yüzlük S/N) uygunsuz çıkabilir; daha gürültülü pikler ve üzerinde çok az veri noktası bulunan pikler de uygunsuz çıkabilir. Pikle birlikte elüe olan omuz pikleri (pik yüksekliğinin yaklaşık %20'sine kadar) genellikle modeli pikin içinde bırakır ve piki uygunsuz yapmaz; bunun yerine önden yayılma ve kuyruklanma kalıntılarında görünürler. **Modellenmiş Pik Grafiği** çıktı sekmesi (yalnızca TPA seçildiğinde gösterilir) her modellenmiş pikin TPA grafiğini görüntüler.
<br></br>
#### Diğer temel seçenekler
**Optimizasyon Yöntemi**
: Gauss modelinin yinelemeli optimizasyonu için kullanılacak yöntemi belirtir. Yalnızca **Toplam Pik Analizi (TPA)** ile ilgilidir. Mevcut yöntemler **Doğrusal Olmayan Programlama** (varsayılan; model pikin içinde kalır) ve **Yarı-Newton (L-BFGS-B)** (bu kısıt olmadan) yöntemleridir.

**Pikler**
: İşlenecek piklerin indekslerini listeler (salt okunur). Her yeni pik tespitinden sonra ve 4. sekmede Manuel Pik Filtreleme ile hariç tutulan pikler her değiştiğinde liste, taban çizgisinde ayrılmış ve hariç tutulmamış piklerle doldurulur ve bu sekmenin önceki sonuçları silinir. Pikler **Detaylı Seçim** (etkileşimli pik seçimi) ile değiştirilebilir; **Çözünmüş tüm pikleri dahil et** düğmesi, hariç tutulmamış tüm taban çizgisinde ayrılmış pikleri listeye geri yükler.
<br></br>
#### Gelişmiş seçenekler
**Gelişmiş** sekmesinde ek seçenekler mevcuttur.

**Kritik genişliği otomatik olarak belirle**
: Piklerin altındaki FastChrom taban çizgisi için kullanılan kritik genişlik parametresinin otomatik olarak mı (tespit edilen bir pikin dönüm noktaları arasındaki en küçük mesafeden) tahmin edileceğini, yoksa veri noktası sayısı olarak manuel olarak mı (**Kritik Genişlik**, 1 ile kromatogram nokta sayısının beşte biri arasında) belirtileceğini gösteren bir onay kutusu (varsayılan olarak açık). Değiştirmek için bir nedeniniz yoksa otomatik değeri kullanın: elle girilen küçük bir değer (örneğin 5, piklerin dönüm noktaları arasındaki nokta sayısından az) taban çizgisinin pikler arasındaki gürültü çukurlarını izlemesine yol açar.

**Genişlikleri Göster**
: Algoritma, pik boyunca belirli noktalarda genişlikleri ve yarı genişlikleri hesaplar. Bu anahtar (varsayılan olarak kapalı), bunların **Sonuç Tablosuna** dahil edilmesini açar/kapatır.

---

#### Kaynakça

Wahab, M.F., Patel, D.C., Armstrong, D.W. (2017). 'Total Peak Shape Analysis: Detection and Quantitation of Concurrent Fronting, Tailing, and Their Effect on Asymmetry Measurements', *Journal of Chromatography A* **1509**, pp. 163-170. DOI: <https://doi.org/10.1016/j.chroma.2017.06.031>.
