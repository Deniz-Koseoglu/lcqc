### Çözünürlük

Bu modül, tam genişlik, USP teğet genişliği, %50'deki genişlik ve ayırma faktörü yöntemlerini kullanarak kromatografik çözünürlüğü hesaplar. Ayrıntılı bir inceleme için bkz. Meyer ([2010](https://www.doi.org/10.1002/0470032677)).

Kromatografik çözünürlük $R$, hem pik tepeleri hem de genişlikleri hakkında bir şekilde bilgi içeren çeşitli yaklaşımlar kullanılarak iki komşu pik arasında hesaplanabilir. $R = 1$'de yalnızca pik tepeleri ayrılırken, benzer boyuttaki piklerin neredeyse tam çözünürlüğü $R >= 1.5$'te elde edilir. Daha erken çıkan bir pik (**Pikler 1**) ile **daha geç çıkan** bir pikten (**Pikler 2**) oluşan çiftler için, daha basit ve yaygın hesaplama yöntemleri alıkonma sürelerini $t_{R1}$ ve $t_{R2}$ ile ya tabandaki ($W_1$ ve $W_2$) ya da %50 pik yüksekliğindeki ($W_{0.5h1}$ ve $W_{0.5h2}$) karşılık gelen pik genişliklerini kullanır. Bu parametrelerle yaygın olarak kullanılan üç farklı denklem aşağıda sunulmaktadır. Bunların ilki tabandaki tam pik genişliğini kullanır ve bu nedenle Gauss olmayan pik şekillerinden nispeten daha fazla etkilenen en muhafazakâr ölçüdür ve genellikle diğer yöntemlerle elde edilenlerden daha düşük değerlerle sonuçlanır.

$$ R = (t_{R2}-t_{R1})/(0.5\times(W_1+W_2)) $$

$$ R = 1.176\times[(t_{R2}-t_{R1})/(W_{0.5h1}+W_{0.5h2})] $$

$$ R = (t_{R2}-t_{R1})/[1.7\times 0.5\times(W_{0.5h1}+W_{0.5h2})] $$

**USP Teğet Genişliği (USP)** yöntemi (ABD Farmakopesi <621>; kromatografi veri sistemlerindeki "USP çözünürlüğü") taban genişlikleri yerine iki pikin **teğet genişliklerini** $W_{tan}$ kullanır: bir pikin dönüm noktalarındaki teğetlerin taban çizgisini kestiği noktalar arasındaki uzaklık (bkz. **Teorik Plakalar**, **USP** yöntemi). Teğet genişliği olmayan bir pik içeren çift için değer hesaplanmaz (NA).

$$ R = 2(t_{R2}-t_{R1})/(W_{tan1}+W_{tan2}) $$

**İzokratik ayırmalar için**, bitişik pikler arasındaki teorik plaka sayısının büyük ölçüde aynı olması gereken durumlarda, $R$ değeri ayrıca pik alıkonma faktörleri ($k_1$ ve $k_2$), ayırma faktörü $\alpha$ ve ortalama teorik plaka sayısı $\overline{N}$ ile aşağıdaki denklemle (bazen **Temel Çözünürlük Denklemi** olarak adlandırılır) ilişkilendirilebilir:

$$ R = (\sqrt{\overline{N}}/4)\times[(\alpha-1)/\alpha]\times[k_2/(1+k_2)] $$

Bu denklemde (**Temel Çözünürlük Denklemi** yöntemi) $\overline{N}$, **her çiftin iki pikinin** plaka sayılarının ortalamasıdır (Avrupa Farmakopesi yöntemi, $N = 5.545\,(t_R/W_{0.5h})^2$; Meyer, 2010). İki pikten birinin plaka sayısı mevcut değilse diğerininki kullanılır.

Alıkonma faktörleri için ölü zaman $t_0$ (sıfırdan büyük) gerekir. Ölü zaman pikinden sonra veya ölü zaman dakika cinsinden girilmişse ondan sonra elüe olan en az iki pik gerekir; ölü zamanda veya ondan önce elüe olan bir pik içeren çiftler dışarıda bırakılır. Daha az pik varsa bunu belirten bir mesaj gösterilir. Ölü zaman pikinin yanındaki etiket, kullanılan ölü zamanı 3 ondalık basamakla gösterir (o pikin tepesinin veri noktaları arasında uydurulmuş zamanı).

---

#### Kaynakça

Meyer, V.R. (2010). *Practical High-Performance Liquid Chromatography*, 5th Edition, John Wiley & Sons. DOI: <https://doi.org/10.1002/0470032677>.

