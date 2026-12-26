### Kolona Özgü Metrikler

Bu modül, çeşitli kolon performans göstergelerini hesaplamak için uzunluk, partikül boyutu, akış hızı, iç çap (diğerlerinin yanı sıra) gibi çeşitli kolon özelliklerini kullanır. Ölü zaman $t_0$ dakika cinsinden girilir ve aşağıdaki denklemler için saniyeye çevrilir.

Mobil fazın **Doğrusal Hızı** $u$, kolon uzunluğu $L_c$ ve gerçek geçiş süresi $t_0$ ile basitçe ilişkilidir.

$$ u = L_c/t_0 $$

Bu denklemdeki geçiş süresini doğrulamak, yani alıkonmayan analitin gerçekten mobil fazın hızında kolondan geçip geçmediğini belirlemek için **Dolgu Gözenekliliği** $\epsilon$'u hesaplamak faydalı olabilir. **Bağlı** silika bazlı sabit fazların dolgu gözenekliliği *yaklaşık* 0.65'tir. Bu değeri referans olarak kullanarak $\epsilon$, basitçe $t_0\text{ }(s)$, $L_c\text{ }(mm)$, akış hızı $F\text{ }(mL\text{ }dk^{-1})$ ve kolon iç çapı $d_c\text{ }(mm)$ kullanılarak hesaplanabilir.

$$ \epsilon = 21\times[(Ft_0)/(d_c^2L_c)] $$

$\epsilon$'un önemli ölçüde daha yüksek veya daha düşük değerleri (sırasıyla >1 ve <0.5) analitin alıkonmasını veya sabit fazın gözeneklerinden dışlanmasını gösterir (Meyer, [2010](https://www.doi.org/10.1002/0470032677)).

Bir diğer yararlı metrik, geri basıncı $\Delta p\text{ }(bar)$ içeren **Geçirgenlik** $K$'dır. Büyük bir $K$ değeri zayıf kolon dolgusunu gösterirken, tersi bir sızıntının özelliğidir. $1.6\text{ }mL\text{ }dk^{-1}$'lik yüksek akış hızında bağlı fazlar için $15\text{ }mm^2\text{ }s^{-1}\text{ }bar^{-1}$ değerleri tipiktir.

$$ K = L_c^2/(\Delta p\, t_0) $$

**Özgül Geçirgenlik** $K^{\circ}\text{ }(mm^2)$ da akış hızı, dinamik viskozite $\eta\text{ }(mPa\text{ }s)$, kolon uzunluğu, iç çap ve geri basınç dahil edilerek hesaplanabilir (bağlı fazlar için tipik olarak $4.0\times 10^{-8}\text{ }mm^2$).

$$ K^{\circ} = 21\times 10^{-8}\times[(F\eta L_c)/(d_c^2\Delta p)] $$

Son olarak geçirgenlik, farklı kolonların karşılaştırılmasını kolaylaştıran ve **Akış Direnci** $\Phi$ ($\Phi = d_p^2/K^{\circ}$) adı verilen boyutsuz bir metrik olarak ifade edilebilir. Ek gerekli parametrelerden biri partikül boyutu $d_p\text{ }(\mu m)$'dir.

$$ \Phi = 4.7\times[(\Delta p\, d_p^2 d_c^2)/(L_c \eta F)] $$

Dolgulu HPLC kolonları için tipik $\Phi$ değeri **1000**'dir. Önemli yukarı ve aşağı sapmalar (örn. **>2000 veya <500**) sırasıyla **bir tıkanmayı veya dolgudaki boşlukları** gösterir.

Kolon performansını değerlendirmek için teorik plaka sayısı ve indirgenmiş plaka yüksekliği ve Ayırma Empedansı gibi ek boyutsuz metriklerin hesaplanması için **Teorik Plakalar** modülüne bakın.

Burada girilen **Akış Hızı**, **Teorik Plakalar** modülü tarafından da kullanılır: cihaza göre düzeltilmiş plaka sayıları (Nc) için ve kolon yerine bağlantı parçasıyla yapılan bir çalışmada **Bu kromatogramdan ölç** için.
