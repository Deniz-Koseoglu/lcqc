### Alıkonma Faktörü

Alıkonma faktörü $k$, bir analitin alıkonmayan bir çözünene (ters faz ayırmaları için ürasil gibi) kıyasla göreli alıkonmasını ölçmek için kullanılır. Ölü zaman $t_0$'dan, diğer adıyla geçiş zamanından, aşağıdaki basit denklem kullanılarak hesaplanır:

$$ k = (t_R-t_0)/t_0 $$

Tipik RP ayırmaları, 1 ile 10 arasında (zor ayırmalar için 20'ye kadar) $k$ değerlerine sahip bileşikler içerir. Ölü zamanı manuel olarak (dakika cinsinden) girmenin yanı sıra, **Ölü Zaman (t0) Modu**'nu **Pike Dayalı** olarak ayarlayarak ölü zamanı piklerden birinin alıkonma süresi olarak belirlemek de mümkündür. Bu durumda en az iki pik gerekir; tek bir pik varsa ölü zamanı dakika cinsinden girin. Ölü zaman pikinin yanındaki etiket, kullanılan ölü zamanı 3 ondalık basamakla gösterir (o pikin tepesinin veri noktaları arasında uydurulmuş zamanı).

#### Bağıl Alıkonma

İsteğe bağlı olarak bir **Referans Pik (Bağıl Alıkonma)** seçin: referans (standart) pik, örneğin bir test karışımının ana bileşiği. Sonuçlar bu durumda her pik $i$ için uyumlaştırılmış USP <621>, Ph. Eur. 2.2.46 ve JP 2.00'ın iki bağıl alıkonmasını da verir:

$$ r = (t_{Ri}-t_M)/(t_{Rst}-t_M) = k_i/k_{st} $$

$$ r_G = t_{Ri}/t_{Rst} $$

$r$, ölü zaman $t_M$ ($t_0$) için düzeltilmiş bağıl alıkonmadır; $r_G$ ise düzeltilmemiş bağıl alıkonma, birçok monografın "bağıl alıkonma süresi"dir (RRT). $t_{Rst}$, referans pikin alıkonma süresidir; referans pik $r = r_G = 1$ alır. Referans pik ölü zamandan sonra çıkmalıdır. Raporun (**9. Raporlama** modülü) **RRT** değeri, bu referans pike göre $r_G$'dir. **Seçilmemiş** (varsayılan) seçiliyken bağıl alıkonma hesaplanmaz.
