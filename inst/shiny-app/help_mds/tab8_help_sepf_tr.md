### Ayırma Faktörü

Bu modül, herhangi bir sayıda pik çifti için alıkonma ve **ayırma faktörlerini** hesaplar. Ayırma faktörü $\alpha$ (veya bazı eski metinlerde *göreli alıkonma*), bir kromatogramdaki herhangi iki pik arasındaki göreli ayırma derecesini belirlemek için kullanışlıdır. Bu nedenle bir **seçicilik ölçüsüdür**. İki pik $i$ ve **daha geç çıkan** $j$ için, $\alpha$ alıkonma faktörleri $k_i$ ve $k_j$'nin basit bir oranı olarak hesaplanabilir. Eğer $\alpha \le 1$ ise, bileşenler arasında **ayırma olmaz**.

$$ \alpha = k_j/k_i $$

Alıkonma faktörleri için ölü zaman $t_0$ (sıfırdan büyük) gerekir. Ölü zaman pikinden sonra veya ölü zaman dakika cinsinden girilmişse ondan sonra elüe olan en az iki pik gerekir; ölü zamanda veya ondan önce elüe olan bir pik içeren çiftler dışarıda bırakılır. Daha az pik varsa bunu belirten bir mesaj gösterilir. Ölü zaman pikinin yanındaki etiket, kullanılan ölü zamanı 3 ondalık basamakla gösterir (o pikin tepesinin veri noktaları arasında uydurulmuş zamanı).
