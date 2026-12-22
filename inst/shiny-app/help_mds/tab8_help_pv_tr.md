### Pik/Vadi Oranı

İki pik taban çizgisine kadar ayrılmadığında (örneğin ana pikin yamacındaki bir safsızlık), Amerika, Avrupa ve Japon Farmakopelerinin uyumlaştırılmış kromatografi bölümleri (USP <621>, Ph. Eur. 2.2.46, JP 2.00) çözünürlük yerine **pik/vadi oranını** $p/v$ kullanır:

$$ p/v = H_p/H_v $$

$H_p$, çiftin **küçük** pikinin ekstrapole edilmiş taban çizgisi üzerindeki yüksekliği, $H_v$ ise küçük pik ile ana pik arasındaki eğrinin en alçak noktasının aynı taban çizgisi üzerindeki yüksekliğidir. Daha yüksek bir oran daha derin bir vadi ve daha iyi bir ayırma demektir; 1'e yakın bir oran neredeyse hiç vadi olmadığını (bir omuz) gösterir.

Pik çiftlerini **Çözünürlük** için olduğu gibi seçin: **Pikler 1** ve **Pikler 2** her konumda bir çift tutar ve **Görsel Seç** veya **Çiftleri Otomatik Oluştur** (komşu pik çiftleri) ile doldurulur. Ölü zaman gerekmez.

Yükseklikler diğer performans metriklerinde olduğu gibi ölçülür: taban çizgisi düzeltilmiş sinyal üzerinde, Pik Algılama'nın pik grubunun altına çizdiği düz taban çizgisinin üzerinden. Farklı gruplardaki iki pikten oluşan bir çift ya da vadisi taban çizgisine inen bir çift taban çizgisine kadar ayrılmıştır: $H_v = 0$ alır ve oran almaz (NA); özet bu çiftleri listeler. Bu tür çiftler için çözünürlüğü kullanın. Pik Algılama, iki yakın pik neredeyse taban çizgisine kadar ayrıldığında (çözünürlük yaklaşık 1.5) aralarındaki vadide, bu vadi taban çizgisinin hâlâ biraz üzerinde olsa bile, yeni bir grup başlatır. İki grubun taban çizgileri o zaman vadide birleşir; bu nedenle böyle bir çift de taban çizgisine kadar ayrılmış sayılır ve oran almaz; özet bu çiftleri ayrıca listeler.

Sonuç tablosu her çift için iki piki, küçük piki, alıkonma sürelerini, $H_p$, $H_v$ ve $p/v$ değerlerini verir. Tablonun üstündeki düğmeler tabloyu kopyalar veya dışa aktarır (Kopyala, CSV ve Excel tam değerleri alır).
