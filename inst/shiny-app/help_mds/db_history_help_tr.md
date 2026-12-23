### Analizler ve izlenebilirlik raporları

#### Analizleri bulma
**Filtreler**
: Serbest metin (seri numarası, lot, sipariş referansı, parça numarası, numune adı veya kimliği), ürün, lot (alt
lotlarıyla birlikte), analizin kaydedildiği veya enjekte edildiği tarih aralığı (varsayılan olarak son 30 gün), karar,
analist, cihaz, test karışımı ve yöntem sürümü. **Yalnızca geçerli analizler**, artık hesaba katılmayan analizleri
(yeniden işlenmiş, geçersiz kılınmış, yeniden test ile geçilmiş) gizler; işareti kaldırırsanız bunlar gerekçeleriyle
gri olarak görünür. **Yalnızca bağlı olmayanlar**, bir kolona bağlanmadan kaydedilmiş veya içe aktarılmış analizleri
listeler.

**Anahtar ölçütler ve pik seçiciler**
: Her biri bir pikin ölçütü olan en fazla dört sonuç sütunu. Bir çalıştırmada fazladan bir pik olduğunda pik numaraları
kaydığı için pik, her analizde bir **pik seçici** ile bulunur: toleranslı (varsayılan %3) bir alıkonma süresi (**tR**)
veya en büyük pike göre bağıl alıkonma (**RRT**), bir pik adı veya numarası ya da alıkonma faktörü k ≥ 1 olan pikler
üzerinden en küçük / en büyük değer (böylece ölü zaman işaretçisi belirleyici olmaz). Hiç pik veya iki pik içeren
bir pencere hücreyi boş bırakır ve işaretler; hücre asla yanlış pikten doldurulmaz. Varsayılan: N (USP) en küçük, Tf en
büyük ve Rs (USP) en küçük. Bir çakıştırmada bir pike tıklamak, alıkonma süresini ilk anahtar ölçüt için kullanır. Seçim
bu bilgisayarda saklanır.

#### Aç
**Aç** (tek analiz) önce onay ister ve şu anda açık olan analizin veritabanına kaydedilip kaydedilmediğini belirtir.
Arşivlenmiş dosya bu bilgisayara kopyalanır ve parmak iziyle karşılaştırılır (değiştirilmiş veya hasarlı bir dosya
reddedilir), ardından tam kaydedildiği haliyle açılır. Veritabanının belirttiği kolon bağlanır ve sayfa yeniden
yüklendikten sonra bu sayfanın filtreleri geri gelir.

**A-... analizinden değiştirildi**
: Veritabanından açılan bir analiz düzenlenebilir kalır. Bir ayar veya sonuç saklanan analizden farklı olduğu anda
etiket sarıya döner (**A-000124 analizinden değiştirildi (kaydedilmedi)**) ve 9. sekmenin PDF raporu bunu alt bilgisinde
belirtir. Yeniden kaydetmek, açıldığı analizin yeniden işlemesi olarak bağlanan yeni bir analiz oluşturur.

#### Çakıştır, Karşılaştır, Eğilim
**Çakıştır** (2 ile 50 analiz)
: Kromatogramları, bu bilgisayarda saklanan küçük iz dosyalarından tek bir grafikte. En büyük = 1'e veya bir pikin
yüksekliğine göre normalize edin, kaydırarak üst üste dizin, ürünün referans analizini (kesikli) ekleyin veya tam
çözünürlüğü arşivden okuyun.

**Karşılaştır**
: Anahtar ölçütler yan yana (satırlar: ölçüt ve pik seçici; sütunlar: analizler), CSV olarak dışa aktarılabilir.

**Eğilim**
: Seçim, lot veya ürün üzerinde bir ölçüt ve pik seçici; kayıt tarihine, enjeksiyon tarihine veya seri numarasına
karşı. Noktalar karara göre renklendirilir; pencerede tek bir pik bulunmayan analizler içi boş gösterilir. Ortalama ve
± 3 SS çizgileri ile istatistikler (n, ortalama, SS, BSS, en küçük, en büyük) gösterilir; CSV dışa aktarımı.

#### Değişiklikler (her biri gerekçeyle, kaydedilir)
**Karar ver**, **Geçersiz kıl** (analiz görünür kalır ancak artık hesaba katılmaz; geri alınamaz), **Kolona bağla**
(veya bağlantıyı kaldır), **İlişkiyi düzelt** (başka bir analizin yeniden testi veya yeniden işlemesi) ve **Ürün
referansı yap**. Değişiklik sevk edilmiş bir kolonun başarılı testini ortadan kaldırabilecekse iletişim kutusu uyarır ve
kolon **Dikkat** listesine alınır. **.lcqc indir**, başlığında veritabanının güncel bağlantısını taşıyan arşivlenmiş
dosyayı verir.

#### İzlenebilirlik
Bir lot, seri numarası, sipariş veya iade referansı, donanım lotu ya da test karışımı lotu yazın veya okutun ya da
tarihlerle birlikte bir cihaz veya dolum istasyonu seçin. **İleriye doğru izleme** (bir lot, donanım lotu, test
karışımı lotu, cihaz veya dolum istasyonundan) dokunduğu her kolonu, her birinin tüm sevkiyatlarıyla, ardından
analizleri, belgeleri ve **geri çağırma listesini** listeler: bu kolonlardan herhangi birinin şimdiye kadar sevk
edildiği her sipariş ve **dikkat** gerektiren kolonlar. **Geriye doğru izleme** (bir seri numarasından veya bir sipariş
ya da iade referansından) kolondan ürününe, lotuna, analizlerine, belgelerine, sevkiyatlarına ve tüm geçmişine gider.
Sonucu CSV (Excel'de açılır) veya PDF (uygulamanın dilinde) olarak dışa aktarın ve PDF'i veritabanına kaydedin.

#### Veritabanından önce kaydedilmiş analizler
**Eski analizleri içe aktar...**, Kaydet/yükle ile kaydedilmiş .lcqc dosyalarını (veya bunları içeren bir klasörü)
okur, her birinin ne olduğunu gösterir (ne zaman ve kim tarafından kaydedildiği, LCQC sürümü, bulunan seri numarası,
yeni mi yoksa veritabanında zaten var mı, hasarlı, daha yeni biçim, güncel olmayan sonuçlar) ve bunları değiştirmeden
arşive aktarır. Seri numarası bilinmeyen analizler kolonsuz içe aktarılır. İçe aktarılan analizler LCQC'de zaten test edilmiş
bir kolonun durumunu hiçbir zaman değiştirmez.
