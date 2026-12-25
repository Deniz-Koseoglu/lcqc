### Eğilimler

Eğilimler sayfası bir ürünün kontrol kartlarını gösterir: tek bir sonucun (örneğin naftalinin teorik tabaka sayısı, bir bazın kuyruklanma faktörü veya bir k_ratio seçiciliği) kolondan kolona ve lottan lota nasıl değiştiğini. Kart, sürecin kararlı olup olmadığını (kontrol sınırları, seri kuralları) ve spesifikasyonu rahatça karşılayıp karşılamadığını (süreç yeterliliği) gösterir.

#### Kartlar

* **Ürün** seçin. Kaydedilmiş kartları solda listelenir; *kaydedilmedi* işaretli bir kart, siz kaydedene kadar yalnızca bu bilgisayarda bulunur.
* **Kart ekle**: ölçütü (pik, pik çifti ve kolon ölçütleri olarak gruplanmış) ve piki seçin. Pikler, ürünün test yönteminin adlandırılmış pikleridir ve yöntemin tüm sürümlerinde izlenir; böylece yeni bir yöntem sürümü kartı bölmez. Bir pik çifti ölçütü ikinci bir pik alır; k_ratio için bu, oranın payıdır: k(ikinci pik) / k(pik).
* **Spesifikasyonlardan kartlar**: ürünün onaylı yöntem sürümündeki her spesifikasyon için bir kart (bilgi spesifikasyonları dahil).
* Buraya diğer yollar: bir üründe **Eğilimler** (Ürünler ve yöntemler), bir lotta **Ürün eğiliminde** (lot sarı ile vurgulanır) ve Analizler sayfasındaki Eğilim penceresinde **Kontrol kartı olarak aç**.

#### Kartı okumak

* **Kolon başına bir nokta**: her kolonun belirleyici testi; bir tekrar enjeksiyon grubu tek nokta sayılır, ortalamasıyla. **Lot başına bir nokta**: lot ortalamaları, ayrı bir kart olarak.
* **Sıra**: test tarihine veya seri numarasına göre. **Başlangıç / Bitiş** tarihleri sınırlar; **Testi geçemeyen kolonlar dahil** testi geçemeyen kolonları tutar veya çıkarır.
* **Bireysel değerler kartı (I)** noktaları merkez çizgisi (CL), 3 sigmadaki kontrol sınırları (UCL, LCL), 1 ve 2 sigmadaki açık renkli bölge çizgileri ve spesifikasyon sınırları (LSL, USL) ile gösterir. Lotlar gölgeli bantlardır; mor noktalı çizgi yöntem sürümünün değiştiği yeri gösterir. Seri numarası, lot, analiz (A-...), tekrar enjeksiyon grubu (G-...), değer ve kurallar için imleci bir noktanın üzerine getirin.
* Renkler: turuncu = kontrol dışı (bir seri kuralı tetiklendi), kırmızı = spesifikasyon dışı. Bunlar farklı sorulardır: bir nokta spesifikasyon içinde olup yine de süreçte bir değişikliğe işaret edebilir. İçi boş nokta bir not taşır (örneğin pik bulunamadı); eşkenar dörtgen temel noktalardan çıkarılmıştır.
* **Hareketli aralık kartı (MR)** komşu noktalar arasındaki aralığı ve üst sınırını gösterir.
* **Seri kuralları** (Nelson numaralandırması): 1 bir nokta 3 sigma dışında, 2 dokuz nokta bir tarafta, 3 altı nokta art arda artıyor veya azalıyor; 4 ile 8 arası açılabilir. **Seri kuralı sinyalleri** listesinde bir satıra tıklamak analizi (veya lotu) açar.
* Kontrol sınırları için en az 8 temel nokta gerekir; 20 noktanın altında **geçicidir** (kesikli çizgi).

#### Sınırlar

* Sınırlar sabitlenene kadar kart, ilk 25 noktasından hesaplanan **deneme sınırlarını** kullanır.
* **Sınırları sabitle...** sınırları gösterilen temel noktalardan sabitler. Noktaları temel noktalardan çıkarabilirsiniz (örneğin bilinen bir kusuru olan kolon); gerekçeyi yazın. Sonraki noktalar bu sabit sınırlara göre değerlendirilir. Temel noktalardaki bir analiz sonradan geçersiz sayılırsa sınırlar olduğu gibi kalır ve bir not temel noktaların değiştiğini bildirir: gerekirse sınırları yeniden sabitleyin.
* **Sınırları kaldır...** deneme sınırlarına döner. **Kartı kaydet...** kartın ayarlarını kaydeder; **Kartı kaldır...** kaydedilmiş bir kartı kaldırır. Her değişiklik bir gerekçe ister ve veritabanının geçmişine kaydedilir.
* **Spesifikasyon sınırları öner...** (ölçütü ve pikleri ürünün onaylı yöntem sürümündeki bir spesifikasyona, örneğin sınır içermeyen bir test karışımı parametresine karşılık gelen kolonların kartında) verilerden sınır önerir: doğal süreç sınırları (merkez ± 3 grup içi sigma; en az 8 nokta, 20 noktanın altında geçici) veya gözlenen aralık, spesifikasyonun ondalık basamaklarına yuvarlanır. Sınırları düzenleyin, serbest bırakma veya bilgi seçin ve gerekçe yazın: *Taslak sürüm oluştur* bu sınırlarla yöntemin bir taslağını oluşturur (yöntemin zaten bir taslağı varsa *vN taslağına yaz*); taslağı Ürünler ve yöntemler bölümünde onaylayın. Doğal süreç sınırları kolonun kullanımını değil süreci anlatır: serbest bırakma için kullanmadan önce kontrol edin.
* Salt okunur açılmış bir veritabanında kartlar sabitlenmiş sınırlarını, sabitlenmiş sınırı olmayan bir kart ise deneme sınırlarını gösterir; hiçbir şey kaydedilemez.

#### Süreç yeterliliği ve lotlar

* Spesifikasyon sınırlarına göre **süreç yeterliliği**: Cp ve Cpk (grup içi sigmadan), Pp ve Ppk (genel SD'den), Cpk'nin %95 aralığı, spesifikasyon dışında gözlenen kolonlar ve normal dağılım varsayımıyla beklenen oran. 10 noktanın altında gösterilmez, 25'in altında belirsizdir; Shapiro-Wilk p değerinin 0,05'in altında olması verilerin normal olmadığını ve Cpk'nin yanıltabileceğini bildirir.
* **Lot tablosu** her lot için n, ortalama, SD, %RSD, en küçük, en büyük ve testi geçemeyen kolonları, ayrıca lot içi ve lotlar arası SD'yi verir.

#### Dışa aktarma

**CSV dışa aktar** kartın noktalarını sınırlarla birlikte kaydeder. **PDF raporu** listedeki tüm kartları (grafik, sınırlar, süreç yeterliliği, lot tablosu ve sinyaller) uygulamanın dilinde yazar.
