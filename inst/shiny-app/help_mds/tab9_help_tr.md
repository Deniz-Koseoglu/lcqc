### Raporlama

Bu modül, **kalite güvence sertifikası** olarak kullanılmak üzere HPLC kolonları için özlü .PDF performans raporlarını dışa aktarmak için kullanılır. Rapor doğrudan LCQC'nin yerleşik PDF motoru tarafından oluşturulur; bu nedenle başka bir yazılıma (Quarto veya LaTeX gibi) gerek yoktur. Rapor, uygulamada seçili olan dilde yazılır ve **LC_Col_Report_&lt;tarih ve saat&gt;.pdf** adıyla kaydedilir. Sağlanan seçenekler çoğunlukla açıklayıcıdır ve aşağıda listelenmiştir.

#### Rapor Seçenekleri
Bu modül, kullanıcının rapora hangi pik verilerini dahil edeceğini seçmesine, isim ve konsantrasyon ataması seçenekleriyle birlikte olanak tanır.

**Grafik Seçimi**
: Raporda görüntülenecek kromatogramın kaynağını seçin. **Pik İntegrasyonu** veya **Pik Dekonvolüsyonu** seçildiğinde, veriler sırasıyla **5. Entegrasyon** veya **6. Dekonvolüsyon** modüllerinden alınır (**Pik Dekonvolüsyonu**, dekonvolüsyon çalıştırıldıktan sonra sunulur).

**Pik İndekslerini Girin**
: Rapora dahil edilecek piklerin **indekslerini** gösterir. Pikler, **Detaylı Seçim** düğmesinin açtığı etkileşimli pik seçici penceresinde seçilir; kutunun içine elle yazılamaz. Manuel Pik Filtreleme ile hariç tutulan pikler rapora alınmaz.

**Pik Adlarını Girin**
: **Noktalı virgülle** (;) ayrılmış pik adlarının seçilen piklerin sırasıyla girilmesini kolaylaştırır (**isteğe bağlı**). Hiçbir ad virgül içermiyorsa noktalı virgül yerine virgül de kullanılabilir (*1,2-Diklorobenzen* gibi bir ad için noktalı virgül gerekir). **Detaylı Seçim**'de de mevcuttur; orada seçilen pikler için adları ve konsantrasyonları yeniden yazar. Sayıları seçilen pik sayısından farklıysa adlar (bir uyarıyla) yok sayılır ve pikler "Pik 1", "Pik 2" vb. olarak etiketlenir. Adı boş bırakılan bir pik (örn. *Urasil;;Anisol*) "Pik" ve numarasıyla etiketlenir.

**Pik Konsantrasyonlarını Girin**
: Virgülle ayrılmış pik konsantrasyonlarının seçilen piklerin sırasıyla girilmesini kolaylaştırır (**isteğe bağlı**). **Detaylı Seçim**'de de mevcuttur. Sayıları seçilen pik sayısından farklıysa (bir uyarıyla) yok sayılırlar. Konsantrasyonu boş bırakılan bir pik (örn. *250,,500*) test karışımında konsantrasyonsuz listelenir.

**Konsantrasyon birimi**
: Konsantrasyon birimi olarak kullanılacak metin dizesini belirtmek için kullanılır (örn. **ppm**).
<br></br>
#### Teorik Plakalar
Kullanıcı bu bölümde rapora hangi teorik plaka metriklerini dahil edeceğini seçebilir ve her biri için bir **Spesifikasyon** girebilir (örn. **>5000**; alan, metrik işaretlendiğinde etkinleşir): tüm pikler için tek bir değer ya da seçilen her pik için virgülle ayrılmış birer değer (örn. **>5000, >8000**); **>10,000** örneğindeki gibi bir sayının içindeki virgül binlik ayırıcı olarak okunur. 5 farklı yöntemin metrikleri mevcuttur: **USP** (uyumlaştırılmış USP/EP/JP'nin yarı yükseklik plaka sayısı), **Teğet** (2022 öncesi USP'nin teğet genişliği plaka sayısı), **Alan-Yükseklik (AH)**, **5-Sigma (S5)** ve/veya **Üstel Modifiye Gauss (EMG)**. Varsayılan olarak yalnızca **USP** işaretlidir: bir kolon raporu için genellikle tek bir plaka sayısı yeterlidir. İstenen sayıda metrik işaretlenebilir; beşi de varsayılan olarak verilerin alındığı **8. Performans Metrikleri** modülünde hesaplanır, bu nedenle başka bir metrik o modüle geri dönmeden burada eklenebilir. Spesifikasyon yalnızca girildiğinde yazdırılır. Gözlemlenen değerler ve spesifikasyonları okunabilir bir yazı boyutunda yan yana sığmadığında (spesifikasyonu olan çok sayıda metrik), spesifikasyon gözlemlenen değerlerin altında, aynı sütunlarda yazdırılır: her pik için aynıysa son satır **Spesifikasyon** olarak, değilse ayrı bir tablo olarak. Seçilen pikler için sonucu olmayan işaretli bir metrik rapora alınmaz; işaretli metriklerin hiçbirinin sonucu yoksa bir mesaj gösterilir ve rapor oluşturulmaz.
<br></br>
#### Asimetri Metrikleri
Önceki bölüme benzer şekilde, dahil edilecek asimetri metrikleri spesifikasyonlarıyla birlikte (örn. **0.8-1.8**) burada seçilir: kolon test sertifikalarında sıkça verilen **Asimetri Faktörü As (%10)**, pik yüksekliğinin %10'unda $b/a$, ve/veya USP <621> ve Ph. Eur. 2.2.46'nın **Simetri (Kuyruklama) Faktörü Tf (%5)**, pik yüksekliğinin %5'inde $(a+b)/2a$ (varsayılan farmakope sınırları 0.8-1.8). **TPA Grafiklerini Ekle**, seçilen piklerin **Toplam Pik Analizi (TPA)** grafiklerini sonuçlardan sonra, her satırda iki tane olacak şekilde, gerektiği kadar sayfaya ekler. Seçilen pikler için TPA grafiği yoksa (TPA **7. Pik Simetrisi** modülünde çalıştırılmamışsa veya pikler modellenememişse) bir uyarı gösterilir ve rapor bunlar olmadan oluşturulur. Veriler **7. Pik Simetrisi** modülünden alınır. Rapor pik sayısıyla birlikte büyür: sonuç tablosu başlığı tekrarlanarak sonraki sayfalarda devam eder ve uzun bir test karışımı satır kaydırmalı metin olarak yazdırılır.
<br></br>
#### Diğer Metrikler
Sonuç tablosuna, her biri kendi **Spesifikasyonu** ile, pik başına üç metrik daha eklenebilir:

- **S/N**: USP <621> ve Ph. Eur. 2.2.46'nın sinyal/gürültü oranı, $S/N = 2H/h$; $H$ pik yüksekliği, $h$ ise **4. Pik Algılama** modülünün pik tablosundaki gibi tepeden tepeye gürültüdür. Orada bir **Kör Enjeksiyon** verildiyse $h$, farmakopelerin tanımladığı gibi kör numunede gürültü penceresi üzerinde (varsayılan 5 × $W_{0.5h}$) ölçülür; aksi halde numunede, piklerin dışında ölçülür. Raporun sonuç tablosunun altındaki not hangisi olduğunu belirtir.
- **N/m**: metre başına plaka sayısı, $N/L = 1000/HETP$ ($L$ mm cinsinden); **8. Performans Metrikleri** modülündeki Teorik Plakalar'ın **USP** (yarı yükseklik) plaka sayısından ve **Kolon Uzunluğu**'ndan hesaplanır. Bunlar yoksa sütun boş kalır ve bir not nedenini açıklar.
- **RRT**: USP <621> ve Ph. Eur. 2.2.46'nın düzeltilmemiş bağıl alıkonması, $r_G = t_{Ri}/t_{Rst}$; her pikin alıkonma süresinin referans pikin alıkonma süresine bölümü. **8. Performans Metrikleri** modülünde (Alıkonma Faktörü) **Referans Pik (Bağıl Alıkonma)** seçin ve orada **Hesapla**'ya tıklayın; sonuç tablosunun altındaki not referans piki belirtir. Referans pik yoksa bir mesaj gösterilir ve rapor RRT olmadan oluşturulur.
<br></br>
#### Kolona Özgü Metrikler
Onay kutusu, **8. Performans Metrikleri** modülünden kolona özgü ek metriklerin isteğe bağlı olarak dahil edilmesine olanak tanır. Orada bunlardan herhangi biri hesaplandığında kullanılabilir; hesaplanan metrikler rapora alınır.
<br></br>
#### Rapor İçeriği
Bu bölüm, kullanıcının raporda görüntülenecek statik bilgileri seçmesine olanak tanır; kolon seri numarası, mobil faz, belge numarası, kalite kontrol operatörünün adı vb. Kutular boş başlar; içlerindeki gri örnek metin yazdırılmaz. Boş bırakılan bir kutu raporda kısa çizgi olarak gösterilir; boş operatör, sevkiyat fazı ve belge numarası ise sayfa üst ve alt bilgisine yazılmaz. Uzun metinler satır kaydırılarak, üst ve alt bilgide ise daha küçük yazdırılır.
<br></br>
#### Çıktı Ayarları
**Kromatogram En Boy Oranı** (yükseklik/genişlik, 0.1-1, varsayılan 0.4) ve **TPA Grafiği En Boy Oranı** (varsayılan 0.55; **TPA Grafiklerini Ekle** işaretlendiğinde gösterilir) grafiklerin biçimini, **Rapor Yazı Tipi Boyutu** (8-36 pt, varsayılan 10) ise gövde metninin boyutunu belirler. Belge başlığında görüntülenmek üzere özel bir şirket logosu (**.PNG** veya **.JPG** formatında) yüklenebilir. Logo yüklenmezse LCQC logosu gösterilir. Büyük bir resim (örn. bir fotoğraf), rapor dosyası küçük kalsın diye küçültülür; okunamayan bir logo dosyası bir uyarıyla rapordan çıkarılır. Altbilgide sevkiyat fazı ve belge numarası yer alır; birden fazla sayfalı raporlar **Sayfa n / N** olarak numaralandırılır ve her sayfanın altındaki küçük bir not ("LCQC &lt;sürüm&gt; ile oluşturulmuştur") raporu oluşturan LCQC sürümünü belirtir.
<br></br>
#### Rapor Oluşturma
**Dışa Aktarma Dizini** varsayılan olarak ana klasörünüzdür (Windows'ta *Belgeler*). **Gözat** ile başka bir klasör seçilebilir veya yol alana yapıştırılabilir; **Sıfırla** ana klasöre geri döner. Henüz var olmayan bir klasör oluşturulur; klasör yazılabilir olmalıdır. Sürücü harfi olmadan yazılan bir klasör (örn. *Raporlarım*) program klasörüne değil, ana klasöre yerleştirilir; alan ardından tam yolunu gösterir ve rapor oluşturulduktan sonraki mesaj dosyanın nereye kaydedildiğini belirtir. Son olarak **Rapor Oluştur**'a tıklayın.
