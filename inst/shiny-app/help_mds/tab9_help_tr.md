### Raporlama

Bu modül, **kalite güvence sertifikası** olarak kullanılmak üzere HPLC kolonları için özlü .PDF performans raporlarını dışa aktarmak için kullanılır. Rapor doğrudan LCQC'nin yerleşik PDF motoru tarafından oluşturulur; bu nedenle başka bir yazılıma (Quarto veya LaTeX gibi) gerek yoktur. Rapor, uygulamada seçili olan dilde yazılır ve **LC_Col_Report_&lt;tarih ve saat&gt;.pdf** adıyla kaydedilir. Sağlanan seçenekler çoğunlukla açıklayıcıdır ve aşağıda listelenmiştir.

#### Rapor Seçenekleri
Bu modül, kullanıcının rapora hangi pik verilerini dahil edeceğini seçmesine, isim ve konsantrasyon ataması seçenekleriyle birlikte olanak tanır.

**Grafik Seçimi**
: Raporda görüntülenecek kromatogramın kaynağını seçin. **Pik İntegrasyonu** veya **Pik Dekonvolüsyonu** seçildiğinde, veriler sırasıyla **5. Entegrasyon** veya **6. Dekonvolüsyon** modüllerinden alınır (**Pik Dekonvolüsyonu**, dekonvolüsyon çalıştırıldıktan sonra sunulur).

**Pik İndekslerini Girin**
: Rapora dahil edilecek piklerin **indekslerini** gösterir. Pikler, **Detaylı Seçim** düğmesinin açtığı etkileşimli pik seçici penceresinde seçilir; kutunun içine elle yazılamaz. Manuel Pik Filtreleme ile hariç tutulan pikler rapora alınmaz.

**Pik Adlarını Girin**
: Virgülle ayrılmış pik adlarının seçilen piklerin sırasıyla girilmesini kolaylaştırır (**isteğe bağlı**). **Detaylı Seçim**'de de mevcuttur. Sayıları seçilen pik sayısından farklıysa adlar (bir uyarıyla) yok sayılır ve pikler "Pik 1", "Pik 2" vb. olarak etiketlenir.

**Pik Konsantrasyonlarını Girin**
: Virgülle ayrılmış pik konsantrasyonlarının seçilen piklerin sırasıyla girilmesini kolaylaştırır (**isteğe bağlı**). **Detaylı Seçim**'de de mevcuttur. Sayıları seçilen pik sayısından farklıysa (bir uyarıyla) yok sayılırlar.

**Konsantrasyon birimi**
: Konsantrasyon birimi olarak kullanılacak metin dizesini belirtmek için kullanılır (örn. **ppm**).
<br></br>
#### Teorik Plakalar
Kullanıcı bu bölümde rapora hangi teorik plaka metriklerini dahil edeceğini seçebilir ve her biri için bir **Spesifikasyon** girebilir (örn. **>5000**; alan, metrik işaretlendiğinde etkinleşir). 4 farklı yöntemin metrikleri mevcuttur: **Avrupa Farmakopesi (EP)**, **Alan-Yükseklik (AH)**, **5-Sigma (S5)** ve/veya **Üstel Modifiye Gauss (EMG)**; aynı anda en fazla **iki** tanesi dahil edilebilir. Veriler **8. Performans Metrikleri** modülünden alınır.
<br></br>
#### Asimetri Metrikleri
Önceki bölüme benzer şekilde, dahil edilecek asimetri metrikleri spesifikasyonlarıyla birlikte (örn. **0.8-1.2**) burada seçilir: **Asimetri Faktörü (As)** ve/veya **USP Kuyruklama Faktörü (Tf)**. **TPA Grafiklerini Ekle**, seçilen piklerin **Toplam Pik Analizi (TPA)** grafiklerini sonuçlardan sonra, her satırda iki tane olacak şekilde, gerektiği kadar sayfaya ekler. Seçilen pikler için TPA grafiği yoksa (TPA **7. Pik Simetrisi** modülünde çalıştırılmamışsa veya pikler modellenememişse) bir uyarı gösterilir ve rapor bunlar olmadan oluşturulur. Veriler **7. Pik Simetrisi** modülünden alınır. Rapor pik sayısıyla birlikte büyür: sonuç tablosu başlığı tekrarlanarak sonraki sayfalarda devam eder ve uzun bir test karışımı satır kaydırmalı metin olarak yazdırılır.
<br></br>
#### Kolona Özgü Metrikler
Onay kutusu, **8. Performans Metrikleri** modülünden kolona özgü ek metriklerin isteğe bağlı olarak dahil edilmesine olanak tanır (mevcutsa).
<br></br>
#### Rapor İçeriği
Bu bölüm, kullanıcının raporda görüntülenecek statik bilgileri seçmesine olanak tanır; kolon seri numarası, mobil faz, belge numarası, kalite kontrol operatörünün adı vb. Örnek yer tutucular sağlanmıştır.
<br></br>
#### Çıktı Ayarları
**Kromatogram En Boy Oranı** (yükseklik/genişlik, 0.1-1, varsayılan 0.4) ve **TPA Grafiği En Boy Oranı** (varsayılan 0.55; **TPA Grafiklerini Ekle** işaretlendiğinde gösterilir) grafiklerin biçimini, **Rapor Yazı Tipi Boyutu** (8-36 pt, varsayılan 10) ise gövde metninin boyutunu belirler. Belge başlığında görüntülenmek üzere özel bir şirket logosu (**.PNG** veya **.JPG** formatında) yüklenebilir. Logo yüklenmezse LCQC logosu gösterilir. Altbilgide sevkiyat fazı ve belge numarası yer alır; birden fazla sayfalı raporlar **Sayfa n / N** olarak numaralandırılır ve her sayfanın altındaki küçük bir not ("LCQC &lt;sürüm&gt; ile oluşturulmuştur") raporu oluşturan LCQC sürümünü belirtir.
<br></br>
#### Rapor Oluşturma
**Dışa Aktarma Dizini** varsayılan olarak ana klasörünüzdür (Windows'ta *Belgeler*). **Gözat** ile başka bir klasör seçilebilir veya yol alana yapıştırılabilir; **Sıfırla** ana klasöre geri döner. Henüz var olmayan bir klasör oluşturulur; klasör yazılabilir olmalıdır. Son olarak **Rapor Oluştur**'a tıklayın.
