### Sertifika şablonları

Bir sertifika şablonu, kolon test sertifikalarınızın görünümünü belirler: hangi bölümleri hangi sırayla, hangi
ifadelerle, firma bilgilerinizle ve logonuzla gösterdiklerini. Her şablonun **sürümleri** vardır: *taslak* düzenlenebilir;
*onaylanmış* sürüm dondurulmuştur ve sertifikalar ondan düzenlenir; yeni bir sürümü onaylamak, daha önce onaylanan
sürümü *kullanımdan kaldırır*. Düzenlenmiş sertifikalar, düzenlendikleri yerleşimi korur.

#### Liste
* **Yeni şablon...** yalnızca zorunlu bloklarla (*Boş*) veya LCQC ile gelen başlangıç yerleşimlerinden biriyle başlar
  (*Kompakt*, tek sayfa; *Ayrıntılı*, beyanlar sayfasıyla; *Yan yana iki dil*). Bunlar yalnızca yer tutucular içerir:
  onaylamadan önce firma adını, adresini ve iletişim bilgilerini değiştirin ve logonuzu ekleyin.
* **İçe aktar...**, bu veya başka bir bilgisayarda *Dışa aktar* ile oluşturulmuş bir *.lcqctemplate* dosyasını logosu ve
  görüntüleriyle birlikte yeni bir taslak olarak okur.
* İlk kullanımda LCQC, **LCQC default** taslağını oluşturur ve varsayılan şablon yapar. Bir şablon onaylanana kadar bir
  uyarı bandı bunu hatırlatır: onaylanmış şablon olmadan sertifika düzenlenemez.

#### Yerleşim düzenleyicisi
* **Bloklar** (solda): bir sertifikanın içerebileceği bölümler. Birini yerleşime sürükleyin veya *Ekle*'ye tıklayın
  (seçili bloğun arkasına eklenir). Yalnızca bir kez yer alabilen bloklar, zaten varsa gri görünür.
* **Yerleşim** (ortada): yukarıdan aşağıya kartlar halinde bloklar. Bir kartı taşımak için sürükleyin veya seçip
  **Alt+Yukarı / Alt+Aşağı** (ya da ok düğmelerini) kullanın. *Yarım genişlik*, art arda iki bloğun aynı satırı
  paylaşmasını sağlar. Ayarlarını listenin altında görmek için bir karta tıklayın: alanlar ve sütunlar (işaretleyin ve
  sıralamak için sürükleyin), her dilde başlıklar ve metinler (çeviri yoksa İngilizce metin kullanılır), boyutlar, pik
  etiketleri, sütun başlıkları, beyanlar, *Alan* bloğunun kaynağı (ürün, ürün hattı, kolon, parti, yöntem, cihaz veya
  test karışımının kayıtlı herhangi bir özniteliği), *Görüntü* bloğunun resmi (PNG veya JPEG; SVG ve PDF reddedilir).
* **Önizleme** (sağda): sayfa tam olarak yazdırılacağı gibi; her değişiklikten yarım saniye sonra yeniden çizilir ve
  *ÖNİZLEME - SERTİFİKA DEĞİLDİR* olarak işaretlenir. Dili, sayfayı ve örneği seçin: bu şablonu kullanan en yeni uygun
  kolon, herhangi bir uygun kolon veya sentetik örnek. Sayfadaki bir bloğa tıklamak kartını seçer. *PDF'yi aç* tüm
  sayfaları indirir.
* **Geri al / Yinele** (Ctrl+Z / Ctrl+Y) son 50 değişiklik arasında ileri geri gider. **Taslağı kaydet** taslağı
  saklar; bu arada başka bir bilgisayarda değiştirilmişse size bildirilir ve değişikliğiniz kaydedilmez.
* Kaydedilmemiş değişikliklerle düzenleyiciden çıkarken önce onay istenir.

#### Şablon ayarları
Her dilde firma adı ve adresi (başlangıç için *EN'yi RU ve TR'ye kopyala*), telefon, web sitesi, e-posta, logo, renkler,
yazı boyutu, kenar boşlukları, alt bilgi içeriği ve form numarası, izin verilen diller ve varsayılan dil, sorgulama URL'si
({serial}, {part_number}, {lot}, {number}, {revision}, {verify}, {uid} yer tutucularıyla; *Seri numarasıyla dene*
doldurulmuş URL'yi gösterir ve QR kodu için fazla uzunsa uyarır), pik tablosunun ondalık basamakları, sapmalar
(sapmanın referansı veya hiçbir şey) ve iadeden sonra yeniden test hakkında ne yazdırılacağı ve sertifikanın sabit ifadeleri (herhangi bir standart ifade bu şablon için
değiştirilebilir).

#### Sorunlar ve onay
*Sorunlar* sekmesi yerleşimdeki eksikleri listeler (zorunlu bir blok eksik, bilinmeyen bir alan, İngilizcesi olmayan
bir metin, hatalı bir URL...). Hatalar önizlemeyi ve onayı engeller; uyarılar engellemez. **Onayla...** kaydedilmiş
taslağı onaylar (isteğe bağlı bir gerekçeyle); hâlâ yer tutucu firma bilgileri içeren bir şablon ek bir onay ister.
**Kullanımdan kaldır...** (gerekçeyle) bir sürümün kullanılmasını durdurur. **Yeni sürüm**, onaylanmış veya kullanımdan
kaldırılmış bir sürümün düzenlenebilir bir kopyasını oluşturur. **Dışa aktar**, gösterilen sürümü paylaşmak için bir
*.lcqctemplate* dosyasına yazar.
