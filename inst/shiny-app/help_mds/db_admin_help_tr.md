### Veritabanı: konumu, paylaşım, yedekler ve denetimler

#### Veritabanı nerede durur
Veritabanı bir klasördeki tek bir dosyadır: **lcqc.sqlite** (varsayılan olarak *Belgeler\LCQC Database*). Yanında,
kaydedilen her analizi, sertifikayı ve içe aktarılan dosyayı değiştirmeden ve parmak izine (SHA-256) göre adlandırarak
saklayan **lcqc-archive** (böylece değiştirilmiş veya bozulmuş bir dosya açılırken fark edilir) ve otomatik anlık
kopyaları içeren **lcqc-backups** bulunur. Üçünü bir arada tutun. Belgeler klasörü OneDrive ile eşitleniyorsa
veritabanı kullanıcı klasörünüze konur: bulut eşitleme klasörleri (OneDrive, Dropbox, Google Drive, iCloud, Box) bir
veritabanının ihtiyaç duyduğu dosya kilitlemeyi bozar; bu yüzden LCQC orada asla veritabanı oluşturmaz ve oradan açılan
bir veritabanı için uyarır.

**Ayarlar > Değiştir...** başka bir veritabanını açar (dosyayı ya da klasörünü; ağ paylaşımında eşlenmiş sürücü harfi
yerine *\\\\server\\share\\LCQC\\lcqc.sqlite* gibi sunucu yolunu kullanın). **Burada yeni veritabanı oluştur...** yeni,
boş bir veritabanı yapar. LCQC sormadan asla veritabanı oluşturmaz: dosya yoksa bunu söyler. **Bağlantıyı kes**
seçeneğiyle LCQC bu bilgisayarda veritabanısız çalışır; veritabanının kendisi değişmez.
Kurulum kartındaki **Demo veritabanını aç...**, LCQC'yi örnek dosyalarla denemek için kendi klasöründe
(*Belgeler\LCQC demo*) sentetik verilerle bir demo veritabanı oluşturur; yardımına bakın.

#### Birkaç bilgisayar arasında paylaşım
Veritabanı klasörünü bir **Windows dosya paylaşımına** (ya da SMB 2 veya 3 konuşan bir NAS'a) koyun ve her
bilgisayarı ona yönlendirin (**Kopyala ve kopyayı kullan...** mevcut bir veritabanını oraya taşır: veritabanı ve
arşivi kopyalanır, ardından her bilgisayar kopyayı kullanır ve eskisi taşındı olarak işaretlenip salt okunur açılır).
Kurallar:
* ofis ağında birkaç bilgisayar; VPN veya geniş alan ağı üzerinden değil;
* asla bulut eşitleme klasörü, NFS veya WebDAV değil; klasörü asla DFS-R veya eşitleme yazılımıyla çoğaltmayın;
* her kullanıcının klasörde **Değiştirme** izni olmalı (SQLite veritabanının yanına bir günlük dosyası yazar);
* klasör yolu 150 karakterin altında kalmalı;
* her bilgisayarda aynı LCQC sürümü;
* Samba NAS için: LCQC paylaşımında *oplocks = no*, *level2 oplocks = no*, *kernel oplocks = no* ve
  *posix locking = yes*; SMB1 kapalı.

LCQC veritabanını açık tutmaz: her işlem onu açar, saniyenin bir kesri kadar çalışır ve kapatır. İki bilgisayar aynı
anda kaydederse biri bekler; 10 saniye ve iki yeniden denemeden sonra *Veritabanı meşgul* der ve hiçbir şey kaybolmaz
(girdileriniz pencerede kalır). Veritabanı sekmesi açıkken listeler her 30 saniyede bir yenilenir.

#### Kilit testi (yalnızca temel bir denetim)
Bir veritabanı açılırken LCQC, geçici bir dosya üzerinde klasörün dosya kilitlemeyi desteklediğini denetler. Başarısızlık,
veritabanının **yalnızca tek bir bilgisayardan** güvenle kullanılabileceği anlamına gelir: *Bu veritabanı yalnızca bu
bilgisayardan kullanılıyor* işaretlenmedikçe salt okunur açılır. Test, kilitlemenin bilgisayarlar **arasında**
çalıştığını kanıtlayamaz (bir bilgisayarın iki bağlantısını Windows kendisi düzenleyebilir). Bu, canlıya geçmeden önce
iki bilgisayarla yapılan bir testle ve değişiklik sayacıyla denetlenir: her bilgisayar veritabanının nereye kadar
geldiğini hatırlar; veritabanını öncekinden **daha eski** bulursa (üzerine eski bir kopya konmuş, bir sunucu anlık
kopyası geri yüklenmiş ya da bozuk kilitleme yüzünden bir kayıt kaybolmuş) kırmızı bir uyarı gösterir ve kaydetmek için
**Yine de devam et** gerekir; bu da kaydedilir. Devam etmeden önce yöneticinize danışın.

#### Sorunlu durumlar
*Çevrimdışı* (klasöre ulaşılamıyor): kaydetme, analizi bu bilgisayarın **giden kutusunda** tutar; veritabanı geri
geldiğinde kaydedilir (*Şimdi kaydet*). *Salt okunur*: yazma izni yok, daha yeni bir LCQC ile yapılmış, yükseltme
gerekiyor, veritabanı başka yere taşınmış veya geri yüklenmiş, aynı yolda başka bir veritabanı var ya da veritabanı
zamanda geri gitmiş. Neden her sayfada gösterilir; arama, görüntüleme ve raporlar çalışmaya devam eder.

#### Yedekler ve kilit süresi
**Günlük anlık kopya**: bir günde veritabanını ilk açan bilgisayar arka planda *lcqc-backups* klasörüne bir anlık kopya
alır (14 günlük kopya ile son 12 ayın her birinin ilk kopyası saklanır). Sakin bir an bekler ve diğer bilgisayarlar
okumaya devam edebilirken dosyayı kopyalar; bu sırada kaydeden bir bilgisayar bekler. Ayarlar, veritabanının ne kadar
süre tutulduğunu (**kilit süresi**) gösterir; 3 saniyenin üzerindeyse sarı gösterilir: o zaman BT'den yedeklemeyi,
hızlı çalıştığı dosya sunucusunda zamanlanmış bir görev olarak çalıştırmasını isteyin:
*Rscript -e "lcqc::lcqc_db_backup(lcqc::lcqc_db_open('D:/QC/LCQC/lcqc.sqlite'))"*.

**İkinci yedek**: anlık kopyalar veritabanının yanında durur, bu yüzden o diskin kaybına karşı korumaz. Başka bir disk
veya sunucuda bir **ikinci yedek klasörü** (gün cinsinden bir aralıkla) belirleyin ya da **Bu klasörü BT yedekliyor**
seçeneğini işaretleyin. Biri belirlenene kadar LCQC her hafta hatırlatır. **Şimdi yedekle** hemen bir anlık kopya alır
(belirlenmişse ikinci klasöre, arşivin bir kopyası ve bir açıklama dosyasıyla birlikte). Biri kaydediyor olabilecekken
*lcqc.sqlite* dosyasını asla Dosya Gezgini ile kopyalamayın: kopya bozuk olabilir. BT'nin klasörü her gece yedeklemesi iyi bir
ikinci katmandır.

#### Geri yükleme
**Geri yükle...** anlık kopyaları listeler. Canlı dosyanın **üzerine asla yazılmaz**: anlık kopya yeni bir veritabanı
dosyası olur.
* *Bu klasöre* (varsayılan; hatalı bir düzenleme veya bozuk bir dosyadan sonra): yeni dosya mevcut arşivi kullanır.
* *Yeni, boş bir klasöre* (disk kaybından sonra): arşiv dosyaları ikinci yedekten kopyalanır.

Eski veritabanı taşındı olarak işaretlenir (veritabanının içinde, bir *MOVED.txt* dosyasıyla ve kimse açık tutmuyorsa
yeniden adlandırılarak): her bilgisayar geri yüklenen kopyaya yönlendirilir ve eskisini hâlâ açık tutan bir bilgisayar
ona kaydedemez. Anlık kopya alındıktan sonra kaydedilen işler geri yüklenen kopyada yoktur. **Başka bir** veritabanının
anlık kopyası, *Yine de geri yükle* onaylanmadıkça reddedilir.

#### Denetimler
**Denetle** bütünlük denetimlerini çalıştırır: *Hızlı* (SQLite hızlı denetimi, geçmişin son 100 kaydı, arşiv
dosyaları, anlık kopyaların yaşı), *Tam* (ayrıca SQLite tam bütünlük denetimi, tüm geçmiş zinciri ve her analiz
kaydının parmak izi) ve *Derin* (ayrıca arşivdeki her analizi yeniden okur ve sonuçlarını saklananlarla karşılaştırır).
Her çalıştırma sonucuyla birlikte kaydedilir. Bozuk bir veritabanı asla otomatik olarak onarılmaz: bir anlık kopyayı geri
yükleyin.

#### Yükseltmeler
Yeni bir LCQC sürümü daha yeni bir veritabanı yapısına ihtiyaç duyabilir. O zaman veritabanı **Veritabanını yükselt**
düğmesiyle salt okunur açılır: önce bir anlık kopya alınır, ardından yükseltme tek adımda (ya hep ya hiç) çalışır.
Sonrasında eski LCQC'li bilgisayarlar veritabanını yalnızca okuyabilir: her bilgisayarda LCQC'yi güncelleyin.

#### Geçmiş neyi kanıtlar, neyi kanıtlamaz
Her değişiklik kimin (Windows oturum adı ve adınız), ne zaman, hangi bilgisayarda ve neden yaptığıyla kaydedilir ve
geçmiş kayıtları **parmak izleriyle zincirlenir**: bir kaydı sonradan değiştirmek veya silmek zinciri kırar ve tam
denetim bunu bulur. Arşiv dosyaları parmak izleriyle adlandırılır, bu yüzden değiştirilmiş bir dosya açılırken bulunur.
**Kanıtlamadığı** ise: veritabanı dosyasına yazabilen herkes başka bir programla kayıt bırakmadan veri değiştirebilir ya da
tüm zinciri yeniden yazabilir. LCQC buna karşı koruma sağlamaz (kullanıcı hesapları ve elektronik imzalar yoktur):
klasöre yazma iznini yalnızca ihtiyacı olanlara verin ve bir ikinci yedek tutun.

#### Sertifikalar (LCQC 1.4.0)
**Sertifikalar** kartı, veritabanının genel sertifika ayarlarını içerir; her değişiklik bir gerekçe ister ve kaydedilir.
* Kolon ve lot sertifikalarının **numara biçimleri**: {YYYY} veya {YY} yer tutucuları (sayaç, firma saat diliminde
  her takvim yılında yeniden başlar) ve {#####} gibi bir sayaç. Kart, biçimin vereceği sonraki numarayı gösterir;
  kullanılmış bir numara verecek biçim kırmızı gösterilir. Kolon ve lot sertifikaları farklı biçimler gerektirir.
  Biçimi değiştirmek mevcut numaraları değiştirmez.
* **Firma saat dilimi**: numaranın yılı ve sertifikalarda yazan tarihler bu dilime göredir.
* **Her zaman ikinci kişi**: onaylayan, talep edenden ve testleri kaydedenden farklı olmalıdır (varsayılan olarak
  kapalı: kendi kendine onay mümkündür ve kaydedilir). **Cihaz kalifikasyonu gerekli**: seçilen cihaz test tarihinde
  kalifiye olmalıdır (varsayılan olarak kapalı).
* **Varsayılan sertifika şablonu**: ne yöntem sürümü ne de ürün hattı bir şablon belirtmediğinde kullanılır.
* **İmza yetkilileri**: sertifika onaylayabilen Windows oturum adları, basılacak ad ve unvanla (her dilde). Eklemek,
  düzenlemek, kullanımdan kaldırmak veya yeniden etkinleştirmek bir gerekçe ister. Ad ve unvan onay sırasında her
  sertifikaya kopyalanır; sonraki bir değişiklik düzenlenmiş sertifikayı değiştirmez.
* **Sertifika numaraları**: gerekçeleriyle iptal edilmiş numaralar. Bekleyen talebi olmadan ayrılmış kalan bir numara
  burada (gerekçeyle) iptal edilebilir: her numara ya bir sertifikada, ya bekleyen bir talepte ya da iptal edilmiştir.

#### Bu bilgisayardaki toplu işler
Toplu iş çalışma klasörü (varsayılan olarak LCQC veri klasöründeki *batches*) ve toplu iş çalışanı sayısı yalnızca bu
bilgisayarda saklanır. Bir toplu iş, kaydedilene kadar dosyalarını ve sonuçlarını orada tutar; yerel bir klasör kullanın.

#### LIMS dışa aktarımı (bu bilgisayar)
**LIMS dışa aktarımı** kartı, *LIMS için dışa aktar...* iletişim kutusunun bu bilgisayardaki varsayılanlarını tutar:
biçim (CSV, JSON veya ANDI kromatogramları), CSV ayırıcısı ve bazı tablolama programlarının gerektirdiği bayt sırası
işareti (BOM). Hiçbir şey otomatik olarak dışa aktarılmaz: Analizler, Toplu işler veya Lotlar sayfasından ya da bir
betikte `lcqc_db_export()` ile dışa aktarın.
