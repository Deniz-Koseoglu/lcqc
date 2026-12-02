// Localisation of the launcher's own user-visible text (dialogs, loading page, menus, info bar, errors).
// C# 5 only (see LCQC-launcher.cs).
//
// Every user-visible string in the launcher is written as a LITERAL argument of Tr.T("...") or Tr.F("... {0} ...", x),
// so all of them can be found with a regex such as  Tr\.[TF]\(\s*"((?:[^"\\]|\\.)*)"
// Log lines stay English on purpose (support reads them), so they never go through Tr.

using System;
using System.Collections.Generic;
using System.Globalization;

namespace LcqcDesktop
{
    internal static class Tr
    {
        static readonly string lang = DetectLanguage();

        // "tr", "ru" or "en". LCQC_LANG (e.g. "tr" or "ru-RU") overrides the Windows display language, which
        // makes it easy to check a translation without switching Windows' language.
        public static string Lang { get { return lang; } }

        // The translation of the EXACT English literal, or the English text itself when there is none.
        public static string T(string english)
        {
            if (english == null) return "";
            Dictionary<string, string> d = lang == "tr" ? Turkish : lang == "ru" ? Russian : null;
            string s;
            if (d != null && d.TryGetValue(english, out s) && !string.IsNullOrEmpty(s)) return s;
            return english;
        }

        // string.Format(T(englishFormat), args). A translation with broken {n} placeholders must not crash the
        // launcher, so it falls back to the English format.
        public static string F(string englishFormat, params object[] args)
        {
            try { return string.Format(T(englishFormat), args); }
            catch (FormatException) { return string.Format(englishFormat, args); }
        }

        static string DetectLanguage()
        {
            string l = null;
            try { l = Environment.GetEnvironmentVariable("LCQC_LANG"); } catch { }
            if (string.IsNullOrEmpty(l) || l.Trim().Length == 0)
            {
                try { l = CultureInfo.CurrentUICulture.TwoLetterISOLanguageName; } catch { l = "en"; }
            }
            l = l.Trim().ToLowerInvariant();
            if (l.Length > 2) l = l.Substring(0, 2);   // "tr-TR" -> "tr"
            return l == "tr" || l == "ru" ? l : "en";
        }

        // ---------------------------------------------------------------------------------------------------
        // TRANSLATOR: key every entry by the exact English literal as it is written in the Tr.T / Tr.F call in the
        // launcher sources (*.cs in this folder) - copy it character for character, including escapes such as \n,
        // … (ellipsis) and → (arrow), and {0}-style placeholders, which the translation must keep.
        // Missing entries simply show the English text. Example:
        //     { "Show log file", "Günlük dosyasını göster" },
        // A key must appear only ONCE per table: a duplicate makes the static initialiser throw, and then the
        // launcher cannot start at all.
        // This file is UTF-8 WITH BOM; keep the BOM (the in-box csc reads BOM-less files in the ANSI code page
        // unless /codepage:65001 is given). Turkish and Russian characters can be typed directly.
        //
        // Conventions used below:
        //  * Terminology follows Windows in each language, so the launcher reads like the rest of the system:
        //    TR güncelleştirme / denetle / günlük dosyası / Tümünü Ayıkla / Tamam; RU журнал / наличие обновлений /
        //    «Извлечь все…» / ОК (Cyrillic letters, as on Windows' own buttons).
        //  * Formal register: Turkish "siz" (-in, -ın imperatives, "Lütfen"), Russian "вы" (without «пожалуйста»,
        //    which Russian UI text normally omits).
        //  * The self-test is named as in the installer's shortcut (LCQC.iss: SelfTestTR / SelfTestRU).
        //  * Turkish suffixes go on "LCQC" with an apostrophe (LCQC'yi, LCQC'nin, LCQC'den) but
        //    never on a {n} placeholder, whose last sound is unknown. Russian avoids gendered verbs after
        //    "LCQC" where it can ("Не удалось запустить LCQC").
        //  * "LCQC {0}" is the same in every language; it is listed anyway so that a completeness check over
        //    all Tr literals finds every key in both tables.
        // ---------------------------------------------------------------------------------------------------

        static readonly Dictionary<string, string> Turkish = new Dictionary<string, string>(StringComparer.Ordinal)
        {
            // start-up / crash messages
            { "LCQC could not start:\n\n{0}\n\nLog file:\n{1}", "LCQC başlatılamadı:\n\n{0}\n\nGünlük dosyası:\n{1}" },
            { "LCQC did not start (the R engine stopped unexpectedly).", "LCQC başlatılamadı (R motoru beklenmedik şekilde durdu)." },
            { "LCQC did not start in time.", "LCQC belirlenen süre içinde başlatılamadı." },
            { "Last lines of the log:\n\n{0}\n\nFull log:\n{1}", "Günlüğün son satırları:\n\n{0}\n\nGünlüğün tamamı:\n{1}" },
            { "The LCQC engine stopped unexpectedly (exit code {0}). Unsaved work in the app window is lost. Please start LCQC again.",
              "LCQC hesaplama motoru beklenmedik şekilde durdu (çıkış kodu {0}). Uygulama penceresindeki kaydedilmemiş çalışmalar kayboldu. Lütfen LCQC'yi yeniden başlatın." },
            { "The LCQC calculation engine has stopped. Please start LCQC again.",
              "LCQC hesaplama motoru durdu. Lütfen LCQC'yi yeniden başlatın." },
            { "(log unavailable)", "(günlük kullanılamıyor)" },

            // problems while the app runs (non-modal dialog with Reload / Show log file / Quit)
            { "The LCQC window stopped working. Reload it to continue; your inputs on this page may need to be entered again.",
              "LCQC penceresi çalışmayı durdurdu. Devam etmek için pencereyi yeniden yükleyin; bu sayfadaki verileri yeniden girmeniz gerekebilir." },
            { "LCQC ran into an error and the page lost its connection to the calculation engine. Your inputs on this page may need to be entered again.",
              "LCQC bir hatayla karşılaştı ve sayfanın hesaplama motoruyla bağlantısı kesildi. Bu sayfadaki verileri yeniden girmeniz gerekebilir." },
            { "Details: {0}", "Ayrıntılar: {0}" },
            { "Reload", "Yeniden yükle" },
            { "Show log file", "Günlük dosyasını göster" },
            { "Quit", "Çık" },

            // downloads (Save As dialog: file-type filter, as in Windows' own dialogs)
            { "All files", "Tüm Dosyalar" },

            // window menu / tray menu / About
            { "LCQC (running)", "LCQC (çalışıyor)" },
            { "Open LCQC", "LCQC'yi aç" },
            { "Check for updates\u2026", "Güncelleştirmeleri denetle\u2026" },
            { "Check for updates automatically", "Güncelleştirmeleri otomatik olarak denetle" },
            { "About LCQC", "LCQC hakkında" },
            { "Quit LCQC", "LCQC'den çık" },
            { "not in use (the app opens in your web browser)", "kullanılmıyor (uygulama web tarayıcınızda açılır)" },
            { "LCQC {0}", "LCQC {0}" },
            { "Build: {0}\nProgram folder: {1}\nData folder: {2}\nWebView2 runtime: {3}",
              "Derleme: {0}\nProgram klasörü: {1}\nVeri klasörü: {2}\nWebView2 çalışma zamanı: {3}" },
            { "OK", "Tamam" },

            // update check
            { "This version of LCQC cannot check for updates.", "LCQC'nin bu sürümü güncelleştirmeleri denetleyemez." },
            { "LCQC {0} is available. You are using version {1}.", "LCQC {0} sürümü kullanıma sunuldu. Kullandığınız sürüm: {1}." },
            { "Download", "İndir" },
            { "Not now", "Şimdi değil" },
            { "You are using the latest version of LCQC ({0}).", "LCQC'nin en son sürümünü ({0}) kullanıyorsunuz." },
            { "LCQC could not check for updates. Please check the internet connection and try again later.",
              "LCQC güncelleştirmeleri denetleyemedi. Lütfen internet bağlantınızı kontrol edip daha sonra yeniden deneyin." },
            { "LCQC {0} is available.", "LCQC {0} sürümü kullanıma sunuldu." },
            { "Click here to open the download page.", "İndirme sayfasını açmak için buraya tıklayın." },

            // launching (loading page, splash, second launch, install-location checks)
            { "Starting LCQC\u2026", "LCQC başlatılıyor\u2026" },
            { "Starting LCQC\u2026 (loading the calculation engines)", "LCQC başlatılıyor\u2026 (hesaplama motorları yükleniyor)" },
            { "Still starting\u2026 The first start after installation can take a few minutes.",
              "Hâlâ başlatılıyor\u2026 Kurulumdan sonraki ilk başlatma birkaç dakika sürebilir." },
            { "LCQC is closing. Please try again in a few seconds.", "LCQC kapatılıyor. Lütfen birkaç saniye sonra yeniden deneyin." },
            { "LCQC is running from inside the zip file. Please extract it first (right-click the zip file \u2192 Extract All\u2026), then open LCQC.exe in the extracted folder.",
              "LCQC, zip dosyasının içinden çalıştırılıyor. Lütfen önce dosyaları ayıklayın (zip dosyasına sağ tıklayın \u2192 Tümünü Ayıkla\u2026), ardından ayıklanan klasördeki LCQC.exe dosyasını açın." },
            { "The folder path is too long for LCQC. Move the LCQC folder to a shorter location, for example C:\\LCQC.",
              "Klasör yolu LCQC için çok uzun. LCQC klasörünü daha kısa bir konuma (örneğin C:\\LCQC) taşıyın." },
            { "Some of LCQC's files are missing, so the installation looks incomplete. Please install LCQC again (or extract the zip file again).",
              "LCQC'nin bazı dosyaları eksik; kurulum tamamlanmamış görünüyor. Lütfen LCQC'yi yeniden yükleyin (veya zip dosyasını yeniden ayıklayın)." },
            { "LCQC is running, but no web browser could be opened.\nOpen this address in your browser:\n\n{0}",
              "LCQC çalışıyor, ancak web tarayıcısı açılamadı.\nBu adresi tarayıcınızda açın:\n\n{0}" },

            // self-test
            { "An LCQC self-test is already running.", "Bir LCQC sistem testi zaten çalışıyor." },
            { "LCQC self-test", "LCQC sistem testi" },
            { "The self-test could not run:\n\n{0}", "Sistem testi çalıştırılamadı:\n\n{0}" },
            { "Running the self-test\u2026 (this can take a minute or two)", "Sistem testi çalışıyor\u2026 (bu işlem bir iki dakika sürebilir)" },
            { "All checks passed.", "Tüm kontroller başarılı." },
            { "Some checks FAILED.", "Bazı kontroller BAŞARISIZ oldu." },
            { "Log file:\n{0}", "Günlük dosyası:\n{0}" },
        };

        static readonly Dictionary<string, string> Russian = new Dictionary<string, string>(StringComparer.Ordinal)
        {
            // start-up / crash messages
            { "LCQC could not start:\n\n{0}\n\nLog file:\n{1}", "Не удалось запустить LCQC:\n\n{0}\n\nФайл журнала:\n{1}" },
            { "LCQC did not start (the R engine stopped unexpectedly).", "Не удалось запустить LCQC (процесс R неожиданно завершился)." },
            { "LCQC did not start in time.", "Истекло время ожидания запуска LCQC." },
            { "Last lines of the log:\n\n{0}\n\nFull log:\n{1}", "Последние строки журнала:\n\n{0}\n\nПолный журнал:\n{1}" },
            { "The LCQC engine stopped unexpectedly (exit code {0}). Unsaved work in the app window is lost. Please start LCQC again.",
              "Вычислительное ядро LCQC неожиданно остановилось (код завершения {0}). Несохранённые данные в окне приложения потеряны. Запустите LCQC заново." },
            { "The LCQC calculation engine has stopped. Please start LCQC again.",
              "Вычислительное ядро LCQC остановлено. Запустите LCQC заново." },
            { "(log unavailable)", "(журнал недоступен)" },

            // problems while the app runs (non-modal dialog with Reload / Show log file / Quit)
            { "The LCQC window stopped working. Reload it to continue; your inputs on this page may need to be entered again.",
              "Окно LCQC перестало работать. Чтобы продолжить, перезагрузите его; возможно, данные на этой странице придётся ввести заново." },
            { "LCQC ran into an error and the page lost its connection to the calculation engine. Your inputs on this page may need to be entered again.",
              "В LCQC произошла ошибка, и страница потеряла связь с вычислительным ядром. Возможно, данные на этой странице придётся ввести заново." },
            { "Details: {0}", "Подробности: {0}" },
            { "Reload", "Перезагрузить" },
            { "Show log file", "Показать файл журнала" },
            { "Quit", "Выйти" },

            // downloads (Save As dialog: file-type filter, as in Windows' own dialogs)
            { "All files", "Все файлы" },

            // window menu / tray menu / About
            { "LCQC (running)", "LCQC (работает)" },
            { "Open LCQC", "Открыть LCQC" },
            { "Check for updates\u2026", "Проверить наличие обновлений\u2026" },
            { "Check for updates automatically", "Автоматически проверять наличие обновлений" },
            { "About LCQC", "О программе LCQC" },
            { "Quit LCQC", "Выйти из LCQC" },
            { "not in use (the app opens in your web browser)", "не используется (приложение открывается в веб-браузере)" },
            { "LCQC {0}", "LCQC {0}" },
            { "Build: {0}\nProgram folder: {1}\nData folder: {2}\nWebView2 runtime: {3}",
              "Сборка: {0}\nПапка программы: {1}\nПапка данных: {2}\nСреда выполнения WebView2: {3}" },
            { "OK", "ОК" },

            // update check
            { "This version of LCQC cannot check for updates.", "Эта версия LCQC не поддерживает проверку обновлений." },
            { "LCQC {0} is available. You are using version {1}.", "Доступна версия LCQC {0}. У вас установлена версия {1}." },
            { "Download", "Скачать" },
            { "Not now", "Не сейчас" },
            { "You are using the latest version of LCQC ({0}).", "У вас установлена последняя версия LCQC ({0})." },
            { "LCQC could not check for updates. Please check the internet connection and try again later.",
              "Не удалось проверить наличие обновлений LCQC. Проверьте подключение к Интернету и повторите попытку позже." },
            { "LCQC {0} is available.", "Доступна версия LCQC {0}." },
            { "Click here to open the download page.", "Щёлкните здесь, чтобы открыть страницу загрузки." },

            // launching (loading page, splash, second launch, install-location checks)
            { "Starting LCQC\u2026", "Запуск LCQC\u2026" },
            { "Starting LCQC\u2026 (loading the calculation engines)", "Запуск LCQC\u2026 (загрузка вычислительных модулей)" },
            { "Still starting\u2026 The first start after installation can take a few minutes.",
              "Запуск продолжается\u2026 Первый запуск после установки может занять несколько минут." },
            { "LCQC is closing. Please try again in a few seconds.", "LCQC завершает работу. Повторите попытку через несколько секунд." },
            { "LCQC is running from inside the zip file. Please extract it first (right-click the zip file \u2192 Extract All\u2026), then open LCQC.exe in the extracted folder.",
              "LCQC запущен прямо из ZIP-архива. Сначала извлеките файлы (щёлкните архив правой кнопкой мыши \u2192 «Извлечь все\u2026»), затем откройте LCQC.exe в папке с извлечёнными файлами." },
            { "The folder path is too long for LCQC. Move the LCQC folder to a shorter location, for example C:\\LCQC.",
              "Путь к папке слишком длинный для LCQC. Переместите папку LCQC в место с более коротким путём, например C:\\LCQC." },
            { "Some of LCQC's files are missing, so the installation looks incomplete. Please install LCQC again (or extract the zip file again).",
              "Некоторые файлы LCQC отсутствуют \u2014 похоже, установка не завершена. Установите LCQC заново (или повторно извлеките файлы из ZIP-архива)." },
            { "LCQC is running, but no web browser could be opened.\nOpen this address in your browser:\n\n{0}",
              "LCQC работает, но не удалось открыть веб-браузер.\nОткройте этот адрес в браузере:\n\n{0}" },

            // self-test
            { "An LCQC self-test is already running.", "Самодиагностика LCQC уже выполняется." },
            { "LCQC self-test", "LCQC \u2014 самодиагностика" },
            { "The self-test could not run:\n\n{0}", "Не удалось выполнить самодиагностику:\n\n{0}" },
            { "Running the self-test\u2026 (this can take a minute or two)", "Выполняется самодиагностика\u2026 (это может занять одну-две минуты)" },
            { "All checks passed.", "Все проверки пройдены успешно." },
            { "Some checks FAILED.", "Некоторые проверки НЕ ПРОЙДЕНЫ." },
            { "Log file:\n{0}", "Файл журнала:\n{0}" },
        };
    }
}
