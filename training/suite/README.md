# Stallion paneli

Öğrenme oyunları, hatalardan eğitim, güç testi ve ağ düzenleme için yerel web sayfası. Depo kökünde:

```sh
training/.venv/bin/python training/suite/server.py
```

Adres <http://127.0.0.1:8765>. Seçenekler: `--port`, `--data-dir` (varsayılan `suite/data`), `--teacher` (varsayılan
`training/stockfish`). Kurulum [eğitim README'sinde](../README.md).

## Bölümler

- **Oyun:** öğrenme oyunlarını ve güç testlerini canlı izler; hamlelerde gezinir, değerlendirme ve hız grafiklerini,
  öğretmenin her hamle hakkındaki sonucunu ve PGN'i gösterir. **Oyun başlat** iki türü de başlatır.
- **Eğitim:** kayıp grafiği, aday ağ, güç testi sonucu ve doğrulanmış hatalar. Hatalar tek tek eğitime alınıp çıkarılır.
  **PGN aç** başka oyunları aynı denetimden geçirir. **Ana ağ yap** adayı motorun ağı yapar.
- **Ağ:** 4096 kanalın haritası, seçili kanalın girişleri ve çıkışları, bir konumdaki katkısı, düzenleme ve ölçümler.

Aynı anda tek iş çalışır; **Durdur** onu bitirir, o ana kadarki kayıtlar kalır. **Sil** bir çalışmayı ondan türeyenlerle
siler, **Sonuçsuzları temizle** sonucu olmayanları. Başka çalışmanın kullanmadığı ağ kopyaları ve motorlar da silinir.

## Öğrenme oyunları

Seçilen ağ `training/openings.epd` açılışlarından kendisiyle oynar; oyun içinde rastgele hamle yoktur. Öğretmen her
hamleyi denetler: kendi seçtiği hamle farklıysa iki hamleden sonraki konumları boş hash tablosu ve eşit düğümle arar.
Beklenen puan farkı önce kısa, sonra uzun aramada en az **En küçük puan kaybı** kadarsa hamle doğrulanmış hatadır.
Motor aynı konumu daha çok düğümle de arar; doğru hamleyi böyle buluyorsa hata "Bütçeye duyarlı" diye işaretlenir.

## Eğitim

- En az iki açılış ailesinden kullanılabilir hata gerekir. Motorun ağa sormadığı, şah altındaki konumlar kullanılmaz.
- Her hatanın iki devamı öğretmenin WDL'siyle, aynı oyunların diğer konumları başlangıç ağının kendi
  değerlendirmesiyle etiketlenir. İkinciler ağın geri kalanını yerinde tutar.
- Bir açılış ailesi ve bir konumun renk aynası ya eğitimdedir ya doğrulamada. Başlangıç ağı da en iyi ağ seçimine
  katılır; ondan iyisi çıkmazsa aday oluşmaz.

## Güç testi

Aday, türediği ağa karşı oynar. İki motor aynı kaynaktan derlenir; her açılış iki renkle oynanır ve adayın öğrendiği veya
daha önce sınandığı açılışlar kullanılmaz. Oyunları ve kuralları `cutechess-cli` yürütür; motor veya süre hatası olan
test geçersizdir. Sonuçta Elo farkı, açılış çiftlerinden bootstrap ile %95 aralığı (bütün çiftler eşitse Hoeffding
sınırı) ve EAS V6.0 puanı bulunur. **SPRT ile erken bitir** 0 ile 15 Elo arasında karar verir.

**Ana ağ yap** ağı ve onu içeren motoru birlikte değiştirir; eski ikisi `training/runs/backups` içinde kalır. Panel bunu
kendiliğinden yapmaz ve testin sonucunu şart koşmaz; iki SPRT isteyen yol `stallion.py match --promote`.

## Ağ düzenleme

Bütün ağırlıklar motorun kullandığı tamsayılardır. Düzenlemeler taslakta birikir, **Geri al** sonuncuyu kaldırır,
**Aday olarak kaydet** yeni bir aday yazar; kaynak ağ değişmez. Motorun aritmetiğine sığmayan değer kırpılmaz,
reddedilir.

| İşlem | Etkisi | Değerlendirme |
| --- | --- | --- |
| Sıfırla | kanalın giriş, bias ve çıkışlarını siler | değişir |
| Kopyala | kaynağı hedefin üzerine yazar | değişir |
| Yer değiştir | iki kanalı takas eder | aynı kalır |
| Böl | çıkışların yarısını çıkışı olmayan bir kanala verir | aynı kalır |
| Aynı kanalları birleştir | girişleri aynı iki kanalın çıkışlarını toplar | aynı kalır |
| Zayıf kanalları karıştır | az çıkışlı kanallara güçlü kanalların girişlerini karıştırır | değişir |
| ±4, ×1,2, ×0,8, sıfır | bir şah grubu ve taşın 64 giriş ağırlığı | değişir |

Derin başlık yalnızca ilk 256 kanalı okur. Haritadaki yer, kanalın dosyadaki sırasıdır; komşuluk anlam taşımaz.

## Ölçümler

- **Ölç:** kanalların öğrenme oyunlarında ve açılışlarda ne sıklıkla etkin ve doygun olduğu, kanal kapatılınca
  değerlendirmenin kaç CP değiştiği. Üç özellik için (şah çevresi, merkez, geçer piyon) aynı taşın yalnızca o özelliği
  değiştiren iki hamlesi karşılaştırılır. İlişki ailelerin yarısında bulunur, öbür yarısında işaret testi ve Holm
  düzeltmesiyle (0,05) doğrulanır. Bu bir ilişkidir, kanalın tek görevi olduğunu göstermez.
- **Kanalın hamleye etkisini ölç:** motor konumu kanal açık ve kapalı arar, iki hamleyi öğretmen değerlendirir.
- **Hataları ayrıştır** ve **Konumun aşamalarını ölç:** iki hamleyi statik değerlendirme, sakinleştirme araması
  (`evaltrace`), kısa ve derin arama ve öğretmenle karşılaştırır; motorun yanıldığı ilk aşamayı gösterir. Varsayılan
  düğümler 4000, 32.000 (derin arama ve `evaltrace`), 128.000 (öğretmen) ve 1.024.000 (ağ değişikliğine aday konumlar).
  Daha çok düğümle bulunan sonuç hatanın eğitimdeki etiketi olur.

Bu sonuçların hiçbiri Elo kanıtı değildir; Elo'yu yalnızca güç testi ölçer.

## Dosyalar

| Dosya | İçerik |
| --- | --- |
| `server.py` | HTTP sunucusu ve komut satırı |
| `application.py` | iş türleri, ayarları ve denetimi, sayfaların verisi |
| `workspace.py`, `store.py` | veri klasörü, çalışan iş; SQLite veritabanı |
| `jobs.py`, `match_live.py` | oyun, eğitim, güç testi, ana ağ; süren maçın hamleleri |
| `network.py`, `behavior.py`, `stages.py` | ağ düzenleyici, kanal ölçümleri, aşama analizi |
| `web/` | sayfa: `app.js`, `panel.js`, `dom.js` ortak; `games.js`, `training.js`, `network.js`, `brain.js`, `stages.js` bölümler |

`data/` içinde `suite.sqlite3` (çalışmalar, oyunlar, hamleler), `models/` (ağ kopyaları), `builds/` (motorlar) ve
`runs/<kimlik>/` (PGN, veri seti, aday, günlük) bulunur; panel açıkken elle değiştirilmemelidir.

Sunucu yalnızca `127.0.0.1` üzerinde dinler. Yazan istekler sayfanın aldığı belirteci ve aynı kökeni ister; hiçbir veri
dışarı gönderilmez.
