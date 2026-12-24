# Stallion eğitim araçları

Motorun ağını eğiten, ölçen ve ana ağ yapan komutlar. Aynı işleri izleyerek yapmak için [yerel panel](suite/README.md) var.

## Kurulum

Python 3.11 veya yenisi ve C++23 derleyicisi (clang++ veya g++) gerekir; macOS ve Linux desteklenir. Depo kökünde:

```sh
python3 -m venv training/.venv
training/.venv/bin/pip install -r training/requirements.txt
make -C engine
```

`libstallion_sbin.so` ve `libbinpack_loader.so` ilk kullanımda ve kaynakları değiştiğinde kendiliğinden derlenir; konum
paketlemeyi, girdi numaralarını ve ağ sabitlerini motorun başlık dosyalarından alırlar.

Bu klasördeki hazır programlar: `cutechess-cli` 1.5.1 (maçlar), `stockfish` 19 (öğretmen ve rakip),
`assets/pgn-extract` 26-06 ve Stefan Pohl'un desen dosyaları (PGN raporları). `patricia` satranç motorudur; araçlar onu
çalıştırmaz. `third_party/binpack` Stockfish'in `.binpack` okuyucusudur (MIT).

## Komutlar

`training/.venv/bin/python training/stallion.py <komut> -h` seçenekleri gösterir. Her komut bittiğinde tek satır yazar;
ayrıntı için `--verbose`. Hata olursa çıktı yayımlanmaz, çıkış kodu 2 olur; 1, testin geçilmediğini bildirir.

| Komut | İşi |
| --- | --- |
| `extract` | arşivden veri seti: `base` faz kotalı, `aggressive` feda ve keskin konumlu |
| `prepare` | yalnızca feda bulmacalarından `aggressive` veri seti |
| `mine` | ağın etiketten en çok saptığı konumlar |
| `datagen` | motorun kendisiyle oyunları (`stallion_eas_* selfplay`), konum ve oyun sonucu |
| `label` | öğretmen motorla yeniden etiketleme; `--replay-ratio` ile taban ağın etiketlediği koruma konumları |
| `mistakes` | self-play'de puan kaybettiren, öğretmenin iki aramada doğruladığı hamleler |
| `train` | eğitim; en iyi ağ `.nnue`, sürdürülebilir durum `.pt` |
| `match` | aday ve taban ağ arasında cutechess maçı, SPRT, EAS raporu, `--promote` |
| `evolve` | self-play, etiketleme, eğitim ve iki testi durmadan tekrarlar; Elo ve EAS kazananı ana ağ yapar |
| `gauntlet` | sabit Elo'lu Stockfish'e karşı kısa sınama |
| `eas`, `sacrifices`, `iwins` | PGN'den EAS V6.0 raporu, feda içeren ve ilginç galibiyetler |
| `pipeline` | adımların sırayla çalıştırılması |

Yardımcı programlar:

| Program | İşi |
| --- | --- |
| `upgrade_deep_v2.py` | `STLNN16` ağına derin başlık ekler (`convert`, `train`), verisini hazırlar (`mix-datasets`, `clean-recal`), motorla eşitliği sınar (`verify-parity`) |
| `train_binpack_v2.py` | bütün ağı Stockfish `.binpack` verisiyle, istenirse bir SBIN setiyle birlikte eğitir |
| `convert_brilliant.py` | oyun sonucuyla etiketlenmiş PGN konumları → SBIN |
| `patricia_import.py` | `FEN \| cp \| sonuç` satırları → SBIN |
| `sbin_tool.py convert` | `fen` ve `wdl` sütunlu Parquet → SBIN |

## Bir eğitim turu

```sh
cd training; py=.venv/bin/python
head -2000 openings.epd > runs/a.epd; tail -2000 openings.epd > runs/b.epd

$py stallion.py datagen --games 4000 --nodes 1000 --random-chance 0 --concurrency 8
$py stallion.py label --dataset data/selfplay.sbin --engine stockfish --nodes 20000 \
    --label-calibration teacher_wdl --limit 40000 --replay-ratio 2 --output data/teacher.sbin
$py stallion.py train --dataset data/teacher.sbin --resume ../engine/nets/stallion.nnue \
    --epochs 4 --batch-size 2048 --lr 2e-5 --head-lr 3e-4 --no-swa --output runs/next/candidate.nnue
$py stallion.py match --candidate runs/next/candidate.nnue --sprt --games 4000 --tc 2+0.02 \
    --book runs/a.epd --pgnout runs/next/test-a.pgn
$py stallion.py match --candidate runs/next/candidate.nnue --sprt --games 4000 --tc 2+0.02 \
    --book runs/b.epd --pgnout runs/next/test-b.pgn --promote --confirmation runs/next/test-a.json
```

- Başlangıç ağı da en iyi ağ seçimine katılır; eğitim onu geçemezse çıktı başlangıç ağının kendisidir ve `match` durur.
- Koruma konumlarını her turda o anki ana ağ yeniden etiketlemelidir; eskiler adayı eski ağa çeker.
- `mistakes` hatalı hamleden ve daha iyisinden sonraki konumları yazar; rastgele hamleleri ve taktik konumları atlar. Koruma konumlarını `upgrade_deep_v2.py mix-datasets --selfplay
  hatalar.sbin --live teacher.sbin --live-teacher 0` ekler. Büyük tahmin farkı (`mine`) tek başına kötü hamle kanıtı değildir.
- Bir ağın renkleri değiştirilmiş konumdaki değerlendirmesi aynıdır, renk ikizleri yeni bilgi taşımaz; tek kopyaları
  alınır. `--augment-mirror` başka bir şeydir: rok hakkı olmayan konumun a–h aynası.
- Çok kısa sürede ve çok sayıda eşzamanlı oyunda motorlar süre aşabilir; tek bir süre veya motor hatası maçı geçersiz kılar.

**Ana ağ olma şartı:** aynı aday, aynı taban ve aynı motorlarla, açılışları örtüşmeyen iki SPRT'nin geçilmesi (`elo0=0,
elo1=15, alpha=0,01, beta=0,05`). `--promote` ağı ve sınanan motoru birlikte kurar, eskilerini `runs/backups` içinde
saklar. EAS bilgi olarak yazılır, kararı etkilemez.

## Linux'ta sürekli çalıştırma

`make -C training package` depoda olmayanlarla birlikte `runs/stallion-linux.tar.gz` paketini yazar. Paket açıldıktan sonra
x86-64 Debian veya Ubuntu'da root olarak:

```sh
bash Stallion_EAS/training/linux_setup.sh && cd Stallion_EAS/training
.venv/bin/python stallion.py evolve --book openings-all.epd --hours 8 --export ~/sonuc
```

- Açılışların yaklaşık %20'si self-play'e, %40'ar payı iki teste ayrılır; bir açılışın yeri hiç değişmez. Maçlar hamle başına sabit düğümle oynanır; motorlar
  birbirini yavaşlatsa da sonuç değişmez.
- Her tur, self-play'den seçilen konumların ve motorun doğrulanmış hatalarının öğretmen etiketlerini `--export` içindeki
  `teacher.sbin` havuzuna ekler; elenen turların etiketleri de kalır. Eğitim bütün havuzu ve o turun koruma konumlarını
  kullanır. Havuz `--pool` konumu aşınca en eskiler çıkar.
- Aday iki SPRT'yi (0 ile 10 Elo arası) geçer ve iki testin bütün oyunlarında EAS'ı tabanınkini aşarsa ana ağ olur.
- `--export` klasöründe son ana ağ, motoru, her turun sonucu (`journal.jsonl`) ve komutların çıktısı (`steps.log`) bulunur.
- `--hours` dolunca veya Ctrl-C ile yarım tur silinir, terfiler kalır. Başka makinede sürdürmek için dışa aktarılan
  `stallion.nnue` dosyasını `engine/nets/` içine, `teacher.*` dosyalarını yeni `--export` klasörüne kopyalayın. Art arda iki tur hata verirse komut durur.
- Maçlar eşzamanlı oyun başına yaklaşık 0,9 GB bellek ister; sığmıyorsa komut baştan durur ve uygun `--concurrency`
  değerini yazar. Varsayılan değer iş parçacığı sayısıdır.

## TRUBA'da çalıştırma

`make -C training truba` (Docker ister) her şeyi içeren `runs/stallion.sif` dosyasını yazar. Bu dosya ve `truba.slurm`
`/arf/scratch/$USER/stallion` klasörüne konur, iş oradan gönderilir; betiğin adından sonraki seçenekler `evolve`'a gider:

```sh
sbatch -A HESAP -p orfoz -c 112 truba.slurm
```

- Sonuçlar aynı klasörde `sonuc/` içinde birikir; sonraki iş oradaki ağdan ve havuzdan sürer. Aynı komutla birkaç iş
  gönderilebilir, sırayla çalışırlar.
- Eşzamanlı oyun sayısını `-c`, çalışma süresini `--time` belirler. Scratch alanı 30 günde temizlenir.

## Dosya biçimleri

**SBIN64:** 32 baytlık başlık ve 96 baytlık kayıtlar; tanımı [sbin_format.h](../engine/src/sbin_format.h) içinde. `eval`
beyazın CP'sidir: `datagen` ağın ham skorunu, `label` öğretmenin CP'sini yazar. `wdl` beyazın beklenen puanıdır
(0–65535) ve eğitimin hedefidir; `stored_wdl` oyunun sonucunu korur. `--sbin-labels cp` ve `--label-calibration cp`
hedefi `1 / (1 + 10^(-cp / 400))` ile CP'den hesaplar. Bir `.sbin` dosyasının yanındaki dosyalar:

| Dosya | İçerik |
| --- | --- |
| `.groups.npy` | açılış ailesi; aile ya eğitimde ya doğrulamada kalır |
| `.kinds.npy` | 0 koruma, 1 öğretmen, 2 self-play öğretmen etiketi; doğrulamaya yalnızca 1 ve 2 girer |
| `.sbin.games` | self-play oyunları: tohum, ilk kayıt, kayıt sayısı, sonuç, bitiş nedeni, rastgele hamleden önceki kayıtlar |
| `.moves.jsonl` | `mistakes`: hamlelerin geçmişi ve öğretmenin iki devam hakkındaki sonucu |
| `.extract.json`, `.datagen.json`, … | girdilerin kimliği ve kullanılan ayarlar |

**Ağ:** 32 şah grubu × 12 taş × 64 kare = 24.576 girdi, iki bakış açısında 4096'şar kanal, taş sayısına göre 16 çıkış.
`STLNN16` yalnızca bunlardır; `STLNN2` ilk 256 kanalı okuyan derin başlığı (512 → 16 → 32 → 1) ekler. Motor ve
`nnue.py` aynı tamsayı hesabını yapar; ağ yazılırken hiçbir konumda taşma olamayacağı kanıtlanır, sığmayan ağ
reddedilir. Eğitim float32 ağırlıklarla, motorun yuvarlamasını taklit ederek yürür.

## Kaynaklar

| Dosya | İçerik |
| --- | --- |
| `linux_setup.sh` | Debian veya Ubuntu makinesini hazırlar |
| `truba.Dockerfile`, `truba.slurm` | TRUBA'nın konteyner görüntüsü ve Slurm işi |
| `evolution.py` | `evolve` turları |
| `stallion.py`, `options.py` | komut satırı ve `pipeline`; seçenek türleri |
| `datasets.py` | veri komutları |
| `trainer.py`, `nnue_model.py` | eğitim döngüsü, doğrulama ayrımı; PyTorch modeli |
| `nnue.py` | ağ dosyaları, sınırları ve tamsayı hesabı |
| `matches.py`, `pgn_reports.py` | maçlar ve ana ağ yapma; EAS, feda ve ilginç galibiyet raporları |
| `engines.py`, `teacher.py`, `files.py` | motor derleme ve kurma; öğretmen aramaları; bölünmez dosya yazımı |
| `sbin_tool.py`, `sbin.cpp`, `binpack_loader.cpp`, `csr.h` | veri setleri ve batch'ler, yerel kod |
| `openings.epd` | Stockfish'in CC0 `8moves_v3.pgn` kitabından 4000 konum (`openings.source.json`) |

`data/` ve `runs/` üretilen dosyalar içindir. Arşiv (`data/evals.sbin`) ve bulmacalar (`data/puzzle_sacrifices.sbin`)
klasörle birlikte gelmez.

## Deney günlüğü (Ekim 2026)

Elo aralıkları %95'tir; EAS, tabana göre değişimdir. Derin başlıklı ağa geçiş bu listede yoktur.

| Tarih | Deney | Sonuç | Karar |
| --- | --- | --- | --- |
| 12.10 | ağ hesabı int64 yerine int16/int32 | 163.131 → 502.065 düğüm/s | kuruldu |
| 14.10 | MultiCut kaldırıldı, şah çeken hamleler SEE budamasından korundu, eksi saat ve `ScoreNone` hataları düzeltildi | 1200 oyun, +18,3 ±15,2 Elo, EAS −%2,6 | kuruldu |
| 14.10 | yasal hamle kısayolu, NEON çıkışı dört toplamla | 487.279 → 713.245 düğüm/s; 600 oyun, +51,9 ±21,2 Elo, EAS +%36,8 | kuruldu |
| 17.10 | 80 bin öğretmen WDL'si + 160 bin koruma, güncellemenin yarısı | 1600 oyun, +15,6 Elo (+3,3…+28,1), EAS +%17,6 | ana ağ |
| 17.10 | aynısı, güncellemenin tamamı | +34,4 Elo, EAS düştü | seçilmedi |
| 17.10 | 4 bin zor konum (80 bin düğüm) + 16 bin koruma | 400 oyun, +24,4 Elo (+1,7…+47,2), EAS −%52,9; 6000 düğümle 609 oyun, +32,6 Elo (+11,4…+54,7), EAS +%19,2 | ana ağ |
| 17.10 | başka 4 bin zor konum + 16 bin koruma | 600 oyun, −17,4 Elo (−40,1…+5,2), EAS +%63,7 | EAS için ana ağ |
| 17.10 | NEON çıkışında `x·w` yolu | 543.302 → 573.725 düğüm/s; 600 oyun, +20,3 Elo (−0,6…+41,9), EAS +%14,8 | kuruldu |
| 17.10 | yeni 4 bin zor konum + 16 bin koruma | 600 oyun, +18,5 Elo (−3,5…+40,7), EAS −%15,0 | seçilmedi |
| 19.10 | 2000 doğrulanmış hamle hatası + 16 bin koruma | doğrulama kaybı 0,498593 → 0,499647 | seçilmedi |
| 22.10 | yalnızca giriş tablosu, öğrenme oranı 2e-4 | doğrulama kaybı 0,498593 → 0,501870 | seçilmedi |
| 22.10 | açmazları hesaba katan SEE | 1006 oyun, −3,8 Elo, EAS −%16,3 | alınmadı |
| 22.10 | null move'da akümülatörün paylaşılması | +%1,68 ve +%0,62 hız | kuruldu |

M4'te 8 süreçle self-play hızı `--nodes 100` için saniyede yaklaşık 14.800, `--nodes 1000` için 3.370 konumdur.
