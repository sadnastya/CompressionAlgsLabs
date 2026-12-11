# Lab 4 — Elias–Fano Compressed Inverted Index

This lab adds exact term search over the click-stream dataset from Labs 1 and 3.
The first 100,000 data rows are used by default, so the experiment is reproducible
without reading the complete 1.6 GiB CSV. Indexed terms are event names, traffic
sources, search keywords, payment statuses, and promo codes. A query returns the
original zero-based row numbers.

## Data structure

Each term has a strictly increasing posting list encoded with **Elias–Fano**.
Low bits of row IDs are packed into machine words. High bits use a unary bit
vector, whose `selectOne` operation locates values during random access. Search
finds the term by binary search and decodes only that term's posting list; it
never decompresses the CSV or the other posting lists. `contains` can instead
perform binary search directly on one compressed list.

The baseline is a conventional inverted index containing 32-bit row IDs, stored
as one GZIP stream. Every baseline query reads and decompresses the complete
index. Both approaches use the same GZIP-compressed CSV as their stored data.

## Run

From the repository root:

```bash
./run4.sh test                 # dependency-free correctness tests
./run4.sh                      # default CSV, 100000 rows, out/lab4
./run4.sh src/main/scala/lab1/click_stream.csv 100000 out/lab4
```

The equivalent sbt commands, when sbt is installed, are:

```bash
sbt 'Test/runMain lab4.CorrectnessTests'
sbt 'runMain lab4.Main src/main/scala/lab1/click_stream.csv 100000 out/lab4'
```

The benchmark writes its generated indexes and GZIP data under `out/lab4`.
It checks every reported query against brute-force uncompressed search before
measuring speed. Timings are averages of 20 runs after three warm-up rounds.

## Measured results

Environment: Scala 3.9.0, one JVM, 100,000 rows, 9 queries. Times are from this
workspace and will vary between machines.

| Representation | Data bytes | Index bytes | Total bytes | Compression ratio |
|---|---:|---:|---:|---:|
| Uncompressed CSV + inverted index | 13,014,660 | 877,716 | 13,892,376 | 1.000× |
| Elias–Fano + shared GZIP CSV | 3,550,546 | **113,236** | **3,663,782** | **3.792×** |
| GZIP index + shared GZIP CSV | 3,550,546 | 523,686 | 4,074,232 | 3.410× |

Ratio is uncompressed searchable data plus index divided by stored size.

| Search, average over all queries | Time |
|---|---:|
| Elias–Fano, index loaded once | **1.207 ms** |
| Disk baseline, full GZIP read/decompression per query | 51.125 ms |

Compact build and serialization took 106.7 ms. Writing the raw and GZIP baseline
indexes took 310.1 ms. All nine query results matched brute force exactly; the
separate test suite passed 172 checks.

The compact index is about **4.6× smaller than the GZIP index** and total storage
is about 10% smaller. Search is about **42× faster** on average under this
benchmark's disk/GZIP baseline model. The slowest compact query is `HOMEPAGE`,
because it returns and decodes 19,407 row IDs; a missing term takes less than a
microsecond. The main trade-off is that returning a large result still requires
decoding that entire posting list, although unrelated data remains compressed.

## Files

| File | Purpose |
|---|---|
| `EliasFano.scala` | Packed low bits, unary high bits, select, access, serialization |
| `InvertedIndex.scala` | Compact index, GZIP baseline, exact term search |
| `Dataset.scala` | Deterministic CSV-prefix reader and term extraction |
| `Main.scala` | Correctness cross-check, storage/build/search benchmark |
| `DEFENSE.md` | Подробный материал для защиты: решения, алгоритм, результаты, вопросы |
| `CODE_DESCRIPTION.md` | Подробное описание классов, методов, форматов и тестов |
| `src/test/scala/lab4/CorrectnessTests.scala` | Sequence, persistence, membership, and search tests |
