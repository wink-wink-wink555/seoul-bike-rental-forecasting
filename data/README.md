# Data sources and handling

## Official snapshot

**Seoul Bike Sharing Demand**, UCI Machine Learning Repository.

- Dataset DOI: [10.24432/C5F62R](https://doi.org/10.24432/C5F62R)
- Source page: [UCI dataset 560](https://archive.ics.uci.edu/dataset/560/seoul+bike+sharing+demand)
- Recorded dataset license: Creative Commons Attribution 4.0 International (CC BY 4.0).
- Original files: [raw/](raw)
- Source record: [raw/source_metadata.json](raw/source_metadata.json)

The official CSV and archive are deliberately retained with their source names and bytes. The pipeline checks the source CSV against its fixed MD5 before processing. The source metadata also records their SHA-256 checksums:

| File | SHA-256 |
| --- | --- |
| `SeoulBikeData.csv` | `373339b71a8935d69e9af0abf26a70744632119862eeb3919efb389a7b749c60` |
| `seoul_bike_sharing_demand.zip` | `139e9908f0a3544bb222386855c9ce107e96467306bb8e4ce936aab59e7baac4` |

The original schema and processing rules are described in the [data contract](../docs/data-contract.md).

## Derived and reference data

Normalized hourly and daily records are generated separately for every run under `artifacts/runs/<run_id>/data/`; they are not shared mutable source files. They can be reproduced from the original snapshot.

The [v1 reference](reference/v1/README.md) is frozen comparison evidence, not a separate dataset or an independent blind test. Its original schema is preserved.

The dataset license applies to the dataset. No new source-code license is assigned here.
