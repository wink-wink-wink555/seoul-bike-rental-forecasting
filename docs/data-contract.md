# Data contract

## Source

The official Seoul Bike Sharing Demand CSV covers 2017-12-01 00:00 through 2018-11-30 23:00 (Asia/Seoul). The [source metadata](../data/raw/source_metadata.json) records the original URL, acquisition time, encoding and SHA-256 values. Normal execution uses the local snapshot.

The source CSV is read as Latin-1-compatible text and dates are parsed as day/month/year. It is never rewritten during preprocessing.

## Normalized input schema

| Field | Type | Unit / meaning |
| --- | --- | --- |
| `date` | date | Local calendar date |
| `count` | integer | Observed rentals per hour |
| `hour` | integer | 0 to 23 |
| `temperature` | numeric | Degrees Celsius |
| `humidity` | numeric | Percent |
| `wind_speed` | numeric | Metres per second |
| `visibility` | numeric | Ten-metre units |
| `dew_point` | numeric | Degrees Celsius |
| `solar_radiation` | numeric | MJ/m2 |
| `rainfall` | numeric | Millimetres |
| `snowfall` | numeric | Centimetres |
| `season` | string | Source calendar category |
| `holiday` | string | Source holiday category |
| `functioning_day` | string | Source operating status, retrospective only |

Derived fields: `timestamp` (Seoul local time), `index` (one-based sequential hour), `operating` and `holiday_flag` (binary), `weekday` (Monday = 1), `weekend` (binary), `month` (YYYY-MM), and `split`.

## Integrity constraints

- 8,760 rows and 14 original fields.
- One observation per hour, strictly ordered with no duplicate timestamps or gaps.
- No missing values.
- Nonnegative integer rental counts.
- Exactly 295 structural-zero hours; every one is labeled non-operating, and all operating hours have positive counts.
- The raw CSV MD5 is `bf632307dcb419f67df589faaa0318e1`.

The normalized CSV, daily aggregate, field dictionary, split information, quality checks and closure intervals are generated under each run's `data/` directory. Daily aggregation is descriptive; the forecast target remains hourly.

## Information boundary

Historical counts, historical weather and calendar information available before an origin are eligible for features. Measured target-day weather, target-day rental counts and the future operating-status label are not input features. Calendar holidays are treated as known in advance.

Service labels are retained for integrity checks, all-hours scoring and retrospective operating-hour analysis. The project does not attempt to estimate unmet latent demand during closures.
