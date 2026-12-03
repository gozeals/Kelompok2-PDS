# DATA AUDIT — Bangkok Tourism & Mobility Dashboard

Audit date: 18 Nov 2026. Updated 25 Nov 2026: tourism statistics now come from the combined 2022–2025 file (section 2), and the Data Panel shows every dataset the dashboard uses (section 7).

Every figure below was measured from the actual source files (`data/raw/`). Source files are read-only: the dashboard never modifies them. Column-level profiles (type, missing values, unique values, usage) are in `data_dictionary.csv`.

---

## 1. Sources

| Dataset | File(s) | Source | Period / version |
|---|---|---|---|
| Tourist attractions | `data/raw/tourism/attraction.csv` | Thai attraction register (contributors are `@tat.or.th` accounts; region/province/district fields in Thai). No metadata file is included. | Records created 2010–2026, last update in the Bangkok subset 5 Feb 2026 |
| Tourism statistics | `data/raw/tourism/bangkok_tourism_statistics_2022_2025.csv` | National Statistical Office of Thailand (NSO), *Statistical Yearbook Thailand* 2024, 2025 and 2026, Table 17.2 (title, pages and URL per row inside the file) | 2022–2025, one row per year; 2025 is preliminary |
| Public transport (GTFS) | `data/raw/transport/mdb-1831-202611180112/*.txt` | Office of Transport and Traffic Policy and Planning, Ministry of Transport (`https://namntang.otp.go.th/`), from `feed_info.txt` | Feed valid 1 Jan 2026 – 31 Dec 2026, version 20261117 |

---

## 2. Tourism statistics (`bangkok_tourism_statistics_2022_2025.csv`)

* **4 rows × 10 columns**: `year, city, province_or_area, accommodation_guests_persons, occupancy_rate_percent, total_visitors_persons, visitor_receipts_million_baht, data_status, source_title, source_url`.
* No missing values, no duplicate rows, one row per year (the loader stops if a year is missing or repeated).

| Year | Accommodation guests | Occupancy rate | Total visitors | Receipts (million THB) | `data_status` | Source |
|---|---|---|---|---|---|---|
| 2022 | 17,575,053 | 46.78 % | 39,001,250 | 419,672.06 | `as_published` | Statistical Yearbook 2024, Table 17.2 |
| 2023 | 31,783,492 | 76.05 % | 55,867,187 | 856,304.07 | `revised_in_Statistical_Yearbook_2025` | Statistical Yearbook 2025, Table 17.2 |
| 2024 | 34,802,604 | 78.88 % | 58,804,272 | 942,193.14 | `latest_published_in_Statistical_Yearbook_2026` | Statistical Yearbook 2026, Table 17.2 |
| 2025 | 33,684,242 | 76.47 % | 56,915,243 | 899,368.68 | `preliminary_2025p` | Statistical Yearbook 2026, Table 17.2 |

* **Use in the dashboard:** the KPIs and indicator tiles show the year chosen in the *Statistics year* filter; the trend charts always show all four years and highlight the chosen year. 2025 is shown as "2025 (Preliminary)"; the raw `data_status` value is kept unchanged in the data.
* Receipts stay in **million baht** as published; the occupancy rate is a percentage as published. Numbers are only formatted for display, never changed.
* One value is **derived and labelled as such**: receipts per visitor = receipts ÷ total visitors ≈ ฿10,760 (2022), ฿15,327 (2023), ฿16,023 (2024), ฿15,802 (2025).
* **Limitations:** 2025 is preliminary and may be revised; 2023 is a revised figure from a later yearbook, so the four years come from three yearbook editions. There is no Thai/foreign split, no monthly data and no per-attraction visitor counts, so visitor numbers cannot be linked to individual attractions.
* **Replaced file:** the earlier standalone `data/raw/tourism/bangkok_tourism_statistics_2025.csv` (NSO Table 17.1, 2025 only) was removed from the project on 25 Nov 2026. Its 2025 values are identical to the 2025 row above. No code reads it any more.

---

## 3. Tourist attractions (`attraction.csv`)

### Structure
* **8,848 rows × 71 columns**, UTF-8 with BOM. Free-text fields contain line breaks inside quotes (read with `data.table::fread`).
* **Coverage: all of Thailand** (78 provinces), not just Bangkok.
* `ATT_ID` is 17–20 digits long and is kept as text (it loses precision as a number). There are 6 duplicate IDs nationally and none in Bangkok.

### Bangkok filter
* Bangkok was selected with `ATT_PROVINCE_ID == "1001"`, which matches `PROVINCE_NAME_TH == "กรุงเทพมหานคร"` exactly: **632 rows**.

### Coordinates
* Coordinates are stored as one text field, `ATT_LOCATION` = `"lat, lon"`, which is parsed into numeric lat/lon.
* 629 of the 632 rows parse to valid numbers. The other 3 are invalid:
  `"ทดสอบสร้าง โพส 1"` (text), a Google Maps short link, and `","` (empty).
* One record parses but lies **outside Bangkok** (10.51 N, 99.12 E — southern Thailand): *สวนผักกลางเมือง*.
* No boundary polygon is available, so validity is checked against a **Bangkok bounding box: 13.49–13.96 N, 100.32–100.94 E**. The kept points fall within 13.53–13.94 N and 100.34–100.92 E.

### Quality issues and actions

| Issue | Records | Action |
|---|---|---|
| Test records ("ทดสอบสร้าง โพส 1", "Test API …"; both have `ATT_STATUS = 4`) | 2 | Excluded |
| Invalid or missing coordinate (PTT Speedway: `","`) | 1 | Excluded |
| Coordinate outside the Bangkok extent | 1 | Excluded |
| Duplicates: same Thai name within 100 m (วัดหัวกระบือ, วัดสมณานัมบริหาร, พิพิธภัณฑ์ท้องถิ่น… เขตหนองจอก) | 3 | The most recently updated record is kept |
| Probable duplicates under **different** names at identical coordinates (Coin Museum / พิพิธภัณฑ์เหรียญกษาปณานุรักษ์; Wat Prayurawong ×2). Zanook Wake Park vs Water Park share a point but may be separate venues. | 3 pairs | **Kept** and reported here: the names differ, so merging them would be an assumption |
| พิพิธภัณฑ์พระบาทสมเด็จพระปกเกล้าเจ้าอยู่หัว appears twice, about 680 m apart | 1 pair | Kept (beyond the 100 m rule) |
| English name missing (12), equal to the Thai name (4) or the placeholder "ไม่มี" | — | English name treated as missing; the Thai name is displayed instead |
| English name starting with a stray "?" | 1 | "?" removed |
| `ATT_STATUS` codes (1–4) have no documentation | — | Not used as a filter except as noted above |

**Result: 625 valid Bangkok attractions**: 440 Historical & Cultural, 182 Recreation & Special Interest, 3 Natural. They span 30 attraction types and 49 districts.

### Other notes
* Category and type labels are Thai only. English labels are **translations written for this dashboard** (`R/data_cleaning.R`, keyed by code), and the Thai originals are kept.
* Many descriptive fields are mostly empty in Bangkok: fees ~85 %, social media 96–100 %, accessibility info 100 %, `ATT_DETAIL_EN` 97 %. Popups show only fields that are present.
* The dataset contains **no visitor counts per attraction**. Attractions include spas, malls and convention centres, because they are registered as attractions in the source.

---

## 4. GTFS public transport feed

### Coverage
* **The feed covers all of Thailand**: 126 agencies. Stops range from 5.8 to 20.4 N and 98.2 to 105.9 E. It includes intercity buses, SRT long-distance rail, provincial ferries, etc.
* Relevant Bangkok services are present, among others: BTS (BTSC Sukhumvit, Silom, Gold), MRT (BEM Blue/Purple; MRTA Yellow/Pink), SRT Red Lines and Airport Rail Link (SRTET), BMTA buses, Thai Smile Bus, Chao Phraya Express Boat (ST), Khlong boats, and BRT.
* **Bangkok scope used in the dashboard:** stops inside the Bangkok bounding box (**11,333 of the 16,862 served stops**) and routes that serve at least one of them (**1,815 of 2,066 routes, 90 agency IDs**). Route lines are clipped to the same extent.

### Table structure (rows × columns)

| File | Rows | Cols | Notes |
|---|---|---|---|
| agency.txt | 126 | 4 | `agency_id` **not unique**: `CCT` (Cherdchai Tour / Chokcharoenchai Transport) and `SBT` (Sombat Tour / SB Suntivich Tour). Names are combined per ID |
| routes.txt | 2,066 | 7 | `route_type`: 0 = 5, 1 = 4, 2 = 189, 3 = 1,793, 4 = 75. All have `route_color`. 4 routes have no trips |
| stops.txt | 17,081 | 6 | No missing coordinates; 4 duplicate coordinate pairs; 219 stops not used by any trip; 7,931 stops named "จุดขึ้นลง;visual stop" (unnamed boarding points) |
| trips.txt | 4,644 | 7 | All `route_id`, `service_id`, `shape_id` resolve |
| stop_times.txt | 158,319 | 6 | All `trip_id` and `stop_id` resolve; 2–144 stops per trip |
| shapes.txt | 3,862,575 | 4 | 3,534 shapes; every trip shape exists; read **once** (`fread`, typed columns), only the shapes needed are kept, then simplified (15 m) and cached |
| frequencies.txt | 10,051 | 4 | 1 duplicate row; some `headway_secs = 0` (invalid, ignored) |
| calendar.txt | 7 | 10 | Service range 2023-01-01 to 2026-12-31 |
| calendar_dates.txt | 105 | 3 | Exception dates: read but **not used** in any calculation, so not listed on the Data Panel |
| feed_info.txt | 1 | 7 | Publisher, validity, version |
| fare_attributes.txt / fare_rules.txt | 924,482 each | 6 / 4 | **Not read**: no fare analysis is requested |

Text fields are bilingual `"Thai;English"` and are split at the first `;`.

### Integrity checks (all IDs)
* routes → agency: 0 orphans · trips → routes: 0 · stop_times → trips: 0 · stop_times → stops: 0 · trips → shapes: 0 missing.
* No duplicate `route_id`, `stop_id` or `trip_id`.

### Interpretation limits
* **Mode labels** come strictly from the GTFS `route_type` code. BTS is coded `0` (tram/light rail) in this feed and is shown as *"Tram / Light rail (type 0)"*. It is not relabelled.
* **Times:** 4,417 trips are frequency-based. Their `stop_times` start at `00:00:00` (relative offsets), so clock times and headways come from `frequencies.txt`. For the other 227 scheduled trips (mostly SRT rail), times are the first departure in `stop_times.txt`. One trip per route is common in the feed, so the listed hours for many intercity routes are a single departure.
* No real-time data, ridership or walking network is included.

---

## 5. Spatial accessibility method

* Attractions and stops are projected to **WGS 84 / UTM zone 47N (EPSG:32647)** for distance calculations. Results are returned in WGS 84 (EPSG:4326) for Leaflet.
* The nearest stop is found with `sf::st_nearest_feature`. Attraction–stop pairs within 1,000 m come from `sf::st_is_within_distance` and are computed once, then filtered for 300 / 500 / 1,000 m.
* **All distances are straight-line (Euclidean) distances, not walking distances on the street network.**
* Route coverage counts attractions within the radius of **any stop served by the route**. It does **not** mean the route passes or serves the attraction.
* Only stops served by at least one trip are used. "Visual stop" boarding points count as stops because they are GTFS stops served by trips.

### Results (625 attractions)

| Transport considered | ≤ 300 m | ≤ 500 m | ≤ 1,000 m | Median distance to nearest stop |
|---|---|---|---|---|
| All public transport | 87.0 % | 94.2 % | 99.4 % | 127 m |
| Rail (type 0, 1, 2) | 17.0 % | 31.7 % | 60.3 % | 778 m |
| Bus (type 3) | 84.2 % | 94.1 % | 99.4 % | 137 m |
| Boat (type 4) | 15.7 % | 29.0 % | 48.0 % | 1,136 m |

The most limited access (all modes) is in outer districts. Examples: แหล่งชมค้างคาวแม่ไก่ in Nong Chok (3.1 km) and an orchid farm in Nong Chok (3.0 km).

---

## 6. What is not available

* Monthly or quarterly tourism statistics (only four annual values, 2022–2025).
* Visitor numbers per attraction, or a domestic/foreign split.
* A Bangkok administrative boundary polygon (a bounding box is used instead).
* A walking street network (straight-line distances only).
* Real-time or ridership transport data.

## 7. Processing outputs

* `data/processed/dashboard_data.rds` is the cached, cleaned dataset. It is rebuilt automatically when any raw file or processing script changes. Deleting it forces a rebuild (a few seconds).
* `data/processed/source/*.rds` (9 files, ~15 MB) hold the source rows the dashboard reads, unchanged, for the Data Panel: Bangkok rows of `attraction.csv` (632), and `stops`, `routes`, `agency`, `trips`, `stop_times`, `calendar`, `frequencies` and the used part of `shapes` (1,721,207 points of the 1,813 shapes drawn on the maps). They are rebuilt with the cache and read only when selected on the Data Panel.
* `data/raw/tourism/bangkok_tourism_statistics_2022_2025.csv` is a source file (not generated) and is never overwritten.

## 8. Data Panel

The Data Panel lists only datasets the dashboard actually reads or builds (21), grouped A–G and labelled *source*, *cleaned* or *derived*:

| Group | Datasets |
|---|---|
| A. Tourism Statistics | NSO statistics 2022–2025 (source) |
| B. Tourist Attractions | `attraction.csv` Bangkok rows (source, 632); attractions (cleaned, 625); excluded records (cleaned, 7) |
| C. Transportation Stops | `stops.txt` (source, 17,081); Bangkok stops (cleaned, 11,333) |
| D. Transportation Routes | `routes.txt` (source, 2,066); Bangkok routes (cleaned, 1,815) |
| E. Trips & Schedules | `trips.txt`, `stop_times.txt`, `calendar.txt`, `frequencies.txt` (source) |
| F. Supporting Transportation Data | `agency.txt` (source, 126); operators (cleaned, 124); `feed_info.txt` (source); `shapes.txt` used shapes (source) |
| G. Derived Analysis Data | route–stop links (79,984); route lines (1,815); nearest stop per attraction (2,500); attraction–stop pairs ≤ 1 km (27,598); 1 km grid (1,653) |

For each dataset the panel shows rows, columns, missing values (NA or empty text), identical duplicate rows, description, source, period, processing status and column types. Tables are paged on the server (only the visible page reaches the browser). Text columns of source tables that hold only numbers are shown as numbers when every value prints back exactly as the original text, so they sort numerically without any value changing. Not listed because they are not used: `calendar_dates.txt`, `fare_attributes.txt`, `fare_rules.txt`.
