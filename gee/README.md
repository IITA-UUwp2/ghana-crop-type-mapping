# GEE extraction

## View polygons and saved pixels

`04_View_Reference_Polygons_And_Pixels.js` is a read-only map viewer. Copy it into
a separate GEE script. It defaults to the independent 2021 polygons and saved
t3 pixel-centre asset; the selector also supports t10 and the original 2023-2025
reference/extraction assets. Original candidates are not labelled as the cleaned
or sampled development data. Source assets must already exist in the account.

Choose a reference ID, zoom in, and click a displayed cell for crop, year,
coverage and source-grid metadata. Cyan is the reference boundary, orange the
5 m interior, green pixels meeting >=50% buffered coverage, and purple other
extracted pixels. Yellow centre markers are an optional layer. Each square is
recovered from its source image's native projection, not approximated in degrees.
The viewer draws at most 500 pixels of one field at a time and states any display
limit. No data are removed, exported, re-extracted or scored. The satellite
basemap is not guaranteed to match the label year.

Copy the complete `01_Prepare_External_And_Map_Predictors.js` file into the GEE Code Editor.
It supports the five existing predictor experiments. Start with `EXPERIMENT='embeddings'`.
No model is trained, no accuracy is calculated and no class budget is applied to these exports.

## First run

Leave `MODE='check'` and `JOB='availability'`. No uploaded assets are needed for
this first check. It prints annual availability for 2020/2021/2025 and the actual
dates and versions of the tiles recorded in our existing training exports.
This is a check of the actual source images, not a claim that local 2025 data are absent.
No tasks are created in check mode. Share the console output before exports.

## Local geometry preparation

The independent labels and study boundary already exist locally. Script
`07B_Prepare_Independent_Reference.R`, initially in check mode, reviews the six
matching classes. Its prepare mode creates these shapefile ZIP uploads:

- `data/interim/independent_prepared/gee_upload/GomezDans_2020.zip`
- `data/interim/independent_prepared/gee_upload/GomezDans_2021.zip`
- `data/interim/independent_prepared/gee_upload/Study_Area.zip`

The CSV upload attempt failed. Use the three verified shapefile ZIPs instead:
`data/interim/independent_prepared/gee_upload/GomezDans_2020.zip`,
`GomezDans_2021.zip` and `Study_Area.zip`. Upload through Assets > NEW > Shape files.
No geometry-column setting is required. The JS expands the short shapefile
property names `ref_id` and `ref_kind` to their full names. Replace `STUDY_ASSET`
and `REFERENCE_ASSET` with the resulting asset IDs. GeoJSON/CSV files remain local
review copies; do not retry the earlier CSV upload instructions.
Use these reviewed uploads so the exported reference IDs match the later R checks.
Preparation and extraction do not depend on which learner is finally selected.
When the geography policy is undecided, preparation retains and flags shared
training locations. Final source-year, class-mapping and assessment checks remain
pending; preparing upload files does not approve or run the assessment.

## Independent predictors

### 2021 polygons: dedicated two-stage script

Use `02_Extract_Independent_Predictors_2021.js` for 2021. The earlier one-step
polygon script made the browser unresponsive while building geometry and many
sensor-export tasks together. This replacement keeps the same geometry and
predictor functions, but saves pixel locations to GEE assets first.

1. Start with `STAGE='centres'; MODE='check'`. This only checks reference counts
   and occupied tiles; it does not build or print pixel grids or satellite values.
2. Set `MODE='export'` with the same stage. Start the `Independent_Centres_2021_t...`
   asset tasks manually and wait for completion. Existing centre assets are reused.
3. Set `STAGE='predictors'; MODE='check'` to inspect one saved pixel and its values.
4. Set `MODE='export'`. Up to three CSV tasks are prepared per run, each containing
   up to 2,048 pixels, internally processed in reductions of at most 128 pixels.
   Where more files remain, the console gives the next `TILE_INDEX` and
   `FIRST_BATCH`. Complete the current tasks before continuing from those settings.
   Reset `FIRST_BATCH=0` when selecting a different tile; do not skip earlier parts.

The point assets are intermediate extraction files, not new labels or training
data. IDs, 5 m buffer, >=50% coverage, monthly medians and cloud masks are unchanged.
Use the general script below for 2020 and map extraction. No completed 2020
files need to be regenerated. The revised 2021 stages still need live GEE checks.

Set `JOB='independent'`, `YEAR=2020` and the 2020 reference asset. Run in check mode
first, then set `MODE='export'` to prepare its CSV task. Repeat for 2021 with its
reference asset. Start Tasks manually.

2020 points receive the value at their native pixel centre. 2021 polygons receive
native 10 m pixels with >=50% original-polygon overlap, plus the coverage of the
5 m inward-buffered polygon. This supports both interior and boundary-inclusive
assessment from the same export. Incomplete predictors are flagged, not silently
replaced with another year's imagery. The six matching classes are Maize,
Groundnut, Cowpea, Sorghum, Rice and Soybean; not the seven-class internal
cross-year comparison.

The active combined experiment exports all 268 model predictors once. A memory
error in the first all-reference console preview prompted bounded processing:
check mode now samples at most three pixels from the first reference; export
mode creates per-tile parts of at most 128 pixels per reduction. Following a
second memory failure on the small pilot, monthly images are now built only
around the requested pixel group, with a 1 km margin. Source imagery and cloud
scores are filtered to that area before linking or compositing. Unused descending
radar and observation-count bands are no longer built; none are model inputs.
Cloud masking and predictor definitions are unchanged. No full-table sensor
histograms are requested in the interactive console.

The first 2021 polygon pilot exposed a buffer error-margin unit mismatch. The
5 m negative UTM buffer now explicitly uses a projected error margin (UTM metres).
The buffer distance, 50% coverage rule and native sampling grid are unchanged.

Save all `Independent_2020_sentinel1_sentinel2_embeddings_t*_b*.csv` and matching
2021 parts in `data/raw/independent_predictors`. Script 07C reads and combines the
parts in memory and selects the predictor columns needed by the chosen model.
It also accepts an existing single annual CSV, but stops if both single and
part files are present for the same export. Do not combine different export
versions in this directory. All 64 embedding values are retained for the shared
predictor-availability checks, including Sentinel-only exports.

## Map predictors

Use the separate `03_Extract_Map_Predictors_2025.js` for the next map step.
Its default check mode prints source tiles, native grids and a storage estimate;
it does not compute satellite composites, create tasks or download rasters.
The boundary is about 97,482 km2: roughly 975 million 10 m cells, or 232 GiB
for 64 float32 bands and 973 GiB for all 268 bands before compression and tile
overlaps. These are estimates, not measured export sizes. Review storage before
starting full-area exports. No change to predictor choice is implied by this check.

After choosing the predictor set, export mode prepares one source-tile raster
task and `Map_Source_Manifest_tN.csv` per run. `TILE_INDEX` selects the source tile;
2,048-by-2,048 output pieces retain its original 10 m grid. Save the GeoTIFFs and
all per-tile manifest CSVs together. Script 08 accepts these manifest parts and
selects the model's columns from a combined-predictor raster. It never relabels
an unknown band order as model order. Existing completed reference CSVs are
unaffected. Full-area export, storage and native-tile overlap choices still need
review before export mode is used.

Set `JOB='map'`, `YEAR=2025`, `STUDY_ASSET` and `EXPERIMENT='embeddings'`.
Check first, then use export mode and manually start the GeoTIFF tasks and
`Map_Source_Manifest` CSV task. These are predictors, not a classified crop map.
The annual collection, native grid and feature recipe match the training code;
each tile keeps its own CRS and affine transform. There is no fallback year.

Save the GeoTIFFs and `Map_Source_Manifest.csv` in
`data/raw/map_predictors/embeddings_2025`. Later Script 08 applies the saved final
model. For another experiment, change `EXPERIMENT` and save into a separate
directory; update `map_predictor_dir` in `scripts/Workflow_Settings.R` accordingly.

The existing labels, independent surveys and study boundary are sufficient for
these planned assessments and map. We need the matching satellite predictors
from GEE, not another reference survey download. Coverage and completeness still
need confirmation in GEE.

## Validation status

The code was reviewed against the archived extraction recipe and Earth Engine
API documentation. It has not been executed in the live GEE account. No remote
assets, uploads, exports or models were created. The first GEE check is required
before claiming that the requested annual imagery is accessible and complete.

API references: [sampleRegions](https://developers.google.com/earth-engine/apidocs/ee-image-sampleregions),
[coveringGrid](https://developers.google.com/earth-engine/apidocs/ee-geometry-coveringgrid),
[image export](https://developers.google.com/earth-engine/apidocs/export-image-todrive).
