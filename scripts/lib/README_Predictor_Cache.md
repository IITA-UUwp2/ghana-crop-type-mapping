# Common raw predictor cache

Script 05 caches the joined raw predictors in `data/interim/predictor_cache`.
The key includes source checksums, the ordered eligible pixel IDs/labels,
predictor schema and cache-format version. Sampling budgets are not in the key.

Changing only budgets or evaluation row mappings reuses the same predictor
table. Changing source files, eligibility or feature schema creates a new cache.
Reading checksums still reads file bytes; it does not parse or join the tables.

New Model_Data objects store row mappings and a cache path/checksum. Scripts 06
and 07 use `read_prepared_model()` to load either older embedded raw tables or
new cache references. Keep the referenced cache file with the project.

The first cache can be seeded from a completed Script 05 output after verifying
source hashes and exact ID/label alignment. No preprocessing or model is fitted.
Existing Model_Data outputs remain usable; creating the cache alone does not
change their fingerprints or require rerunning Script 05.

`scripts/checks/Check_Predictor_Cache.R` checks reuse, invalidation and reference
loading with tiny fabricated tables. It does not train a learner.
