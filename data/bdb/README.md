# Local Big Data Bowl inputs

Obtain the 2023 NFL Big Data Bowl files from the competition source. Keep
`week1.csv` through `week8.csv` and `pffScoutingData.csv` in this folder.
Git ignores both plain CSV and gzip copies of those files.

Use the scouting filename expected by your checkout. Keep just one copy of
each week here so the loader counts each play once. Run `code/01_read-data.R`
from the project root to build the local tracking Parquet file.
