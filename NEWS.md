# healthtrends 2.0.0

## Breaking changes

- `get_data()` now saves the data file to the output folder (`output_path` in
the config, `output/` by default) instead of `healthtrendsfiles/data/`. To reuse
existing data with `generate_reports(refresh_data = FALSE)`, move the file from
`healthtrendsfiles/data/` to your output folder.
- Removed the `data_name` argument from `get_data()`. This can now be set in
config.
- Note: existing `input/config.yaml` files are not updated automatically: re-run
`import_healthtrends_files()` to get the new defaults 

## Other changes

- Default `area_codes` are now set to England and the nine statistical regions.
- Added option to set `area_codes` and `data_name` in config.
- Spotlight chart SVGs in `healthtrendsfiles/Images/` are now deleted after
reports are generated.
- Updated package tests. No change for users.

# healthtrends 1.0.0

-   Released healthtrends as minimum viable product. 
