# cansimr Package Functions Overview

This document provides a summary and example usage for key exported functions in the `cansimr` package.

### `cansim_boundry_choices(..., ref_year, language)`

**Summary:** Lists available geographic boundary choices for CANSIM data.

**Example:**
```r
cansim_boundry_choices(ref_year = 2021, language = "en")
```

### `cansim_boundry_from_schema(schema, lang, ...)`

**Summary:** Retrieves geographic boundaries based on a provided CANSIM schema.

**Example:**
```r
# Assuming 'my_schema' is a valid CANSIM schema object
# cansim_boundry_from_schema(schema = my_schema, lang = "en")
```

### `cansim_build_dguid(.geo, .file_nm)`

**Summary:** Builds a DGUID (Dissemination Geographic Unique Identifier) based on geographic information.

**Example:**
```r
# Assuming '.geo' and '.file_nm' are valid inputs
# cansim_build_dguid(.geo = "some_geo_code", .file_nm = "some_file_name.zip")
```

### `cansim_decode_dguid(dguid, ...)`

**Summary:** Decodes a DGUID into its constituent parts (year, type, level, UID).

**Example:**
```r
cansim_decode_dguid(dguid = "2021A0000111245")
```

### `cansim_default_boundry_level(x)`

**Summary:** Returns the default geographic boundary level.

**Example:**
```r
cansim_default_boundry_level()
```

### `cansim_default_data_dir(geo_or_table)`

**Summary:** Returns the default directory for CANSIM data.

**Example:**
```r
cansim_default_data_dir()
```

### `cansim_default_data_geo_dir(x)`

**Summary:** Returns the default directory for CANSIM geographic data.

**Example:**
```r
cansim_default_data_geo_dir()
```

### `cansim_default_data_table_dir(x)`

**Summary:** Returns the default directory for CANSIM table data.

**Example:**
```r
cansim_default_data_table_dir()
```

### `cansim_default_digital_or_cartographic(lang)`

**Summary:** Returns the default setting for digital or cartographic boundaries.

**Example:**
```r
cansim_default_digital_or_cartographic()
```

### `cansim_default_dir(x)`

**Summary:** Returns the default base directory for the package.

**Example:**
```r
cansim_default_dir()
```

### `cansim_default_download_dir(x)`

**Summary:** Returns the default download directory.

**Example:**
```r
cansim_default_download_dir()
```

### `cansim_default_file_type(lang)`

**Summary:** Returns the default file type for CANSIM data.

**Example:**
```r
cansim_default_file_type()
```

### `cansim_default_geo_max_vertices(x)`

**Summary:** Returns the default maximum number of vertices for geographic simplification.

**Example:**
```r
cansim_default_geo_max_vertices()
```

### `cansim_default_geo_tolerance_meters(x)`

**Summary:** Returns the default geographic tolerance in meters for simplification.

**Example:**
```r
cansim_default_geo_tolerance_meters()
```

### `cansim_default_geo_year(x)`

**Summary:** Returns the default geographic reference year.

**Example:**
```r
cansim_default_geo_year()
```

### `cansim_default_language(x)`

**Summary:** Returns the default language for CANSIM data.

**Example:**
```r
cansim_default_language()
```

### `cansim_default_target_crs(x)`

**Summary:** Returns the default target CRS (Coordinate Reference System) for geographic data.

**Example:**
```r
cansim_default_target_crs()
```

### `cansim_delim_default(language)`

**Summary:** Returns the default delimiter used for CANSIM data.

**Example:**
```r
cansim_delim_default()
```

### `cansim_download(cansimTableNumber, language, base_download_dir, ...)`

**Summary:** Downloads a specified CANSIM table.

**Example:**
```r
# cansim_download(cansimTableNumber = "36-10-0400-01", language = "en", base_download_dir = tempdir())
```

### `cansim_drop_geo_hard_cache(..., base_download_dir, base_data_dir)`

**Summary:** Drops a specific geographic file from the local cache, or all if `dguid` is `NULL`.

**Example:**
```r
cansim_drop_geo_hard_cache(dguid = "2021A0000111245")
```

### `cansim_drop_geo_hard_cache_all(base_data_dir, hard_cache_pattern)`

**Summary:** Clears all cached geographic boundary files.

**Example:**
```r
cansim_drop_geo_hard_cache_all()
```

### `cansim_geo_read(full_orig_file_name, ..., target_crs)`

**Summary:** Reads a geographic boundary file for a given DGUID.

**Example:**
```r
# cansim_geo_read(dguid = "2021A0000111245", language = "en")
```

### `cansim_geo_simplify(geo_df, ..., target_crs, tolerance_meters, preserveTopology, intermediate_crs)`

**Summary:** Simplifies the geometry of a geographic boundary file.

**Example:**
```r
# cansim_geo_simplify(dguid = "2021A0000111245", language = "en", tolerance = 100)
```

### `cansim_geo_valid_fiscal_years(...)`

**Summary:** Returns valid fiscal years for geographic boundaries.

**Example:**
```r
cansim_geo_valid_fiscal_years()
```

### `cansim_get(cansimTableNumber, language, ..., attach_metadata, attach_metadata_hierachy, attach_dguid_summary, return_class)`

**Summary:** Retrieves and processes a CANSIM table with options for metadata and DGUID summary attachment.

**Example:**
```r
# cansim_get(cansimTableNumber = "36-10-0400-01", language = "en")
```

### `cansim_get_cube_info(language)`

**Summary:** Fetches detailed cube information for a specified CANSIM table.

**Example:**
```r
cansim_get_cube_info(cansimTableNumber = "36-10-0400-01", language = "en")
```

### `cansim_get_fulltable(dat, ..., language)`

**Summary:** Downloads and returns the full data for a CANSIM table without pivoting.

**Example:**
```r
# cansim_get_fulltable(cansimTableNumber = "36-10-0400-01", language = "en")
```

### `cansim_get_geo(...)`

**Summary:** Retrieves geographic data for a given DGUID, with optional simplification.

**Example:**
```r
# cansim_get_geo(dguid = "2021A0000111245", language = "en", simplify_geo = TRUE)
```

### `cansim_get_info(cansimTableNumber, language)`

**Summary:** Gets general information about a CANSIM table.

**Example:**
```r
cansim_get_info(cansimTableNumber = "36-10-0400-01", language = "en")
```

### `cansim_get_metadata(cansimTableNumber, language, ...)`

**Summary:** Retrieves the metadata for a specified CANSIM table.

**Example:**
```r
cansim_get_metadata(cansimTableNumber = "36-10-0400-01", language = "en")
```

### `cansim_gets(cansimTableNumbers, ...)`

**Summary:** A shortcut function similar to `cansim_get` but potentially with different defaults or emphasis.

**Example:**
```r
# cansim_gets(cansimTableNumber = "36-10-0400-01", language = "en")
```

### `cansim_obtain_geo(..., base_download_dir, base_data_dir)`

**Summary:** Obtains geographic data, handling download and optional simplification.

**Example:**
```r
# cansim_obtain_geo(dguid = "2021A0000111245", language = "en")
```

### `cansim_read_csv(file, language, delim, ...)`
