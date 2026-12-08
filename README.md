# cramerdb

**cramerdb** is an R package for interacting with the CramerDB API. It provides simple functions to explore endpoints, fetch data into data frames (tibbles), and push data back to the database.

## Installation

```r
# One-time: install pak if you don't have it
options(pkgType = "binary")
install.packages("pak", type = "binary")

# Install cramerdb from GitHub
pak::pak("fishsciences/CramerDb_R")

# Recommended: lets cramerdb remember your API token between sessions
install.packages("keyring")

# Load the package
library(cramerdb)
```

`keyring` is optional and is **not** installed automatically. Without it you'll need to run `set_token()` in every new R session. See [Where your token is stored](#where-your-token-is-stored).

## Quick Start

```r
# 1. Set your authentication token
set_token("your_api_token_here")

# 2. Quick health check before running operations
test_connection()

# 3. Explore available endpoints
endpoints()
endpoints("seine")

# 4. Fetch data
seine_events <- fetch("seine/event/")
seine_hauls <- fetch("seine/haul/")

# 5. Push data back
create("seine/event/", new_events)
update("seine/event/", updated_events)
upsert("seine/event/", new_or_updated_events)
```

---

## Authentication

### Set Your Token

Get your API token from the CramerDB web interface ([https://internal.cramerdb.com/account](https://internal.cramerdb.com/account)), then:

```r
set_token("YOUR-API-TOKEN")
```

You only need to do this once per computer if `keyring` is installed. After that, every cramerdb function finds the token on its own, so you never pass it to individual calls.

### Where your token is stored

`set_token()` always keeps the token in memory for the current R session. If the [`keyring`](https://cran.r-project.org/package=keyring) package is installed, it also saves the token in your operating system's password store:

| OS | Password store |
|----|----------------|
| Windows | Credential Manager |
| macOS | Keychain |
| Linux | Secret Service (e.g. GNOME Keyring) |

That copy survives restarting R and rebooting, which is why you only set it once. It's saved under the service name `cramerdb` (username `api_token`). The OS protects it with your login, so it isn't sitting in a plain-text file or your `.Rhistory`. It is still readable by anyone who can log in as you.

| Situation | What `set_token("...")` does |
|-----------|------------------------------|
| `keyring` installed | Saves to the password store and the current session. Prints "Token stored securely in system keyring". |
| `keyring` not installed | Current session only. Prints a note suggesting `install.packages("keyring")`. |
| `keyring` installed but the password store can't be reached (e.g. Linux with no Secret Service running) | Current session only, with a warning. |
| `set_token("...", persist = FALSE)` | Current session only. Nothing is written to the password store. |

When a function needs a token, it checks these places in order and uses the first one it finds:

1. The current session (set by `set_token()` in this session)
2. The OS password store via `keyring` (saved by `set_token()` in an earlier session)
3. The `CRAMERDB_TOKEN` environment variable

The environment variable is handy for scheduled scripts or servers where there's no password store. Add a line like this to your `~/.Renviron`:

```
CRAMERDB_TOKEN=YOUR-API-TOKEN
```

### Changing or Removing Your Token

```r
set_token("NEW-TOKEN")   # overwrites the saved token
clear_token()            # removes it from the session and the password store
```

`clear_token()` does not unset `CRAMERDB_TOKEN`. If you set that variable, remove it from `.Renviron` yourself.

### Connection Testing

Verify authentication:

```r
test_connection()
```

### Retrieve Your Token

To see which token is in use (for debugging; avoid running this where others can see your screen or logs):

```r
get_token()
# [1] "YOUR-API-TOKEN"
```

---

## Exploring Endpoints

### List Available Endpoints

The `endpoints()` function helps you navigate the API structure:

```r
# List top-level endpoints
endpoints()
# Available endpoints at https://api.cramerdb.com/rest/:
#   biology              https://api.cramerdb.com/rest/biology/
#   core                 https://api.cramerdb.com/rest/core/
#   habitatbreak         https://api.cramerdb.com/rest/habitatbreak/
#   lab                  https://api.cramerdb.com/rest/lab/
#   logger               https://api.cramerdb.com/rest/logger/
#   permitting           https://api.cramerdb.com/rest/permitting/
#   seine                https://api.cramerdb.com/rest/seine/
#   snorkel              https://api.cramerdb.com/rest/snorkel/
#   stranding            https://api.cramerdb.com/rest/stranding/
#   tagging              https://api.cramerdb.com/rest/tagging/
#   veg-rec              https://api.cramerdb.com/rest/veg-rec/

# Drill down into specific sections
endpoints("seine")
# Available endpoints at https://api.cramerdb.com/rest/seine/:
#   event                https://api.cramerdb.com/rest/seine/event/
#   haul                 https://api.cramerdb.com/rest/seine/haul/
#   net                  https://api.cramerdb.com/rest/seine/net/
#   sample               https://api.cramerdb.com/rest/seine/sample/

endpoints("biology")
endpoints("lab")
```

### Discover Fields

Use `fields()` to see what columns an endpoint returns:

```r
fields("seine/event/")
# Fields at https://api.cramerdb.com/rest/seine/event/:
#   id                        string
#   project                   field (required)
#   survey                    field (required)
#   subsite                   field
#   event_date                date (required)
#   ...
```

### Look Up Coded Values

Some fields store a number instead of text (e.g. `size_class = 3`). Fields marked
`[choices]` in `fields()` output have a fixed list of codes; use `choices()` to see
what each one means:

```r
choices("macro/macroinvertebrates/")
# Choices at https://api.cramerdb.com/rest/macro/macroinvertebrates/
# ------------------------------------------------------------------
# lifestage
#   0  Larva
#   1  Pupa
#   2  Adult
#   3  Non-insect
# size_class
#   1  < 2 mm
#   2  2-7 mm
#   ...

# One field only; the result is a lookup table (field, value, label)
sizes <- choices("macro/macroinvertebrates/", field = "size_class")
```

---

## Fetching Data (Pull)

The `fetch()` function retrieves data from the API and converts it into a tibble (data frame).

### Basic Fetch

Use relative paths (automatically prepends `https://api.cramerdb.com/rest/`):

```r
# Fetch seine events
events <- fetch("seine/event/")

# Fetch seine hauls
hauls <- fetch("seine/haul/")

# Fetch biology data
fish <- fetch("biology/fish/")

# Fetch lab samples
samples <- fetch("lab/sample/")
```

### Fetch with Full URLs

You can still use full URLs if needed:

```r
events <- fetch("https://api.cramerdb.com/rest/seine/event/")
```

### Filtering with `query`

Pass Django ORM-style filters as a named list via the `query` parameter. Vectors are automatically collapsed to comma-separated values for `__in` lookups:

```r
# Simple equality filter
fetch("seine/event/", query = list(project = "Hallwood"))

# __in filter — pass a character vector, gets collapsed to CSV automatically
fetch("seine/event/", query = list(
  survey__in = c("7E4E2377-EB55-4D20-AD87-E591B54CD5D2",
                 "917caaf9-f402-40d7-a609-b000acb9ac4f")
))

# Multiple filters combined
fetch("seine/event/", query = list(
  project   = "Hallwood",
  year__gte = 2020
))
```

Common Django lookup suffixes: `__in`, `__exact`, `__gte`, `__lte`, `__icontains`

### Raw values vs. labels

By default `fetch()` returns raw stored values: related fields like `species` come back as the UUID (join to `fetch("core/species/")`), and choice fields come back as their stored value. Pass `labels = TRUE` to get readable labels instead (e.g., species common name, choice display text):

```r
fish <- fetch("snorkel/fish/")                  # species = "4be92a7b-..."
fish <- fetch("snorkel/fish/", labels = TRUE)   # species = "California Roach"
```

### GeoJSON Endpoints

Endpoints that return GeoJSON are flattened into the same kind of plain tibble: each feature's `properties` become columns and its `id` comes first. Geometry is not returned.

```r
sites <- fetch("core/site/")
```

### Pagination

The `fetch()` function automatically handles pagination, fetching all pages and combining them into a single data frame:

```r
# Fetches all pages automatically
all_events <- fetch("seine/event/")
```

---

## Pushing Data (Create/Update)

### Create New Records

Use `create()` to add new records via POST:

```r
# Create a data frame with new records
new_events <- data.frame(
  event_date = c("2025-01-15", "2025-01-16"),
  location = c("Site A", "Site B"),
  notes = c("Morning survey", "Evening survey")
)

# Push to the API
create("seine/event/", new_events)
```

### Update Existing Records

Use `update()` to modify existing records via PATCH. Requires an `id` column:

```r
# Fetch existing data
events <- fetch("seine/event/")

# Modify some records
events$notes[1] <- "Updated notes"

# Push updates back
update("seine/event/", events)
```

### Upsert (Create or Update)

Use `upsert()` to update records if they exist (based on `id`), or create them if they don't:

```r
# Mix of existing and new records
mixed_events <- data.frame(
  id = c(1, 2, NA, NA),  # IDs 1,2 exist; NA will create new
  event_date = c("2025-01-15", "2025-01-16", "2025-01-17", "2025-01-18"),
  notes = c("Updated", "Updated", "New", "New")
)

# Updates records 1 & 2, creates two new records
upsert("seine/event/", mixed_events)
```

### Failures

Each row is its own request. A row that fails is reported (with the server's error message) but doesn't stop the rest of the batch. `create()`, `update()` and `upsert()` invisibly return `TRUE` only if every row succeeded. `upsert()` only falls back to POST when the PATCH returns 404, so a server error never creates a duplicate record.

> sf objects with POINT geometries are still accepted by `create()`/`update()`/`upsert()` (sent as GeoJSON Features), but a plain data frame is the recommended input. Other geometry types raise an error.

---

## Advanced Features

### Dry-Run Mode

Preview what would be sent before actually sending it:

```r
# See what would be created without actually sending
create("seine/event/", new_events, dry_run = TRUE)

# Works with update() and upsert() too
update("seine/event/", events, dry_run = TRUE)
upsert("seine/event/", events, dry_run = TRUE)
```

---

## Advanced Options

### Package Options

Set these once per session (or in your `.Rprofile`):

| Option | Default | Effect |
|--------|---------|--------|
| `cramerdb.base_url` | `"https://api.cramerdb.com/rest/"` | API root used by every function |
| `cramerdb.verbose` | `interactive()` | Progress output for fetches and writes |
| `cramerdb.max_active` | `8` | Concurrent requests during create/update/upsert |
| `cramerdb.max_tries` | `3` | Attempts for GET/PATCH on HTTP 429/503 (POST is never retried) |
| `cramerdb.check_updates` | `TRUE` | Check GitHub for a newer version on `library(cramerdb)` (interactive sessions only) |

```r
options(cramerdb.base_url = "https://staging.example.com/rest/", cramerdb.max_active = 4)
```

### Custom Base URL

Every function also takes a `base_url` argument for one-off calls:

```r
fetch("seine/event/", base_url = "https://api.cramerdb.com/rest/")
```

### Custom ID Column

By default, CRUD operations use the `id` column. To use a different column:

```r
update("seine/event/", events, id_col = "event_id")
upsert("seine/event/", events, id_col = "event_id")
```

### Manual Headers

Override the stored token with custom headers:

```r
custom_headers <- list(Authorization = "Token different_token_here")
fetch("seine/event/", headers = custom_headers)
create("seine/event/", data, headers = custom_headers)
```

### Chunk Size for Batch Operations

Rows are sent in chunks (default: 200). Within a chunk, up to `cramerdb.max_active` requests run concurrently; progress is reported after each chunk.

```r
# Report progress every 50 records
create("seine/event/", large_dataset, chunk_size = 50)
```

---

## Complete Workflow Example

```r
library(cramerdb)
library(dplyr)

# 1. Authenticate
set_token("your_token_here")
whoami()

# 2. Explore the API
endpoints()
endpoints("seine")

# 3. Discover fields for an endpoint
fields("seine/event/")

# 4. Fetch existing data (optionally filtered)
seine_events <- fetch("seine/event/")
seine_events_hw <- fetch("seine/event/", query = list(project = "Hallwood"))
seine_hauls <- fetch("seine/haul/")

# 5. Analyze/modify data
seine_events <- seine_events %>%
  filter(event_date > "2024-01-01") %>%
  mutate(notes = paste(notes, "- Reviewed"))

# 6. Update records
update("seine/event/", seine_events)

# 7. Create new records
new_hauls <- data.frame(
  event_id = 123,
  haul_number = c(1, 2, 3),
  start_time = c("08:00", "10:00", "12:00")
)

create("seine/haul/", new_hauls)

# 8. Verify changes
updated_events <- fetch("seine/event/")
```

---

## Function Reference

### Core Functions

| Function | Description |
|----------|-------------|
| `fetch(url)` | Fetch data into a tibble |
| `create(url, data)` | Create new records (POST) |
| `update(url, data)` | Update existing records (PATCH) |
| `upsert(url, data)` | Create or update records |

### Authentication

| Function | Description |
|----------|-------------|
| `set_token(token)` | Store API token (also saved to the OS password store if `keyring` is installed) |
| `get_token()` | Return the token in use (session → password store → `CRAMERDB_TOKEN`) |
| `clear_token()` | Remove token from the session and the password store |
| `whoami()` | Check authentication status |

### Discovery & Navigation

| Function | Description |
|----------|-------------|
| `endpoints(path)` | List available API endpoints |
| `fields(path)` | List field names at an endpoint |
| `choices(path, field)` | Show what coded values in choice fields mean |
| `test_connection()` | Test API connectivity and authentication |

---

## Troubleshooting

### "Unexpected content type text/html"

This error occurs when not authenticated. Make sure to:
1. Set your token: `set_token("your_token")`
2. Verify authentication: `whoami()`

### "Failed to parse URL: Bad scheme"

Make sure to reload the package after installation:
```r
devtools::load_all()  # if developing
# or
library(cramerdb)  # after restarting R
```

### "HTTP 401 Unauthorized"

Your token may be invalid or expired. Get a new token from the CramerDB web interface and set it again:
```r
set_token("new_token_here")
```

---

## Development

Docs and `NAMESPACE` are generated from the roxygen comments in `R/`; don't edit `man/` or `NAMESPACE` by hand.

```r
devtools::document()   # regenerate man/ and NAMESPACE
devtools::test()       # offline test suite (HTTP is mocked; no token needed)
devtools::check()      # full R CMD check
```

`tests/testthat/test-live.R` checks that `fetch()` doesn't lose anything. It downloads real endpoints and compares every record and field in the raw JSON with the resulting tibble. It also checks the row count against the API's `count` and looks for duplicate ids across pages. It only reads data, needs your token, and is skipped unless you turn it on:

```r
Sys.setenv(CRAMERDB_LIVE = "true")                    # a handful of representative endpoints
Sys.setenv(CRAMERDB_LIVE_ENDPOINTS = "seine/event/")  # or specific ones (comma-separated)
Sys.setenv(CRAMERDB_LIVE_ENDPOINTS = "all",           # or every endpoint up to a size cap
           CRAMERDB_LIVE_MAX = "5000")
devtools::test(filter = "live")
```

Code layout:

| File | Contents |
|------|----------|
| `R/utils.R` | URL building, options, progress output |
| `R/http.R` | Shared request builder, retries, parallel writes |
| `R/auth.R` | Token storage (`set_token`, `get_token`, `clear_token`) |
| `R/fetch.R` | `fetch()`, pagination, JSON/GeoJSON → tibble |
| `R/crud.R` | `create()`, `update()`, `upsert()` |
| `R/discover.R` | `endpoints()`, `whoami()`, `fields()`, `choices()`, `test_connection()` |
| `R/zzz.R` | Startup message and update check |
