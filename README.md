# RBiologer package

RBiologer is, as you probably know, an official R package for Biologer. It is used to download data from multiple Biologer servers using your user token. It also contains various functions that we use for simple statistical analysis and data overview.

## Getting started

### Part 1: Install RBiologer R package

You need devtools to install RBiologer from GitHub. Once installed, just load it the standard way using `library(RBiologer)`.

```
install.packages("pak")
pak::pak("Biologer/RBiologer")
library(RBiologer)
```

### Part 2: Log in to Biologer Server(s)

Use the simple `biologer_login()` function to log in to the Biologer server(s). For each server, you would need a user token that could be obtained through the web browser from User > Preferences > API Tokens > Generate token (or by typing https://biologer.DOMAIN/preferences/token; where domain is rs, hr, ba or me).

```
biologer_login("rs", "YOUR SECRET TOKEN")
```

### Part 3: Get the species data from Biologer

After a successful login, you can just use the function `open_data()`, which will automatically download data by calling the helper function `get_biologer_data()` and give you the result as a data.table. This is a relatively simple piece of code that you can use to get your first data:

```
my_dataset <- as.data.frame(open_data())
```

## Using the data

The data gathered through the `open_data()` is provided in standard DarwinCore notation and accessible by other RBiologer functions. You can use the following functions for data processing, which works on all individual observations.

* `points_in_polygon(polygon = area.sf)` allows you to select only the data found in a certain area (i.e. your study region).
* `species_within_polygon(polygon = area.sf, country = "rs")` lists the species recorded within a certain area with their threat and conservation status and returns the data from the area and optionally from the regional buffer.
* `filter_data_by_license()` returns only the publicly available data according to the license chosen by the user. Use this if you are an admin or editor before sharing the data to the world.
* `get_admin_regions(country = "hr", level = 3)` downloads sub-national administrative boundaries (županije, statistical regions, districts...) for any of the four Biologer countries from the Eurostat GISCO service.
* `get_grid(country = "hr", cell_km = 10)` generates a regular square grid (1×1 km, 10×10 km or any other cell size) clipped to a country border, with EEA-style cell codes.

If you are interested in obtaining Time Counts data, use the `open_timed_counts()` function instead.