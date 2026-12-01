# RBiologer package

RBiologer is, as you probably know, an official R package for Biologer. It is used to download data from multiple Biologer servers using your user token. It also contains various functions that we use for simple statistical analysis and data overview.

## Geting started

### Part 1: Install RBiologer R package

You need devtools to install RBiologer from GitHub. Once installed, just load it the standard way using `library(RBiologer)`.

```
install.packages("pak")
pak::pak("Biologer/RBiologer")
library(RBiologer)
```

### Part 2: Log in to Biologer Server(s)

Use simple `biologer_login()` function to logg into the biologer server(s). For each server, you would need an user token that could be obtained through the web browser from User > Preferences > API Tokens > Generate token (or by typing https://biologer.DOMAIN/preferences/token; where domain is rs, hr, ba or me).

```
biologer_login("rs", "YOUR SECRET TOKEN")
```

### Part 3: Get the species data from Biologer

After successfull login, you can just use the function `open_data()` that will automatically download data calling helper function `get_biologer_data()` and gave you the result as data.table. This is a relativelly simple code that you can use to get your first data:

```
my_dataset <- as.data.frame(open_data())
```

## Using the data

The data gathered through the `open_data()` is provided in standard DarwinCore notation and accessible by other RBiologer functions. You can use the following functions for data processing, which works on all individual observations.

* `points_in_polygon(polygon = area.sf)` allows you to select only the data found in certain area (i.e. your study region).
* `species_within_polygon(polygon = area.sf, country = "rs")` lists the species recorded within certain area with their threat and conservation status and returns the data from the area and optionally from the regional buffer.
* `filter_data_by_license()` returns only the publically available data according to the license choosen by the uses. Use this if you are an admin or editor before sharing the data to the world.

If you are interested in obtaining Time Counts data use the `open_timed_counts()` function instead.