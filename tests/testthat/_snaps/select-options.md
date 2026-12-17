# kssl() refuses names, functions and values it cannot store, all at once, before anything is resolved

    Code
      kssl(oc = 7, missing_carbonat = "zero", mean(oc) > 2, oc < nope, grepl("^A",
        master_horizon))
    Condition
      Error in `kssl()`:
      ! The options failed 5 checks.
      x `oc = 7` is named, and a filter is a condition: did you mean `oc == 7`?
      x `kssl()` has no argument `missing_carbonat`; its filters are conditions, without names
      x In `oc < nope`, `nope` is neither a column of the "kssl" library nor a variable. Its columns: sample_id, upper_depth_cm, lower_depth_cm, longitude, latitude, county_longitude, county_latitude, soil_order, great_group, master_horizon, texture_class, observation_year, project, site_id, layer_id, clay, sand, silt, total_carbon, oc, carbonate, total_nitrogen, ph, cec, calcium, magnesium, potassium, sodium, iron_total, aluminum_total
      x In `mean(oc) > 2`, `mean(oc)` uses `mean()`, which a filter can't; it can use <, <=, >, >=, ==, !=, %in%, between(), is.na(), &, |, ! and parentheses
      x `grepl("^A", master_horizon)` uses `grepl()`, which a filter can't; it can use <, <=, >, >=, ==, !=, %in%, between(), is.na(), &, |, ! and parentheses

---

    Code
      kssl(oc < NA, oc < Sys.Date(), .data$zzz > 1, oc < c(1, 2), oc + clay > 3)
    Condition
      Error in `kssl()`:
      ! The options failed 5 checks.
      x In `oc < NA`, `NA` holds a missing value; a filter compares with values, and `is.na()` keeps or drops the missing ones
      x In `oc < Sys.Date()`, `Sys.Date()` is a <Date> object, not numbers or text
      x In `.data$zzz > 1`, `.data$zzz` names no column of the "kssl" library. Its columns: sample_id, upper_depth_cm, lower_depth_cm, longitude, latitude, county_longitude, county_latitude, soil_order, great_group, master_horizon, texture_class, observation_year, project, site_id, layer_id, clay, sand, silt, total_carbon, oc, carbonate, total_nitrogen, ph, cec, calcium, magnesium, potassium, sodium, iron_total, aluminum_total
      x `oc < c(1, 2)` compares with 2 values; a comparison takes one, and `%in%` several
      x In `oc + clay > 3`, `oc + clay` uses `+`, which a filter can't; it can use <, <=, >, >=, ==, !=, %in%, between(), is.na(), &, |, ! and parentheses

---

    Code
      kssl(oc, layer_id == 25001, oc < "7", "A" %in% master_horizon, between(oc, 1))
    Condition
      Error in `kssl()`:
      ! The options failed 5 checks.
      x `oc` is not a condition: a filter compares a column with a value, as in `oc < 7`, or uses `%in%`, `between()` or `is.na()` on a column, joined by `&`, `|` and `!`
      x `layer_id == 25001` compares layer_id, which holds text, with a number; write the value in quotes
      x `oc < "7"` compares oc, which holds numbers, with text; write the value as a number
      x `"A" %in% master_horizon` must be written `column %in% values`
      x `between(oc, 1)` must be written `between(column, low, high)`

---

    Code
      kssl(TRUE, missing_carbonate = "yes")
    Condition
      Error in `kssl()`:
      ! The options failed 2 checks.
      x `TRUE` names no column of the "kssl" library; a filter is a condition on its columns
      x `missing_carbonate` must be "na" or "zero", not "yes"

# the checker refuses an object edited or built by hand, as the door will

    Code
      writeLines(check_library_options(edited))
    Output
      `zz < 3` names zz, which is not a column of the "kssl" library
      In `oc < log(2)`, `log(2)` uses `log()`, which a filter can't; it can use <, <=, >, >=, ==, !=, %in%, between(), is.na(), &, |, ! and parentheses
      `7` is not a condition: a filter compares a column with a value, as in `oc < 7`, or uses `%in%`, `between()` or `is.na()` on a column, joined by `&`, `|` and `!`
      `~oc < 3` uses `~`, which a filter can't; it can use <, <=, >, >=, ==, !=, %in%, between(), is.na(), &, |, ! and parentheses
      `between(oc, clay, 3)` must be written `between(column, low, high)`

# print() shows the library, each filter as stored and the carbonate setting

    Code
      print(kssl(oc < limit, master_horizon %in% c("A", "B"), missing_carbonate = "zero"))
    Output
      <horizons_library_options>
        library: kssl v1.2
        filters: oc < 7
                 master_horizon %in% c("A", "B")
        missing_carbonate: zero

---

    Code
      print(kssl())
    Output
      <horizons_library_options>
        library: kssl v1.2
        filters: none
        missing_carbonate: na

