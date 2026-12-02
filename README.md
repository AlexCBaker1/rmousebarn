Mousebarn R Package
===================

This package provides function to fetch data from the University of Zurich
mousebarn into dataframes in R.

The mousebarn itself is a database running as an external service,  It is
accessible only with an account and API key.  For this, please contact the
team at the University of Zurich.

Example Usage
-------------

Install the package fron CRAN:

```r
install.packages("mousebarn")
```

or from GitHub

```r
pak::pak("alexcbaker1/rmousebarn")
```

Usage:

```r
library(mousebarn)

apikey <- "<My API key for the database>"

# obtain all meetings between mice from 27 to 28 Feb 2025 inclusive
meetings <- get_meetings(apikey, "2025-02-27", "2025-02-28")
```

Filtering
---------

Fetches can be filtered by box number and/or transponder, for example

```r
# only return meetings that occurred in boxes 40 or 44
meetings <- get_meetings(apikey, "2025-02-27", "2025-02-28", box = c(40,44))
```

List of Fuctions
----------------

The following functions are provided. For usage details, see their help
pages within R.

* get_readings
* get_reading
* get_events
* get_event
* get_stays
* get_stay
* get_meetings
* get_meeting
* get_mouseactivity
* get_boxactivity

Getting Help
------------

You can use R's `help()` to get help on any of the above functions, eg

```r
help(get_meetings)
```

Contributing
------------

To contribute to the source code in this package, in addition to the 
dependencies listed in the DESCRIPTION file, we recommend the following
R packages be installed.  The project uses renv.
   
* languageserver
* jgd
* httpgd
* vscDebugger
* devtools
* testthat

Author
------

Alexander Baker
