Mousebarn R Package
===================

This package provides function to fetch data from the University of Zurich
mousebarn into dataframes in R.

The mousebarn itself is a database running as an external service,  It is
accessible only with an account and API key.  For this, please contact the
team at the University of Zurich.

Getting Access
--------------

You will need an account with which to create your own API key to access the
database.  Contact the mousebarn application administrator at UZH to get an account.
One you have the account, 

1. Go to ``https://ieu-clom.bioc.uzh.ch/api``
2. Log in
3. Click on *Manage your account*
4. Click on *Manage your API keys
5. Click on *Create key*
6. Enter a name and press *Create Key*
7. Copy the key to the clipboard, which you can do by clicking on the copy button to the right of it.

Make sure you save the key somewhere.  If you forget it, you will have to create a new one.  The key
will expire after one year, after which you will have to make a new one.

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

apikey <- "<API key you got from above>"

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

Switching Database
------------------

By default, the function connect to the Mousebarn database at ``https://ieu-clom.bioc.uzh.ch/api``.  
You can use the Irchelbarn database, ``https://ieu-clom.bioc.uzh.ch/irchelbarn/api``, instead
by passing it in the variable ``base_url``, eg

```r
apikey <- "<API key you got from above>"

meetings <- get_meetings(apikey, "2025-02-27", "2025-02-28", box = c(40,44), base_url="https://ieu-clom.bioc.uzh.ch/irchelbarn/api")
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
