# SeismoScope — Multi-year USGS earthquake explorer

An extension of the existing SeismoScope R Shiny dashboard, preserving its
site selection, OpenStreetMap view, magnitude and depth encoding, engineering
summary, historical plots, event inventory and CSV export.

## New data options

- Original 2023 course snapshot, using the existing catalog.rds where available.
- All calendar years from 2015 to 2024, 1900 to today, last 30 days, or custom dates.
- Earliest matching event available from USGS (search begins in year 1000).
- Magnitude thresholds from M 2.5 to M 9.5, with the original M 5.0 default.
- Site radius of 25–5,000 km, or worldwide catalogue search.
- Month and focal-depth filtering after retrieval.
- Annual and monthly distributions and direct links to official event records.

The source is the USGS Earthquake Catalog API (not a live streaming or
prediction service). Older and smaller events are not uniformly recorded
and the catalogue can be revised. The app queries dates through the current
UTC day. A search exceeding 150,000 events must be narrowed. If there are
more than 10,000 filtered events the map shows the largest 10,000 with an
explicit notice; the full filtered records remain in tables and downloads.
If any API query fails the app withholds partial data rather than labeling
them complete.

## Update the existing public link

1. Back up the current GitHub repository or note its current commit
   (ea7c0bf, the last verified public commit on the original main branch).
2. Replace **only app.R** in the existing MynulChowdhury/SeismoScope
   repository with the supplied app.R. Keep catalog.rds and manifest.json.
   All imported packages were already used in the original app.
3. Commit the change, then redeploy the **existing** SeismoScope content on
   Posit Connect Cloud from that repository and branch. Do not create a new
   content item if you intend to retain the original public URL.
4. Confirm build and launch logs, and test in a signed-out/incognito window.
   Keep the 2023 snapshot as the default for the course submission.
5. Select a new date range, enter coordinates or click the map, click Search
   USGS Catalogue, then check the summary, map and CSV.

Public URL to preserve:
https://mynulchowdhury-seismoscope.share.connect.posit.cloud/

## Verification checklist

- 2023 Tokyo (35.68, 139.69), 600 km, minimum magnitude 5.0: compare the
  legacy snapshot against the old dashboard, including count and nearest distance.
- February 6, 2023, Kahramanmaras (37.5753, 36.9228), 400 km, M5+:
  verify the major earthquakes against official USGS records.
- 2015–2024 for the same site: check earliest and latest UTC dates and
  uniqueness of Event_ID in the CSV.
- Test Lafayette (30.2241, -92.0198), a restrictive search and a search
  with no matching records. Empty output must not imply zero seismic hazard.
- Click a map location; new site/radius/date changes must hide stale results
  until Search USGS Catalogue is clicked.
- Test the month/depth filters, export, date boundaries and public access.
- Test a failure of the USGS service and confirm no partial records are shown.

Optional local tests: place catalog.rds alongside app.R (if available).
Open app.R in RStudio and select Run App. Run Rscript TESTS.R in the
folder for the included tests, or set RUN_LIVE_USGS=true for the live API test.
The supplied revision was statically inspected; R and the deployed host
were not available for executing these tests in the preparation environment.

## Engineering use

The app is a preliminary historical seismicity screening and research aid.
It does not estimate probabilistic hazard, recurrence, site-specific
ground motion, design spectra, liquefaction risk or infrastructure damage.
Consult appropriate hazard products, geotechnical evidence and
design standards for physical interventions and engineering decisions.

Source: https://earthquake.usgs.gov/fdsnws/event/1/
