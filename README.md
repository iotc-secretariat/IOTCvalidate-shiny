# IOTC Form 3DA validator

Run from the repository root with IOTCvalidate, shiny, DT, zip and form.validation installed.

```r
shiny::runApp(".")
```

Validate checks an Excel workbook and displays the package report.
Extract also exports event and catch tables. Uploads are limited to 64 MB.
The app removes its report directory at the end of each session.
Keep submitted workbooks and reports out of version control.

The speed_card.R helper adapts older package reports. It leaves native speed cards unchanged.
