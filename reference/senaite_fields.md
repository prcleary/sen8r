# Describe the writable fields of a SENAITE type

Returns one row per workbook field of a writable type, in sheet order:
the column name, the API write/read keys, the field kind, whether it is
required or updatable, its reference target and match field, allowed
choices, and help text. Child-table fields are included with their child
sheet. This is the source of the field tables in the help pages and
vignettes.

## Usage

``` r
senaite_fields(type)
```

## Arguments

- type:

  A registry type (endpoint, portal type or plural name).

## Value

A data.table, or a zero-row table if the type is not writable.

## Details

Rows are in workbook-sheet order. `kind` is the write method family
(`text`, `number`, `boolean`, `date`, `choice`, `ref`, `refs`,
`address`, `child`, ...); `to`/`match` describe a reference target;
`choices` is the allowed vocabulary; and `child_sheet` names the
separate sheet for a child table. Use these columns to build a workbook
or to check a column name before an import.

## Examples

``` r
senaite_fields("department")
#>           column         write          read   kind required updatable
#>           <char>        <char>        <char> <char>   <lgcl>    <lgcl>
#> 1:         title         title         title   text     TRUE      TRUE
#> 2: department_id department_id department_id   text     TRUE     FALSE
#> 3:       manager       manager       manager    ref     TRUE      TRUE
#> 4:   description   description   description   text    FALSE      TRUE
#>            to         match choices child_sheet
#>        <char>        <char>  <char>      <char>
#> 1:       <NA>          <NA>    <NA>        <NA>
#> 2:       <NA>          <NA>    <NA>        <NA>
#> 3: labcontact email_address    <NA>        <NA>
#> 4:       <NA>          <NA>    <NA>        <NA>
#>                                    help
#>                                  <char>
#> 1:                                     
#> 2: Unique department code (natural key)
#> 3:          Manager's lab-contact email
#> 4:                                     
senaite_fields("analysisservice")
#>                               column                         write
#>                               <char>                        <char>
#>  1:                            title                         title
#>  2:                          keyword                       Keyword
#>  3:                         category                      Category
#>  4:                       department                    Department
#>  5:                 point_of_capture                PointOfCapture
#>  6:                      result_type                    ResultType
#>  7:                             unit                          Unit
#>  8:                      short_title                    ShortTitle
#>  9:                   default_result                 DefaultResult
#> 10:                        precision                     Precision
#> 11:                         sort_key                       SortKey
#> 12:                            price                         Price
#> 13:                       bulk_price                     BulkPrice
#> 14:                              vat                           VAT
#> 15:                    commercial_id                  CommercialID
#> 16:                      protocol_id                    ProtocolID
#> 17:            lower_detection_limit           LowerDetectionLimit
#> 18:            upper_detection_limit           UpperDetectionLimit
#> 19:     exponential_format_precision    ExponentialFormatPrecision
#> 20: number_of_required_verifications NumberOfRequiredVerifications
#> 21:                       accredited                    Accredited
#> 22:              attachment_required            AttachmentRequired
#> 23:                           hidden                        Hidden
#> 24:                  scientific_name                ScientificName
#> 25:          manual_entry_of_results          ManualEntryOfResults
#> 26:      instrument_entry_of_results      InstrumentEntryOfResults
#> 27:     allow_manual_detection_limit     AllowManualDetectionLimit
#> 28:         allow_manual_uncertainty        AllowManualUncertainty
#> 29:       precision_from_uncertainty      PrecisionFromUncertainty
#> 30:                          remarks                       Remarks
#> 31:                      description                   description
#> 32:              duplicate_variation            DuplicateVariation
#> 33:                self_verification              SelfVerification
#> 34:    lower_limit_of_quantification    LowerLimitOfQuantification
#> 35:    upper_limit_of_quantification    UpperLimitOfQuantification
#> 36:         detection_limit_selector        DetectionLimitSelector
#> 37:           result_options_sorting          ResultOptionsSorting
#> 38:                           method                        Method
#> 39:                          methods                       Methods
#> 40:                       instrument                    Instrument
#> 41:                      instruments                   Instruments
#> 42:                 max_time_allowed                MaxTimeAllowed
#> 43:                 max_holding_time                MaxHoldingTime
#> 44:                     unit_choices                   UnitChoices
#> 45:                            value                         value
#> 46:                    uncertainties                 Uncertainties
#> 47:                    intercept_min                 intercept_min
#> 48:                    intercept_max                 intercept_max
#> 49:                       errorvalue                    errorvalue
#> 50:                   interim_fields                 InterimFields
#> 51:                          keyword                       keyword
#> 52:                            title                         title
#> 53:                            value                         value
#> 54:                          choices                       choices
#> 55:                      result_type                   result_type
#> 56:                           hidden                        hidden
#> 57:                      allow_empty                   allow_empty
#> 58:                             unit                          unit
#> 59:                           report                        report
#> 60:                             wide                          wide
#> 61:                       conditions                    Conditions
#> 62:                            title                         title
#> 63:                      description                   description
#> 64:                         required                      required
#> 65:                             type                          type
#> 66:                          choices                       choices
#> 67:                          default                       default
#> 68:                   result_options                 ResultOptions
#> 69:                     result_value                   ResultValue
#> 70:                      result_text                    ResultText
#>                               column                         write
#>                               <char>                        <char>
#>                              read     kind required updatable               to
#>                            <char>   <char>   <lgcl>    <lgcl>           <char>
#>  1:                         title     text     TRUE      TRUE             <NA>
#>  2:                       Keyword     text     TRUE     FALSE             <NA>
#>  3:                      Category      ref     TRUE      TRUE analysiscategory
#>  4:                    Department      ref    FALSE      TRUE       department
#>  5:                PointOfCapture   choice    FALSE      TRUE             <NA>
#>  6:                    ResultType   choice    FALSE      TRUE             <NA>
#>  7:                          Unit     text    FALSE      TRUE             <NA>
#>  8:                    ShortTitle     text    FALSE      TRUE             <NA>
#>  9:                 DefaultResult     text    FALSE      TRUE             <NA>
#> 10:                     Precision  integer    FALSE      TRUE             <NA>
#> 11:                       SortKey   number    FALSE      TRUE             <NA>
#> 12:                         Price   number    FALSE      TRUE             <NA>
#> 13:                     BulkPrice   number    FALSE      TRUE             <NA>
#> 14:                           VAT   number    FALSE      TRUE             <NA>
#> 15:                  CommercialID     text    FALSE      TRUE             <NA>
#> 16:                    ProtocolID     text    FALSE      TRUE             <NA>
#> 17:           LowerDetectionLimit     text    FALSE      TRUE             <NA>
#> 18:           UpperDetectionLimit     text    FALSE      TRUE             <NA>
#> 19:    ExponentialFormatPrecision  integer    FALSE      TRUE             <NA>
#> 20: NumberOfRequiredVerifications  integer    FALSE      TRUE             <NA>
#> 21:                    Accredited  boolean    FALSE      TRUE             <NA>
#> 22:            AttachmentRequired  boolean    FALSE      TRUE             <NA>
#> 23:                        Hidden  boolean    FALSE      TRUE             <NA>
#> 24:                ScientificName  boolean    FALSE      TRUE             <NA>
#> 25:          ManualEntryOfResults  boolean    FALSE      TRUE             <NA>
#> 26:      InstrumentEntryOfResults  boolean    FALSE      TRUE             <NA>
#> 27:     AllowManualDetectionLimit  boolean    FALSE      TRUE             <NA>
#> 28:        AllowManualUncertainty  boolean    FALSE      TRUE             <NA>
#> 29:      PrecisionFromUncertainty  boolean    FALSE      TRUE             <NA>
#> 30:                       Remarks     text    FALSE      TRUE             <NA>
#> 31:                   description     text    FALSE      TRUE             <NA>
#> 32:            DuplicateVariation   number    FALSE      TRUE             <NA>
#> 33:              SelfVerification  integer    FALSE      TRUE             <NA>
#> 34:    LowerLimitOfQuantification   number    FALSE      TRUE             <NA>
#> 35:    UpperLimitOfQuantification   number    FALSE      TRUE             <NA>
#> 36:        DetectionLimitSelector  boolean    FALSE      TRUE             <NA>
#> 37:          ResultOptionsSorting   choice    FALSE      TRUE             <NA>
#> 38:                        Method      ref    FALSE      TRUE           method
#> 39:                       Methods     refs    FALSE      TRUE           method
#> 40:                    Instrument      ref    FALSE      TRUE       instrument
#> 41:                   Instruments     refs    FALSE      TRUE       instrument
#> 42:                MaxTimeAllowed duration    FALSE      TRUE             <NA>
#> 43:                MaxHoldingTime duration    FALSE      TRUE             <NA>
#> 44:                   UnitChoices    child    FALSE      TRUE             <NA>
#> 45:                         value     text     TRUE      TRUE             <NA>
#> 46:                 Uncertainties    child    FALSE      TRUE             <NA>
#> 47:                 intercept_min     text     TRUE      TRUE             <NA>
#> 48:                 intercept_max     text     TRUE      TRUE             <NA>
#> 49:                    errorvalue     text     TRUE      TRUE             <NA>
#> 50:                 InterimFields    child    FALSE      TRUE             <NA>
#> 51:                       keyword     text     TRUE      TRUE             <NA>
#> 52:                         title     text     TRUE      TRUE             <NA>
#> 53:                         value     text    FALSE      TRUE             <NA>
#> 54:                       choices     list    FALSE      TRUE             <NA>
#> 55:                   result_type     text    FALSE      TRUE             <NA>
#> 56:                        hidden  boolean    FALSE      TRUE             <NA>
#> 57:                   allow_empty  boolean    FALSE      TRUE             <NA>
#> 58:                          unit     text    FALSE      TRUE             <NA>
#> 59:                        report  boolean    FALSE      TRUE             <NA>
#> 60:                          wide  boolean    FALSE      TRUE             <NA>
#> 61:                    Conditions    child    FALSE      TRUE             <NA>
#> 62:                         title     text     TRUE      TRUE             <NA>
#> 63:                   description     text    FALSE      TRUE             <NA>
#> 64:                      required  boolean    FALSE      TRUE             <NA>
#> 65:                          type     text    FALSE      TRUE             <NA>
#> 66:                       choices     list    FALSE      TRUE             <NA>
#> 67:                       default     text    FALSE      TRUE             <NA>
#> 68:                 ResultOptions    child    FALSE      TRUE             <NA>
#> 69:                   ResultValue     text     TRUE      TRUE             <NA>
#> 70:                    ResultText     text     TRUE      TRUE             <NA>
#>                              read     kind required updatable               to
#>                            <char>   <char>   <lgcl>    <lgcl>           <char>
#>      match
#>     <char>
#>  1:   <NA>
#>  2:   <NA>
#>  3:  title
#>  4:  title
#>  5:   <NA>
#>  6:   <NA>
#>  7:   <NA>
#>  8:   <NA>
#>  9:   <NA>
#> 10:   <NA>
#> 11:   <NA>
#> 12:   <NA>
#> 13:   <NA>
#> 14:   <NA>
#> 15:   <NA>
#> 16:   <NA>
#> 17:   <NA>
#> 18:   <NA>
#> 19:   <NA>
#> 20:   <NA>
#> 21:   <NA>
#> 22:   <NA>
#> 23:   <NA>
#> 24:   <NA>
#> 25:   <NA>
#> 26:   <NA>
#> 27:   <NA>
#> 28:   <NA>
#> 29:   <NA>
#> 30:   <NA>
#> 31:   <NA>
#> 32:   <NA>
#> 33:   <NA>
#> 34:   <NA>
#> 35:   <NA>
#> 36:   <NA>
#> 37:   <NA>
#> 38:  title
#> 39:  title
#> 40:  title
#> 41:  title
#> 42:   <NA>
#> 43:   <NA>
#> 44:   <NA>
#> 45:   <NA>
#> 46:   <NA>
#> 47:   <NA>
#> 48:   <NA>
#> 49:   <NA>
#> 50:   <NA>
#> 51:   <NA>
#> 52:   <NA>
#> 53:   <NA>
#> 54:   <NA>
#> 55:   <NA>
#> 56:   <NA>
#> 57:   <NA>
#> 58:   <NA>
#> 59:   <NA>
#> 60:   <NA>
#> 61:   <NA>
#> 62:   <NA>
#> 63:   <NA>
#> 64:   <NA>
#> 65:   <NA>
#> 66:   <NA>
#> 67:   <NA>
#> 68:   <NA>
#> 69:   <NA>
#> 70:   <NA>
#>      match
#>     <char>
#>                                                                                     choices
#>                                                                                      <char>
#>  1:                                                                                    <NA>
#>  2:                                                                                    <NA>
#>  3:                                                                                    <NA>
#>  4:                                                                                    <NA>
#>  5:                                                                                    <NA>
#>  6: numeric|string|text|select|multiselect|multiselect_duplicates|multichoice|date|datetime
#>  7:                                                                                    <NA>
#>  8:                                                                                    <NA>
#>  9:                                                                                    <NA>
#> 10:                                                                                    <NA>
#> 11:                                                                                    <NA>
#> 12:                                                                                    <NA>
#> 13:                                                                                    <NA>
#> 14:                                                                                    <NA>
#> 15:                                                                                    <NA>
#> 16:                                                                                    <NA>
#> 17:                                                                                    <NA>
#> 18:                                                                                    <NA>
#> 19:                                                                                    <NA>
#> 20:                                                                                    <NA>
#> 21:                                                                                    <NA>
#> 22:                                                                                    <NA>
#> 23:                                                                                    <NA>
#> 24:                                                                                    <NA>
#> 25:                                                                                    <NA>
#> 26:                                                                                    <NA>
#> 27:                                                                                    <NA>
#> 28:                                                                                    <NA>
#> 29:                                                                                    <NA>
#> 30:                                                                                    <NA>
#> 31:                                                                                    <NA>
#> 32:                                                                                    <NA>
#> 33:                                                                                    <NA>
#> 34:                                                                                    <NA>
#> 35:                                                                                    <NA>
#> 36:                                                                                    <NA>
#> 37:                         ResultValue-asc|ResultValue-desc|ResultText-asc|ResultText-desc
#> 38:                                                                                    <NA>
#> 39:                                                                                    <NA>
#> 40:                                                                                    <NA>
#> 41:                                                                                    <NA>
#> 42:                                                                                    <NA>
#> 43:                                                                                    <NA>
#> 44:                                                                                    <NA>
#> 45:                                                                                    <NA>
#> 46:                                                                                    <NA>
#> 47:                                                                                    <NA>
#> 48:                                                                                    <NA>
#> 49:                                                                                    <NA>
#> 50:                                                                                    <NA>
#> 51:                                                                                    <NA>
#> 52:                                                                                    <NA>
#> 53:                                                                                    <NA>
#> 54:                                                                                    <NA>
#> 55:                                                                                    <NA>
#> 56:                                                                                    <NA>
#> 57:                                                                                    <NA>
#> 58:                                                                                    <NA>
#> 59:                                                                                    <NA>
#> 60:                                                                                    <NA>
#> 61:                                                                                    <NA>
#> 62:                                                                                    <NA>
#> 63:                                                                                    <NA>
#> 64:                                                                                    <NA>
#> 65:                                                                                    <NA>
#> 66:                                                                                    <NA>
#> 67:                                                                                    <NA>
#> 68:                                                                                    <NA>
#> 69:                                                                                    <NA>
#> 70:                                                                                    <NA>
#>                                                                                     choices
#>                                                                                      <char>
#>       child_sheet
#>            <char>
#>  1:          <NA>
#>  2:          <NA>
#>  3:          <NA>
#>  4:          <NA>
#>  5:          <NA>
#>  6:          <NA>
#>  7:          <NA>
#>  8:          <NA>
#>  9:          <NA>
#> 10:          <NA>
#> 11:          <NA>
#> 12:          <NA>
#> 13:          <NA>
#> 14:          <NA>
#> 15:          <NA>
#> 16:          <NA>
#> 17:          <NA>
#> 18:          <NA>
#> 19:          <NA>
#> 20:          <NA>
#> 21:          <NA>
#> 22:          <NA>
#> 23:          <NA>
#> 24:          <NA>
#> 25:          <NA>
#> 26:          <NA>
#> 27:          <NA>
#> 28:          <NA>
#> 29:          <NA>
#> 30:          <NA>
#> 31:          <NA>
#> 32:          <NA>
#> 33:          <NA>
#> 34:          <NA>
#> 35:          <NA>
#> 36:          <NA>
#> 37:          <NA>
#> 38:          <NA>
#> 39:          <NA>
#> 40:          <NA>
#> 41:          <NA>
#> 42:          <NA>
#> 43:          <NA>
#> 44:          <NA>
#> 45:   UnitChoices
#> 46:          <NA>
#> 47: Uncertainties
#> 48: Uncertainties
#> 49: Uncertainties
#> 50:          <NA>
#> 51: InterimFields
#> 52: InterimFields
#> 53: InterimFields
#> 54: InterimFields
#> 55: InterimFields
#> 56: InterimFields
#> 57: InterimFields
#> 58: InterimFields
#> 59: InterimFields
#> 60: InterimFields
#> 61:          <NA>
#> 62:    Conditions
#> 63:    Conditions
#> 64:    Conditions
#> 65:    Conditions
#> 66:    Conditions
#> 67:    Conditions
#> 68:          <NA>
#> 69: ResultOptions
#> 70: ResultOptions
#>       child_sheet
#>            <char>
#>                                                                                                                                         help
#>                                                                                                                                       <char>
#>  1:                                                                                                                                         
#>  2:                                                                                                     Unique service keyword (natural key)
#>  3:                                                                                                                                         
#>  4:                                                                                                                                         
#>  5:                                                                                                                               lab or ast
#>  6:                                                                                          numeric, string, text, select, multiselect, ...
#>  7:                                                                                                                                         
#>  8:                                                                                                                                         
#>  9:                                                                                  Set after create (the create-time validator rejects it)
#> 10:                                                                                                                                         
#> 11:                                                                                                                                         
#> 12:                                                                                                                                e.g. 8.50
#> 13:                                                                                                                                         
#> 14:                                                                                                                         VAT % e.g. 20.00
#> 15:                                                                                                                                         
#> 16:                                                                                                                                         
#> 17:                                                                                                                                         
#> 18:                                                                                                                                         
#> 19:                                                                                                                                         
#> 20:                                                                                                                                         
#> 21:                                                                                                                                         
#> 22:                                                                                                                                         
#> 23:                                                                                                                                         
#> 24:                                                                                                                                         
#> 25:                                                                                                                                         
#> 26:                                                                                                                                         
#> 27:                                                                                                                                         
#> 28:                                                                                                                                         
#> 29:                                                                                                                                         
#> 30:                                                                                                                                         
#> 31:                                                                                         Description shown in listings and search results
#> 32:                                                                                                  Duplicate variation alert threshold (%)
#> 33:                                                                                                     -1 = system default, 0 = no, 1 = yes
#> 34:                                                                                                                                     LLOQ
#> 35:                                                                                                                                     ULOQ
#> 36:                                                                                       Display a detection-limit selector at result entry
#> 37:                                                                                              Order of predefined results at result entry
#> 38:                                                                                Default method title; include it in the available methods
#> 39:                                                                                                Available method titles, separated by ';'
#> 40:                                                                                                                 Default instrument title
#> 41:                                                                                            Available instrument titles, separated by ';'
#> 42:         Maximum turn-around time: list(days, hours, minutes) or a bare day count; workbook columns max_time_allowed_days/_hours/_minutes
#> 43: Maximum holding (stability) time: list(days, hours, minutes) or a bare day count; workbook columns max_holding_time_days/_hours/_minutes
#> 44:                                                                                                                                         
#> 45:                                                                                                                                         
#> 46:                                                                                                                                         
#> 47:                                                                                                                                         
#> 48:                                                                                                                                         
#> 49:                                                                                                   Uncertainty value, optionally with '%'
#> 50:                                                                                                                                         
#> 51:                                                                                                                                         
#> 52:                                                                                                                                         
#> 53:                                                                                                                                         
#> 54:                                                                                                          Choice labels, separated by ';'
#> 55:                                                                                                                                         
#> 56:                                                                                                                                         
#> 57:                                                                                                                                         
#> 58:                                                                                                                                         
#> 59:                                                                                                                                         
#> 60:                                                                                                                                         
#> 61:                                                                                                                                         
#> 62:                                                                                                                                         
#> 63:                                                                                                                                         
#> 64:                                                                                                                                         
#> 65:                                                                                                    boolean, string, ... as in the web UI
#> 66:                                                                                                          Choice labels, separated by ';'
#> 67:                                                                                                                                         
#> 68:                                                                                                                                         
#> 69:                                                                                                                                         
#> 70:                                                                                                                                         
#>                                                                                                                                         help
#>                                                                                                                                       <char>
```
