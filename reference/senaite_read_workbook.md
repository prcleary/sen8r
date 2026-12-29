# Read a setup workbook, keeping every column as text

Read a setup workbook, keeping every column as text

## Usage

``` r
senaite_read_workbook(path)
```

## Arguments

- path:

  Path to the .xlsx workbook.

## Value

A named list of data.frames (one per metadata sheet), each with a `.row`
column giving the Excel row number. A blank cell is an empty string, and
a row with no value in any cell is dropped. README and \_meta are
skipped.

## Details

Reading is deliberately conservative: every cell becomes text (so phone
numbers and postcodes keep leading zeros), `NA` becomes `""`, the `.row`
column keeps the Excel row number for error messages, and rows with no
value in any cell are dropped. README and `_meta` are not metadata and
are skipped.

## Examples

``` r
path <- system.file("extdata", "example-setup.xlsx", package = "sen8r")
wb <- senaite_read_workbook(path)
names(wb)
#>  [1] "Settings"                "Laboratory"             
#>  [3] "LabContacts"             "LabUsers"               
#>  [5] "Departments"             "LabContactDepartments"  
#>  [7] "Clients"                 "ClientContacts"         
#>  [9] "ContainerTypes"          "Preservations"          
#> [11] "Containers"              "SampleMatrices"         
#> [13] "SampleTypes"             "SamplePoints"           
#> [15] "Manufacturers"           "Suppliers"              
#> [17] "Methods"                 "InstrumentTypes"        
#> [19] "InstrumentLocations"     "AnalysisCategories"     
#> [21] "Instruments"             "AnalysisServices"       
#> [23] "AnalysisSpecs"           "AnalysisProfiles"       
#> [25] "SampleTemplates"         "SubGroups"              
#> [27] "SampleConditions"        "SamplingDeviations"     
#> [29] "AttachmentTypes"         "BatchLabels"            
#> [31] "Labels"                  "StorageLocations"       
#> [33] "LabProducts"             "EtiologicAgents"        
#> [35] "Diseases"                "Symptoms"               
#> [37] "InterpretationTemplates" "WorksheetTemplates"     
#> [39] "ReferenceDefinitions"    "AntibioticClasses"      
#> [41] "Antibiotics"             "MicroorganismCategories"
#> [43] "Microorganisms"          "BreakpointsTables"      
#> [45] "ASTPanels"               "UnitChoices"            
#> [47] "Uncertainties"           "InterimFields"          
#> [49] "Conditions"              "ResultOptions"          
#> [51] "SpecRanges"              "TemplateServices"       
#> [53] "TemplatePartitions"      "ReferenceResults"       
#> [55] "Breakpoints"            
```
