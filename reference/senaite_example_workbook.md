# An example laboratory workbook

A full teaching-hospital metadata set as a workbook: a named list of
data frames, one per sheet, with realistic values. It exercises the
registry and the workbook engine and is the basis of the shipped example
file. Use
[`senaite_write_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_write_example_workbook.md)
to save it, then edit the copy.

## Usage

``` r
senaite_example_workbook()
```

## Value

A named list of data frames (the workbook).

## Details

The example is a coherent clinical laboratory distilled from a real
SENAITE export: 7 departments, 16 sample types, 30 methods, 180 analysis
services across 86 categories, analysis specs, profiles and sample
templates, WHONET-coded antibiotics, all eight WHO GLASS surveillance
pathogens with CLSI M100 training-subset breakpoints and matching AST
panels, plus the supporting setup types and the settings an import
needs. People and the institution are pseudonymised; roles and the
laboratory structure are kept.

Services whose tests map to LOINC carry the code at the end of their
description (`... | LOINC: 2345-7`): a documented convention, not a
SENAITE field. The keyword-to-code table ships as
`system.file("extdata", "loinc-mapping.csv", package = "sen8r")` (LOINC
code, long common name and canonical UCUM unit). The mapping is a
partial training subset — verify codes against the current LOINC release
before clinical use.

The data ships as one CSV per sheet under `inst/extdata/example-lab/`;
`data-raw/build-example-lab.R` regenerates them from a legacy export.

## See also

[`senaite_write_example_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_write_example_workbook.md),
[`senaite_check_workbook()`](https://prcleary.github.io/sen8r/reference/senaite_check_workbook.md)

## Examples

``` r
wb <- senaite_example_workbook()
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
nrow(wb$AnalysisServices)
#> [1] 180
```
