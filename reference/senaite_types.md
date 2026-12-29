# List the SENAITE types sen8r knows about

Returns one row per registry entity: its endpoint name, portal type,
plural getter name, catalog, add-on, and whether sen8r can write it.
Writable types also show their workbook sheet, natural key and
framework.

## Usage

``` r
senaite_types(writable_only = FALSE)
```

## Arguments

- writable_only:

  If `TRUE`, return only types sen8r can create/update.

## Value

A data.table ordered by the metadata creation order (writable types
first), then the read-only types.

## Details

The order is the workbook creation order, with writable types first; the
import uses the same order. A read-only type has no workbook sheet, but
its getter is still generated. Use
[`senaite_fields()`](https://prcleary.github.io/sen8r/reference/senaite_fields.md)
for the columns of one writable type.

## Examples

``` r
senaite_types()
#>                          type               portal_type
#>                        <char>                    <char>
#>  1:                laboratory                Laboratory
#>  2:                labcontact                LabContact
#>  3:                    client                    Client
#>  4:             containertype             ContainerType
#>  5:        samplepreservation        SamplePreservation
#>  6:              samplematrix              SampleMatrix
#>  7:              manufacturer              Manufacturer
#>  8:                  supplier                  Supplier
#>  9:            instrumenttype            InstrumentType
#> 10:        instrumentlocation        InstrumentLocation
#> 11:                  subgroup                  SubGroup
#> 12:           samplecondition           SampleCondition
#> 13:         samplingdeviation         SamplingDeviation
#> 14:            attachmenttype            AttachmentType
#> 15:                batchlabel                BatchLabel
#> 16:                     label                     Label
#> 17:           storagelocation           StorageLocation
#> 18:                labproduct                LabProduct
#> 19:            etiologicagent            EtiologicAgent
#> 20:                   disease                   Disease
#> 21:                   symptom                   Symptom
#> 22:    interpretationtemplate    InterpretationTemplate
#> 23:           antibioticclass           AntibioticClass
#> 24:     microorganismcategory     MicroorganismCategory
#> 25:                department                Department
#> 26:                   contact                   Contact
#> 27:           samplecontainer           SampleContainer
#> 28:                sampletype                SampleType
#> 29:                instrument                Instrument
#> 30:                antibiotic                Antibiotic
#> 31:             microorganism             Microorganism
#> 32:               samplepoint               SamplePoint
#> 33:                    method                    Method
#> 34:          analysiscategory          AnalysisCategory
#> 35:              analysisspec              AnalysisSpec
#> 36:          breakpointstable          BreakpointsTable
#> 37:           analysisservice           AnalysisService
#> 38:         worksheettemplate         WorksheetTemplate
#> 39:                  astpanel                  ASTPanel
#> 40:           analysisprofile           AnalysisProfile
#> 41:            sampletemplate            SampleTemplate
#> 42:       referencedefinition       ReferenceDefinition
#> 43:           analysisrequest           AnalysisRequest
#> 44:                  analysis                  Analysis
#> 45:         duplicateanalysis         DuplicateAnalysis
#> 46:            rejectanalysis            RejectAnalysis
#> 47:         referenceanalysis         ReferenceAnalysis
#> 48:           suppliercontact           SupplierContact
#> 49:                   patient                   Patient
#> 50:                  arreport                  ARReport
#> 51:                 worksheet                 Worksheet
#> 52:                     batch                     Batch
#> 53:                attachment                Attachment
#> 54:           referencesample           ReferenceSample
#> 55:                   invoice                   Invoice
#> 56:             autoimportlog             AutoImportLog
#> 57:                  auditlog                  AuditLog
#> 58:                 bikasetup                 BikaSetup
#> 59:       dynamicanalysisspec       DynamicAnalysisSpec
#> 60:               calculation               Calculation
#> 61:     instrumentcalibration     InstrumentCalibration
#> 62:   instrumentcertification   InstrumentCertification
#> 63:      instrumentvalidation      InstrumentValidation
#> 64: instrumentmaintenancetask InstrumentMaintenanceTask
#> 65:   instrumentscheduledtask   InstrumentScheduledTask
#> 66:                 pricelist                 Pricelist
#> 67:                 multifile                 Multifile
#>                          type               portal_type
#>                        <char>                    <char>
#>                           plural                       catalog
#>                           <char>                        <char>
#>  1:                   laboratory         senaite_catalog_setup
#>  2:                 lab_contacts       senaite_catalog_contact
#>  3:                      clients        senaite_catalog_client
#>  4:              container_types         senaite_catalog_setup
#>  5:         sample_preservations         senaite_catalog_setup
#>  6:              sample_matrices         senaite_catalog_setup
#>  7:                manufacturers         senaite_catalog_setup
#>  8:                    suppliers         senaite_catalog_setup
#>  9:             instrument_types         senaite_catalog_setup
#> 10:         instrument_locations         senaite_catalog_setup
#> 11:                    subgroups         senaite_catalog_setup
#> 12:            sample_conditions         senaite_catalog_setup
#> 13:          sampling_deviations         senaite_catalog_setup
#> 14:             attachment_types         senaite_catalog_setup
#> 15:                 batch_labels         senaite_catalog_setup
#> 16:                       labels         senaite_catalog_setup
#> 17:            storage_locations         senaite_catalog_setup
#> 18:                 lab_products         senaite_catalog_setup
#> 19:             etiologic_agents                          <NA>
#> 20:                     diseases                          <NA>
#> 21:                     symptoms                          <NA>
#> 22:     interpretation_templates         senaite_catalog_setup
#> 23:           antibiotic_classes                          <NA>
#> 24:     microorganism_categories                          <NA>
#> 25:                  departments         senaite_catalog_setup
#> 26:              client_contacts       senaite_catalog_contact
#> 27:            sample_containers         senaite_catalog_setup
#> 28:                 sample_types         senaite_catalog_setup
#> 29:                  instruments         senaite_catalog_setup
#> 30:                  antibiotics                          <NA>
#> 31:               microorganisms                          <NA>
#> 32:                sample_points         senaite_catalog_setup
#> 33:                      methods         senaite_catalog_setup
#> 34:          analysis_categories         senaite_catalog_setup
#> 35:               analysis_specs         senaite_catalog_setup
#> 36:           breakpoints_tables                          <NA>
#> 37:            analysis_services         senaite_catalog_setup
#> 38:          worksheet_templates         senaite_catalog_setup
#> 39:                   ast_panels                          <NA>
#> 40:            analysis_profiles         senaite_catalog_setup
#> 41:             sample_templates         senaite_catalog_setup
#> 42:        reference_definitions         senaite_catalog_setup
#> 43:                      samples        senaite_catalog_sample
#> 44:                     analyses      senaite_catalog_analysis
#> 45:           duplicate_analyses      senaite_catalog_analysis
#> 46:              reject_analyses      senaite_catalog_analysis
#> 47:           reference_analyses      senaite_catalog_analysis
#> 48:            supplier_contacts       senaite_catalog_contact
#> 49:                     patients       senaite_catalog_patient
#> 50:                   ar_reports        senaite_catalog_report
#> 51:                   worksheets     senaite_catalog_worksheet
#> 52:                      batches               senaite_catalog
#> 53:                  attachments               senaite_catalog
#> 54:            reference_samples               senaite_catalog
#> 55:                     invoices               senaite_catalog
#> 56:              autoimport_logs senaite_catalog_autoimportlog
#> 57:                   audit_logs      senaite_catalog_auditlog
#> 58:                   bika_setup         senaite_catalog_setup
#> 59:       dynamic_analysis_specs         senaite_catalog_setup
#> 60:                 calculations         senaite_catalog_setup
#> 61:      instrument_calibrations         senaite_catalog_setup
#> 62:    instrument_certifications         senaite_catalog_setup
#> 63:       instrument_validations         senaite_catalog_setup
#> 64: instrument_maintenance_tasks         senaite_catalog_setup
#> 65:   instrument_scheduled_tasks         senaite_catalog_setup
#> 66:                   pricelists         senaite_catalog_setup
#> 67:                   multifiles         senaite_catalog_setup
#>                           plural                       catalog
#>                           <char>                        <char>
#>                     addon writable                   sheet           key
#>                    <char>   <lgcl>                  <char>        <char>
#>  1:                  <NA>     TRUE              Laboratory          <NA>
#>  2:                  <NA>     TRUE             LabContacts email_address
#>  3:                  <NA>     TRUE                 Clients     client_id
#>  4:                  <NA>     TRUE          ContainerTypes         title
#>  5:                  <NA>     TRUE           Preservations         title
#>  6:                  <NA>     TRUE          SampleMatrices         title
#>  7:                  <NA>     TRUE           Manufacturers         title
#>  8:                  <NA>     TRUE               Suppliers         title
#>  9:                  <NA>     TRUE         InstrumentTypes         title
#> 10:                  <NA>     TRUE     InstrumentLocations         title
#> 11:                  <NA>     TRUE               SubGroups         title
#> 12:                  <NA>     TRUE        SampleConditions         title
#> 13:                  <NA>     TRUE      SamplingDeviations         title
#> 14:                  <NA>     TRUE         AttachmentTypes         title
#> 15:                  <NA>     TRUE             BatchLabels         title
#> 16:                  <NA>     TRUE                  Labels         title
#> 17:                  <NA>     TRUE        StorageLocations         title
#> 18:                  <NA>     TRUE             LabProducts         title
#> 19:     senaite.diagnosis     TRUE         EtiologicAgents         title
#> 20:     senaite.diagnosis     TRUE                Diseases          code
#> 21:     senaite.diagnosis     TRUE                Symptoms          code
#> 22:                  <NA>     TRUE InterpretationTemplates         title
#> 23:           senaite.abx     TRUE       AntibioticClasses         title
#> 24: senaite.microorganism     TRUE MicroorganismCategories         title
#> 25:                  <NA>     TRUE             Departments department_id
#> 26:                  <NA>     TRUE          ClientContacts email_address
#> 27:                  <NA>     TRUE              Containers         title
#> 28:                  <NA>     TRUE             SampleTypes        prefix
#> 29:                  <NA>     TRUE             Instruments         title
#> 30:           senaite.abx     TRUE             Antibiotics         title
#> 31: senaite.microorganism     TRUE          Microorganisms         title
#> 32:                  <NA>     TRUE            SamplePoints         title
#> 33:                  <NA>     TRUE                 Methods         title
#> 34:                  <NA>     TRUE      AnalysisCategories         title
#> 35:                  <NA>     TRUE           AnalysisSpecs         title
#> 36:           senaite.ast     TRUE       BreakpointsTables         title
#> 37:                  <NA>     TRUE        AnalysisServices       keyword
#> 38:                  <NA>     TRUE      WorksheetTemplates         title
#> 39:           senaite.ast     TRUE               ASTPanels         title
#> 40:                  <NA>     TRUE        AnalysisProfiles   profile_key
#> 41:                  <NA>     TRUE         SampleTemplates         title
#> 42:                  <NA>     TRUE    ReferenceDefinitions         title
#> 43:                  <NA>    FALSE                    <NA>          <NA>
#> 44:                  <NA>    FALSE                    <NA>          <NA>
#> 45:                  <NA>    FALSE                    <NA>          <NA>
#> 46:                  <NA>    FALSE                    <NA>          <NA>
#> 47:                  <NA>    FALSE                    <NA>          <NA>
#> 48:                  <NA>    FALSE                    <NA>          <NA>
#> 49:       senaite.patient    FALSE                    <NA>          <NA>
#> 50:                  <NA>    FALSE                    <NA>          <NA>
#> 51:                  <NA>    FALSE                    <NA>          <NA>
#> 52:                  <NA>    FALSE                    <NA>          <NA>
#> 53:                  <NA>    FALSE                    <NA>          <NA>
#> 54:                  <NA>    FALSE                    <NA>          <NA>
#> 55:                  <NA>    FALSE                    <NA>          <NA>
#> 56:                  <NA>    FALSE                    <NA>          <NA>
#> 57:                  <NA>    FALSE                    <NA>          <NA>
#> 58:                  <NA>    FALSE                    <NA>          <NA>
#> 59:                  <NA>    FALSE                    <NA>          <NA>
#> 60:                  <NA>    FALSE                    <NA>          <NA>
#> 61:                  <NA>    FALSE                    <NA>          <NA>
#> 62:                  <NA>    FALSE                    <NA>          <NA>
#> 63:                  <NA>    FALSE                    <NA>          <NA>
#> 64:                  <NA>    FALSE                    <NA>          <NA>
#> 65:                  <NA>    FALSE                    <NA>          <NA>
#> 66:                  <NA>    FALSE                    <NA>          <NA>
#> 67:                  <NA>    FALSE                    <NA>          <NA>
#>                     addon writable                   sheet           key
#>                    <char>   <lgcl>                  <char>        <char>
#>     framework write_method
#>        <char>       <char>
#>  1:        AT      restapi
#>  2:        AT      jsonapi
#>  3:        AT      jsonapi
#>  4:        DX      restapi
#>  5:        DX      restapi
#>  6:        DX      restapi
#>  7:        DX      restapi
#>  8:        DX      restapi
#>  9:        DX      restapi
#> 10:        DX      restapi
#> 11:        DX      restapi
#> 12:        DX      restapi
#> 13:        DX      restapi
#> 14:        DX      restapi
#> 15:        DX      restapi
#> 16:        DX      restapi
#> 17:        DX      restapi
#> 18:        DX      restapi
#> 19:        DX      restapi
#> 20:        DX      restapi
#> 21:        DX      restapi
#> 22:        DX      restapi
#> 23:        DX      restapi
#> 24:        DX      restapi
#> 25:        DX      restapi
#> 26:        AT      jsonapi
#> 27:        DX      restapi
#> 28:        DX      jsonapi
#> 29:        AT      jsonapi
#> 30:        DX      restapi
#> 31:        DX      restapi
#> 32:        DX      restapi
#> 33:        AT      jsonapi
#> 34:        DX      restapi
#> 35:        AT      jsonapi
#> 36:        DX      restapi
#> 37:        AT         form
#> 38:        DX      jsonapi
#> 39:        DX      restapi
#> 40:        DX      restapi
#> 41:        DX      restapi
#> 42:        AT      jsonapi
#> 43:      <NA>         <NA>
#> 44:      <NA>         <NA>
#> 45:      <NA>         <NA>
#> 46:      <NA>         <NA>
#> 47:      <NA>         <NA>
#> 48:      <NA>         <NA>
#> 49:      <NA>         <NA>
#> 50:      <NA>         <NA>
#> 51:      <NA>         <NA>
#> 52:      <NA>         <NA>
#> 53:      <NA>         <NA>
#> 54:      <NA>         <NA>
#> 55:      <NA>         <NA>
#> 56:      <NA>         <NA>
#> 57:      <NA>         <NA>
#> 58:      <NA>         <NA>
#> 59:      <NA>         <NA>
#> 60:      <NA>         <NA>
#> 61:      <NA>         <NA>
#> 62:      <NA>         <NA>
#> 63:      <NA>         <NA>
#> 64:      <NA>         <NA>
#> 65:      <NA>         <NA>
#> 66:      <NA>         <NA>
#> 67:      <NA>         <NA>
#>     framework write_method
#>        <char>       <char>
senaite_types(writable_only = TRUE)
#>                       type            portal_type                   plural
#>                     <char>                 <char>                   <char>
#>  1:             laboratory             Laboratory               laboratory
#>  2:             labcontact             LabContact             lab_contacts
#>  3:                 client                 Client                  clients
#>  4:          containertype          ContainerType          container_types
#>  5:     samplepreservation     SamplePreservation     sample_preservations
#>  6:           samplematrix           SampleMatrix          sample_matrices
#>  7:           manufacturer           Manufacturer            manufacturers
#>  8:               supplier               Supplier                suppliers
#>  9:         instrumenttype         InstrumentType         instrument_types
#> 10:     instrumentlocation     InstrumentLocation     instrument_locations
#> 11:               subgroup               SubGroup                subgroups
#> 12:        samplecondition        SampleCondition        sample_conditions
#> 13:      samplingdeviation      SamplingDeviation      sampling_deviations
#> 14:         attachmenttype         AttachmentType         attachment_types
#> 15:             batchlabel             BatchLabel             batch_labels
#> 16:                  label                  Label                   labels
#> 17:        storagelocation        StorageLocation        storage_locations
#> 18:             labproduct             LabProduct             lab_products
#> 19:         etiologicagent         EtiologicAgent         etiologic_agents
#> 20:                disease                Disease                 diseases
#> 21:                symptom                Symptom                 symptoms
#> 22: interpretationtemplate InterpretationTemplate interpretation_templates
#> 23:        antibioticclass        AntibioticClass       antibiotic_classes
#> 24:  microorganismcategory  MicroorganismCategory microorganism_categories
#> 25:             department             Department              departments
#> 26:                contact                Contact          client_contacts
#> 27:        samplecontainer        SampleContainer        sample_containers
#> 28:             sampletype             SampleType             sample_types
#> 29:             instrument             Instrument              instruments
#> 30:             antibiotic             Antibiotic              antibiotics
#> 31:          microorganism          Microorganism           microorganisms
#> 32:            samplepoint            SamplePoint            sample_points
#> 33:                 method                 Method                  methods
#> 34:       analysiscategory       AnalysisCategory      analysis_categories
#> 35:           analysisspec           AnalysisSpec           analysis_specs
#> 36:       breakpointstable       BreakpointsTable       breakpoints_tables
#> 37:        analysisservice        AnalysisService        analysis_services
#> 38:      worksheettemplate      WorksheetTemplate      worksheet_templates
#> 39:               astpanel               ASTPanel               ast_panels
#> 40:        analysisprofile        AnalysisProfile        analysis_profiles
#> 41:         sampletemplate         SampleTemplate         sample_templates
#> 42:    referencedefinition    ReferenceDefinition    reference_definitions
#>                       type            portal_type                   plural
#>                     <char>                 <char>                   <char>
#>                     catalog                 addon writable
#>                      <char>                <char>   <lgcl>
#>  1:   senaite_catalog_setup                  <NA>     TRUE
#>  2: senaite_catalog_contact                  <NA>     TRUE
#>  3:  senaite_catalog_client                  <NA>     TRUE
#>  4:   senaite_catalog_setup                  <NA>     TRUE
#>  5:   senaite_catalog_setup                  <NA>     TRUE
#>  6:   senaite_catalog_setup                  <NA>     TRUE
#>  7:   senaite_catalog_setup                  <NA>     TRUE
#>  8:   senaite_catalog_setup                  <NA>     TRUE
#>  9:   senaite_catalog_setup                  <NA>     TRUE
#> 10:   senaite_catalog_setup                  <NA>     TRUE
#> 11:   senaite_catalog_setup                  <NA>     TRUE
#> 12:   senaite_catalog_setup                  <NA>     TRUE
#> 13:   senaite_catalog_setup                  <NA>     TRUE
#> 14:   senaite_catalog_setup                  <NA>     TRUE
#> 15:   senaite_catalog_setup                  <NA>     TRUE
#> 16:   senaite_catalog_setup                  <NA>     TRUE
#> 17:   senaite_catalog_setup                  <NA>     TRUE
#> 18:   senaite_catalog_setup                  <NA>     TRUE
#> 19:                    <NA>     senaite.diagnosis     TRUE
#> 20:                    <NA>     senaite.diagnosis     TRUE
#> 21:                    <NA>     senaite.diagnosis     TRUE
#> 22:   senaite_catalog_setup                  <NA>     TRUE
#> 23:                    <NA>           senaite.abx     TRUE
#> 24:                    <NA> senaite.microorganism     TRUE
#> 25:   senaite_catalog_setup                  <NA>     TRUE
#> 26: senaite_catalog_contact                  <NA>     TRUE
#> 27:   senaite_catalog_setup                  <NA>     TRUE
#> 28:   senaite_catalog_setup                  <NA>     TRUE
#> 29:   senaite_catalog_setup                  <NA>     TRUE
#> 30:                    <NA>           senaite.abx     TRUE
#> 31:                    <NA> senaite.microorganism     TRUE
#> 32:   senaite_catalog_setup                  <NA>     TRUE
#> 33:   senaite_catalog_setup                  <NA>     TRUE
#> 34:   senaite_catalog_setup                  <NA>     TRUE
#> 35:   senaite_catalog_setup                  <NA>     TRUE
#> 36:                    <NA>           senaite.ast     TRUE
#> 37:   senaite_catalog_setup                  <NA>     TRUE
#> 38:   senaite_catalog_setup                  <NA>     TRUE
#> 39:                    <NA>           senaite.ast     TRUE
#> 40:   senaite_catalog_setup                  <NA>     TRUE
#> 41:   senaite_catalog_setup                  <NA>     TRUE
#> 42:   senaite_catalog_setup                  <NA>     TRUE
#>                     catalog                 addon writable
#>                      <char>                <char>   <lgcl>
#>                       sheet           key framework write_method
#>                      <char>        <char>    <char>       <char>
#>  1:              Laboratory          <NA>        AT      restapi
#>  2:             LabContacts email_address        AT      jsonapi
#>  3:                 Clients     client_id        AT      jsonapi
#>  4:          ContainerTypes         title        DX      restapi
#>  5:           Preservations         title        DX      restapi
#>  6:          SampleMatrices         title        DX      restapi
#>  7:           Manufacturers         title        DX      restapi
#>  8:               Suppliers         title        DX      restapi
#>  9:         InstrumentTypes         title        DX      restapi
#> 10:     InstrumentLocations         title        DX      restapi
#> 11:               SubGroups         title        DX      restapi
#> 12:        SampleConditions         title        DX      restapi
#> 13:      SamplingDeviations         title        DX      restapi
#> 14:         AttachmentTypes         title        DX      restapi
#> 15:             BatchLabels         title        DX      restapi
#> 16:                  Labels         title        DX      restapi
#> 17:        StorageLocations         title        DX      restapi
#> 18:             LabProducts         title        DX      restapi
#> 19:         EtiologicAgents         title        DX      restapi
#> 20:                Diseases          code        DX      restapi
#> 21:                Symptoms          code        DX      restapi
#> 22: InterpretationTemplates         title        DX      restapi
#> 23:       AntibioticClasses         title        DX      restapi
#> 24: MicroorganismCategories         title        DX      restapi
#> 25:             Departments department_id        DX      restapi
#> 26:          ClientContacts email_address        AT      jsonapi
#> 27:              Containers         title        DX      restapi
#> 28:             SampleTypes        prefix        DX      jsonapi
#> 29:             Instruments         title        AT      jsonapi
#> 30:             Antibiotics         title        DX      restapi
#> 31:          Microorganisms         title        DX      restapi
#> 32:            SamplePoints         title        DX      restapi
#> 33:                 Methods         title        AT      jsonapi
#> 34:      AnalysisCategories         title        DX      restapi
#> 35:           AnalysisSpecs         title        AT      jsonapi
#> 36:       BreakpointsTables         title        DX      restapi
#> 37:        AnalysisServices       keyword        AT         form
#> 38:      WorksheetTemplates         title        DX      jsonapi
#> 39:               ASTPanels         title        DX      restapi
#> 40:        AnalysisProfiles   profile_key        DX      restapi
#> 41:         SampleTemplates         title        DX      restapi
#> 42:    ReferenceDefinitions         title        AT      jsonapi
#>                       sheet           key framework write_method
#>                      <char>        <char>    <char>       <char>
```
