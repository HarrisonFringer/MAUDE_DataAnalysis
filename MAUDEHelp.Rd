\name{MAUDE Data Subset}
\alias{MAUDE Data Subset}
\docType{data}
\title{Manufacturer and User Facility Device Experience (MAUDE) Database (2015-2020) 
%%   ~~ data name/kind ... ~~
}
\description{
The MAUDE (Manufacturer and User Facility Device Experience) database contains medical device reports of adverse events. Additional information such as the device used, the patient problems, and their demographic information has been added. It should be noted that the database contains the last 10 years of Medical Device Report (MDR) data. This subset contains the data from 2015 to 2020}

\format{
  A data frame with 6,599,590 obsevations and 42 variables
  \describe{
    \item{\code{MDR_REPORT_KEY}}{A unique key value for a report within the MAUDE Database}
    \item{\code{DATE_OF_EVENT}}{The date that the adverse event occurred}
    \item{\code{EVENT_TYPE}}{Classification of the adverse event that occured. Takes values such as IN (injury), D (Death), M (Malfunction), and O (Other).}
    \item{\code{MANUFACTURER_NAME}}{The name of the manufacturer who produced the medical device}
    \item{\code{DATE_RECEIVED}}{The date that this report was received by MAUDE}
    \item{\code{REPORTER_COUNTRY_CODE}}{A numeric value denoting the country the report came from}
    \item{\code{NUMBER_DEVICES_IN_EVENT}}{The number of devices involved in the report}
    \item{\code{REPORT_SOURCE_CODE}}{Specifies whether this report was submitted by a (M)anufacturer, (D)istributor, (U)ser Facility, or Voluntary reporter (P).}
    \item{\code{REPORTER_OCCUPATION_CODE}}{Numeric values denoting the occupation of the reporter, for full values check https://www.fda.gov/medical-devices/medical-device-reporting-mdr-how-report-medical-device-problems/mdr-data-files}
    \item{\code{PMA_PMN_NUM}}{An identification code denoting if a medical device has a certain level of pre-market approval or has a pre-market notification (showing a new device is similar to a previous one)}
    \item{\code{DATE_REPORT_TO_FDA}}{A date, if this adverse event was reported to the FDA}
    \item{\code{DEVICE_REPORT_PRODUCT_CODE}}{Three letter codes that give context for the type of medical device involved (Check https://www.accessdata.fda.gov/scripts/cdrh/cfdocs/cfPCD/classification.cfm for descriptions of this)}
    \item{\code{COMBINATION_PRODUCT_FLAG}}{A Y/N variable denoting if the suspected device was a combination product (a product that combines drugs, devices, or other biological products)}
    \item{\code{BRAND_NAME}}{The name of the brand producing the device}
    \item{\code{PAT_CODES}}{Numeric values (expressed as multiple dummy variables with the problem number in the name), providing the patient problems reportedly involved in the adverse event}
     \item{\code{DEV_CODES}}{Numeric values (expressed as multiple dummy variables with the problem number in the name), providing the device problems reportedly involved in the adverse event}
    \item{\code{SEQUENTIAL_NUMBER_OUTCOME}}{This list is expressed as the last columns of variables within the dataset, describing different outcomes linked to each patient}
  }
}

\source{
https://www.fda.gov/medical-devices/medical-device-reporting-mdr-how-report-medical-device-problems/mdr-data-files
}