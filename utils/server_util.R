# Test functions
#library(metpipe)

functions.load <- list.files("utils/R/", pattern = ".R", full.names = TRUE)

sapply(functions.load, source, .GlobalEnv)


# Set reactive values

pathlist <- reactiveValues(path_app = getwd(),
                           path_raw = "J:/CBMR/SUN-CBMR-Metabolomics/",
                           path_mzml = "J:/CBMR/SUN-CBMR-Metabolomics/",
                           path_QC_IS_peaklist = getwd()
)

vals <- reactiveValues()

# Set sample type
sample_types <- c("sol", "sol_2",  "sol_3",  "sol_4",  "sol_5",     
                  "BL", "BL_2",  "BL_3",  "BL_4",  "BL_5", 
                  "CP", "CP_2", "CP_3", "CP_4", "CP_5",  
                  "PO", "PO_2", "PO_3", "PO_4", "PO_5",
                  "PO-12-5", "PO-12-5_2", "PO-12-5_3", "PO-12-5_4", "PO-12-5_5",
                  "PO-25", "PO-25_2", "PO-25_3", "PO-25_4", "PO-25_5",
                  "PO-50", "PO-50_2", "PO-50_3", "PO-50_4", "PO-50_5",
                  "PO-100", "PO-100_2", "PO-100_3", "PO-100_4", "PO-100_5",                  
                  "BP", "BP_2",  "BP_3",  "BP_4",  "BP_5",
                  "CAL", "CAL_2", "CAL_3", "CAL_4", "CAL_5", "CAL_6", "CAL_7", 
                  "CAL_8", "CAL_9", "CAL_10", "CAL_11", "CAL_12", "CAL_13", "CAL_14", 
                  "CAL_15", "CAL_16", "CAL_17", "CAL_18", "CAL_19", "CAL_20", "CAL_21",
                  "CAL_22", "CAL_23", "CAL_24", "CAL_25", "CAL_26", "CAL_27", "CAL_28",
                  "CAL_29", "CAL_30", "CAL_31", "CAL_32", "CAL_33", "CAL_34", "CAL_35",
                  "NIST", "NIST_2", "NIST_3", "NIST_4", "NIST_5",
                  "IQ", "IQ_2",  "IQ_3",  "IQ_4",  "IQ_5",
                  "M-Mix", "M-Mix_2",  "M-Mix_3",  "M-Mix_4",  "M-Mix_5"
                  )

# Set calibration metabolites names
calib.name <- c()
is.name <- c()

qc.sample.type <- c("sol", "BL", "CP", "IQ", "NIST", "CAL", "Met", "M-Mix", 
                    "SPO", "PO", "PO50", "PO12-5", "PO25", "PO100", "BPO")
calibration.sample.type <- c("CA00", "CA01", "CA02","CA03", "CA04", 
                             "CA05", "CA06", "CA07", "CA08", "CA09")

# Set covariate names

sample.name <- ""
feature.name <- ""
istd.name <- ""

covariates <- ""
cov.default <- ""
sample.type.name <- ""

