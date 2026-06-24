options(repos = c(CRAN = "https://cloud.r-project.org/"))

wants <- c("ROCR", "verification", "dplyr", "readr", "coin", "data.table")
has   <- wants %in% rownames(installed.packages())
if (any(!has)) install.packages(wants[!has])
library(dplyr)
library(readr)
library(coin)
library(data.table)


# ---------------------------------------------------------------
# Helper: TRUE only if BOTH ROC classes have at least one finite
# predictor value. roc.area() -> wilcox.test() throws
#   "not enough (non-missing) 'x' observations"
# when pred[obs == 1] (or pred[obs == 0]) has no finite values,
# which halts the whole script before write.csv runs.
# ---------------------------------------------------------------
hasBothClasses <- function(obs, pred) {
  ok <- is.finite(pred) & !is.na(obs)
  sum(ok & obs == 1) > 0 && sum(ok & obs == 0) > 0
}

#----------------------------------------------------------------
# The mastersheet CSV file should contain Phene and Gene data
# along with subject and chip numbers
#----------------------------------------------------------------

#-------------------------------------------------
# Process command line arguments
#-------------------------------------------------
args = commandArgs(trailingOnly=TRUE)
if (length(args) != 8 && length(args) != 9) {
  print(paste("Incorrect number of arguments: ", length(args)))
  stop("Incorrect number of arguments to Prediction script")
}

specialPredictorList = NULL;

scriptDir                   <- args[1]
testType                    <- args[2]    # "state", "first-year", or "future"
studyType                   <- args[3]    # "cross-sectional" or "longitudinal"
phene                       <- args[4]
pheneHighCutoff             <- args[5]    # Ignored for "FirstYearScore" and "HospFreq"

masterSheetCsvFile          <- args[6]
predictorListCsvFile        <- args[7]
if (length(args) == 8) {
  specialPredictorListCsvFile <- ""
  outputDir                   <- args[8]
} else {
  specialPredictorListCsvFile <- args[8]
  outputDir                   <- args[9]
}

cat("\nTest:", testType, studyType, "\n")
cat("Phene:", phene, "\n")
cat("Phene High Cutoff:", pheneHighCutoff, "\n\n")

pheneHighCutoff <- as.numeric(pheneHighCutoff)

# -------------------------------------------------------
# PERF: Use fread instead of read.csv (5-10x faster for
# large files).
# -------------------------------------------------------
library(data.table)
d <- as.data.frame(fread(masterSheetCsvFile, check.names=FALSE))
names(d)[names(d) == "Visit Date"] <- "Visit.Date"

# KEPT: lapply type conversion retained for safety
d[] <- lapply(d, function(x) type.convert(as.vector(x)))
# -------------------------------------------------------
# PERF: Replace type.convert on entire dataframe with
# targeted numeric conversion on known numeric columns
# only. type.convert on all columns is very expensive
# for large datasets.
# -------------------------------------------------------
numericCols <- intersect(c("Test.VisitNumber", "FirstYear.VisitNumber",
                           "Hospitalization.VisitNumber", "HospFreq", "FirstYearScore",
                           "HospitalizationCohort", "FirstYearCohort", "TestCohort"), names(d))
d[numericCols] <- lapply(d[numericCols], function(x) suppressWarnings(as.numeric(as.vector(x))))

# Set VisitNumber column on master sheet based on the test type
if (testType == "state") {
  names(d)[names(d) == "Test.VisitNumber"] <- "VisitNumber"
} else if (testType == "first-year") {
  names(d)[names(d) == "FirstYear.VisitNumber"] <- "VisitNumber"
  names(d)[names(d) == "Time to 1st Hosp"] <- "time"
} else if (testType == "future") {
  names(d)[names(d) == "Hospitalization.VisitNumber"] <- "VisitNumber"
  names(d)[names(d) == "Time Future"] <- "time"
}


########################################################
## Enter the path for your .csv predictor list here.  ##
########################################################

predictorFilePath <- predictorListCsvFile

# -------------------------------------------------------
# PERF: Use fread instead of read.csv for predictor list
# -------------------------------------------------------
predictors <- as.data.frame(fread(predictorFilePath, check.names=FALSE))
predictorz <- predictors

if (!is.null(specialPredictorListCsvFile) && specialPredictorListCsvFile != "") {
  predictorFilePath <- specialPredictorListCsvFile
  predictors <- as.data.frame(fread(specialPredictorListCsvFile, check.names=FALSE))
}

predictorColumnNames <- colnames(predictors)
diagnoses <- predictorColumnNames[predictorColumnNames %in% c("Predictor", "Direction", "Male", "Female", "All") == FALSE]
diagnoses <- unlist(diagnoses)

genderDiagnoses <- c(paste("F", diagnoses, sep="-"), paste("M", diagnoses, sep="-"))
genderDiagnoses <- genderDiagnoses[genderDiagnoses %in% c("M-F", "F-M") == FALSE]
genderDiagnoses <- genderDiagnoses[genderDiagnoses %in% c("M-GENDER", "F-GENDER") == FALSE]
genderDiagnoses <- unlist(genderDiagnoses)

cat("\nDIAGNOSES: ")
print(diagnoses)
cat("\nGENDER DIAGNOSES: ")
print(genderDiagnoses)

predictors_increase <- predictorz[predictorz$Direction == "I",]
predictors_decrease <- predictorz[predictorz$Direction == "D",]
biomarkersstring    <- as.character(predictorz$Predictor)

increasedString <- as.character(predictors_increase$Predictor)
decreasedString <- as.character(predictors_decrease$Predictor)

increasedPanel <- increasedString
decreasedPanel <- decreasedString


########################################################
##           Choose prediction test type              ##
########################################################

correctTies <- TRUE

FIRSTYEARtest <- F
FUTUREtest    <- F

stateFirstYearHosp <- FALSE
stateFutureHosp    <- FALSE
STATEtest          <- FALSE

if (testType == "state") {
  STATEtest <- TRUE
} else if (testType == "first-year") {
  stateFirstYearHosp <- TRUE
} else if (testType == "future") {
  stateFutureHosp <- TRUE
}

DEATHtest <- F

maxSlopes <- FALSE
slopes    <- FALSE
MAX       <- FALSE
LEVELS    <- TRUE

if (studyType == "longitudinal") {
  maxSlopes <- TRUE
  slopes    <- TRUE
  MAX       <- TRUE
}

# Set PHENE
if (testType == "state") {
  PHENE  <- phene
  cutoff <- pheneHighCutoff
} else if (testType == "first-year") {
  PHENE <- "FirstYearScore"
} else if (testType == "future") {
  PHENE <- "HospFreq"
}

csvOutputFolder <- outputDir

sapply(wants, require, character.only = TRUE)
options(guiToolkit="tcltk")

data <- d
header     <- TRUE
na.strings <- c("NA", "na", "Na", "")

# Remove incomplete cases for PHENE, adjusting VisitNumbers
incompletes <- data[!complete.cases(data[PHENE]), ][, c("Subject", "VisitNumber")]

if (nrow(incompletes) > 0) {
  for (subjNum in nrow(incompletes):1) {
    subj <- incompletes[subjNum, 1]
    visitNumsGreaterThan <- data[data$Subject == subj & data$VisitNumber > incompletes[[subjNum, "VisitNumber"]], ]$VisitNumber
    if (any(visitNumsGreaterThan > incompletes[subjNum, 2])) {
      data[data$Subject == subj & data$VisitNumber > incompletes[[subjNum, "VisitNumber"]], ]$VisitNumber <- (visitNumsGreaterThan - 1)
    }
    data <- data[complete.cases(data[PHENE]), ]
  }
}

if ((FIRSTYEARtest | FUTUREtest) & STATEtest) {
  error("You can't test both hospitalization and STATE at the same time.")
}

if (FIRSTYEARtest | FUTUREtest | stateFirstYearHosp | stateFutureHosp) {
  
  if (stateFirstYearHosp) {
    data$ROC <- as.numeric(data["FirstYearScore"] > 0)
    testName <- "firstYearHosp"
  }
  
  if (stateFutureHosp) {
    data$ROC <- as.numeric(data["HospFreq"] > 0)
    testName <- "futureHosp"
  }
  
  if (FIRSTYEARtest | stateFirstYearHosp) {
    data <- data[data$FirstYearCohort == 1, ]
  }
  
  if (FUTUREtest | stateFutureHosp) {
    data <- data[data$HospitalizationCohort == 1, ]
  }
}

if (STATEtest) {
  data$ROC <- as.numeric(data[PHENE] >= cutoff)
  data      <- data[data$TestCohort == 1, ]
  testName  <- "STATE"
}

if (DEATHtest) {
  data$ROC <- as.numeric(data$Deathcohort > 0)
  data      <- data[data$Death == 1, ]
  testName  <- "Death"
}

tableColNames <- c("Gender",
                   "Dx",
                   "Predictor",
                   "Change",
                   "Events",
                   "Non.Events",
                   "Total.Events",
                   "AUC",
                   "AUC.p.value",
                   "R",
                   "R.p.value",
                   "t.test.p.value")

if (stateFirstYearHosp | stateFutureHosp | FIRSTYEARtest | FUTUREtest | DEATHtest) {
  tableColNames <- c(tableColNames,
                     "Odds.ratio",
                     "p.value.for.odds.ratio")
}

fourCornerstonesScript <- paste(scriptDir, "CurrentBatchFunctionFourCornerstones.R", sep="/")
source(fourCornerstonesScript)


# -------------------------------------------------------
# PERF: Collect all table rows in a list and rbind once
# at the end. The old code did rbind inside the loop,
# which copies the entire table on every iteration.
# -------------------------------------------------------
tableRows <- list()

for (i in 1:(nrow(predictors))) {
  
  predictor <- as.character(predictors[i, 1])
  direction <- as.character(predictors[i, 2])
  
  any.requested <- rowSums(predictors[, !(names(predictors) %in% c("Predictor", "Direction"))])[[i]]
  
  if (any.requested > 0) {
    
    output <- calculatePREDICTOR(data, predictor, genderDiagnoses, direction, increasedPanel, decreasedPanel, LEVELS, slopes, MAX, maxSlopes)
    
    data.out               <- output[[1]]
    
    pv <- data.out$PREDICTOR                          # <-- insert here
    cat(sprintf("PRED\t%s\tn=%d\tNA=%d\tNaN=%d\tInf=%d\tfinite=%d\n",
                predictor, length(pv),
                sum(is.na(pv) & !is.nan(pv)), sum(is.nan(pv)),
                sum(is.infinite(pv)), sum(is.finite(pv))))
    
    singleNegativePredictor <- output[[2]]
    increasedPredictors    <- output[[3]]
    decreasedPredictors    <- output[[4]]
    
    genderList <- NULL
    if (predictors[i, "Female"]) genderList <- "F"
    if (predictors[i, "Male"])   genderList <- c(genderList, "M")
    
    dxList <- NULL
    for (dx in diagnoses) {
      if (predictors[i, dx]) {
        dxList <- c(dxList, dx)
      }
    }
    
    all <- FALSE
    if (predictors[i, "All"]) all <- TRUE
    
    # -------------------------------------------------------
    # PERF: Pre-split data.out by gender once, outside the
    # dx loop, instead of re-subsetting on every dx iteration.
    # -------------------------------------------------------
    data.by.gender <- split(data.out, data.out$Gender)
    
    for (sex in genderList) {
      
      data.subset.Gender <- data.by.gender[[sex]]
      if (is.null(data.subset.Gender)) next
      
      for (dx in dxList) {
        
        if (dx == "PSYCHOSIS") {
          data.subset.Gender.Dx <- subset(data.subset.Gender, DxCode %in% c("SZ", "SZA"))
        } else if (dx == "GENDER") {
          data.subset.Gender.Dx <- subset(data.subset.Gender, DxCode %in% diagnoses)
        } else if (sex == "M" && dx == "M") {
          data.subset.Gender.Dx <- subset(data.subset.Gender, dx == "M-M")
        } else if (sex == "F" && dx == "F") {
          data.subset.Gender.Dx <- subset(data.subset.Gender, dx == "F-F")
        } else if (!(dx %in% c("PSYCHOSIS", "GENDER", "PLACEHOLDERDX", "M", "F"))) {
          data.subset.Gender.Dx <- data.subset.Gender[data.subset.Gender$DxCode == dx, ]
        }
        
        # Highwater marks for hospitalization/death tests
        if (FIRSTYEARtest | FUTUREtest | DEATHtest) {
          # -------------------------------------------------------
          # PERF: Replace double aggregate+merge with a single
          # dplyr group_by pipe. Same logic, far fewer copies.
          # -------------------------------------------------------
          data.subset.Gender.Dx <- data.subset.Gender.Dx %>%
            group_by(Subject) %>%
            filter(PREDICTOR == max(PREDICTOR)) %>%
            filter(VisitNumber == min(VisitNumber)) %>%
            ungroup()
        }
        
        # Skip invalid gender/dx combos
        if ((sex == "M" && dx == "F") ||
            (sex == "F" && dx == "M") ||
            (sex == "M" && dx == "GENDER") ||
            (sex == "F" && dx == "GENDER")) {
          next
        }
        
        tableRow <- c(sex, dx, predictor, direction)
        
        # was:
        # if (sum(data.subset.Gender.Dx$ROC) > 0 & 0 %in% data.subset.Gender.Dx$ROC & length(data.subset.Gender.Dx$ROC) > 2) {
        
        if (hasBothClasses(data.subset.Gender.Dx$ROC, data.subset.Gender.Dx$PREDICTOR) & length(data.subset.Gender.Dx$ROC) > 2) {
          
          rocFit <- roc.area(data.subset.Gender.Dx$ROC, data.subset.Gender.Dx$PREDICTOR)
          
          if (correctTies == FALSE) {
            p.value <- rocFit$p.value
          } else {
            p.value <- pvalue(wilcox_test(formula = PREDICTOR ~ as.factor(ROC), data = data.subset.Gender.Dx, alternative = "less"))
          }
          
          tableRow <- c(tableRow,
                        rocFit$n.events,
                        rocFit$n.noevents,
                        rocFit$n.total,
                        rocFit$A,
                        p.value)
          
          if (DEATHtest) {
            corData <- subset(data.subset.Gender.Dx, ROC == "1")
          } else {
            corData <- data.subset.Gender.Dx
          }
          
          if (singleNegativePredictor) {
            corFit <- cor.test(~ corData[, PHENE] + corData$PREDICTOR, alternative = "greater")
            corFit$estimate <- -corFit$estimate
          } else {
            corFit <- cor.test(~ corData[, PHENE] + corData$PREDICTOR, alternative = "greater")
          }
          tableRow <- c(tableRow, corFit$estimate, corFit$p.value)
          
        } else {
          tableRow <- c(tableRow, "NA", "NA", "NA", "NA", "NA", "NA", "NA")
        }
        
        if (hasBothClasses(data.subset.Gender.Dx$ROC, data.subset.Gender.Dx$PREDICTOR) &
            sum(is.finite(data.subset.Gender.Dx$PREDICTOR[data.subset.Gender.Dx$ROC == 1])) >= 2 &
            sum(is.finite(data.subset.Gender.Dx$PREDICTOR[data.subset.Gender.Dx$ROC == 0])) >= 2) {
          
          lengthX <- sum(is.finite(data.subset.Gender.Dx$PREDICTOR[data.subset.Gender.Dx$ROC == 1]))
          lengthY <- sum(is.finite(data.subset.Gender.Dx$PREDICTOR[data.subset.Gender.Dx$ROC == 0]))
          
          if (lengthY < lengthX) {
            tableRow <- c(tableRow, "NA")
          } else {
            tFit <- t.test(data.subset.Gender.Dx$PREDICTOR[data.subset.Gender.Dx$ROC == 1],
                           data.subset.Gender.Dx$PREDICTOR[data.subset.Gender.Dx$ROC == 0],
                           alternative = "greater")
            tableRow <- c(tableRow, tFit$p.value)
          }
        } else {
          tableRow <- c(tableRow, "NA")
        }
        
        if (stateFirstYearHosp | stateFutureHosp | FIRSTYEARtest | FUTUREtest | DEATHtest) {
          
          if (!(sum(data.subset.Gender.Dx$ROC) > 1) | !(0 %in% data.subset.Gender.Dx$ROC)) {
            oddsRatio  <- "NA"
            oddsPvalue <- "NA"
          } else {
            coxFit <- coxph(formula = Surv(data.subset.Gender.Dx$time, data.subset.Gender.Dx$ROC) ~ data.subset.Gender.Dx$PREDICTOR)
            if (!(summary(coxFit)$coefficients[[4]] == "NaN")) {
              oddsRatio  <- summary(coxFit)$coefficients[[2]]
              oddsPvalue <- summary(coxFit)$coefficients[[5]]
              rm(coxFit)
            } else {
              oddsRatio  <- "Did not converge"
              oddsPvalue <- "Did not converge"
            }
          }
          
          tableRow <- c(tableRow, oddsRatio, oddsPvalue)
        }
        
        # PERF: Append to list instead of rbind-ing into the table
        tableRows[[length(tableRows) + 1]] <- tableRow
      }
      cat(".")
    }
    
    if (all == TRUE) {
      dataAll <- data.out
      
      if (FIRSTYEARtest | FUTUREtest | DEATHtest) {
        # PERF: dplyr slice instead of double aggregate+merge
        dataAll <- data %>%
          group_by(Subject) %>%
          filter(PREDICTOR == max(PREDICTOR)) %>%
          filter(VisitNumber == min(VisitNumber)) %>%
          ungroup()
      }
      
      tableRow <- c("All", "All", predictor, direction)
      
      if (!hasBothClasses(dataAll$ROC, dataAll$PREDICTOR)) {
        # Degenerate aggregate: no finite predictor in one ROC class.
        # Fill the remaining columns with NA instead of crashing.
        naCount <- if (stateFirstYearHosp | stateFutureHosp | FIRSTYEARtest | FUTUREtest) 10 else 8
        tableRow <- c(tableRow, rep("NA", naCount))
      } else {
        rocFit   <- roc.area(dataAll$ROC, dataAll$PREDICTOR)
        
        if (correctTies == FALSE) {
          p.value <- rocFit$p.value
        } else {
          p.value <- pvalue(wilcox_test(formula = PREDICTOR ~ as.factor(ROC), data = dataAll, alternative = "less"))
        }
        
        tableRow <- c(tableRow, rocFit$n.events, rocFit$n.noevents, rocFit$n.total, rocFit$A, p.value)
        
        if (DEATHtest) {
          corData <- subset(data, ROC == "1")
        } else {
          corData <- dataAll
        }
        
        if (singleNegativePredictor) {
          corFit <- cor.test(~ corData[, PHENE] + corData$PREDICTOR, alternative = "greater")
          corFit$estimate <- -corFit$estimate
        } else {
          corFit <- cor.test(~ corData[, PHENE] + corData$PREDICTOR, alternative = "greater")
        }
        tableRow <- c(tableRow, corFit$estimate, corFit$p.value)
        
        if (sum(is.finite(dataAll$PREDICTOR[dataAll$ROC == 1])) >= 2 &
            sum(is.finite(dataAll$PREDICTOR[dataAll$ROC == 0])) >= 2) {
          tFit <- t.test(dataAll$PREDICTOR[dataAll$ROC == 1],
                         dataAll$PREDICTOR[dataAll$ROC == 0],
                         alternative = "greater")
          tableRow <- c(tableRow, tFit$p.value)
        } else {
          tableRow <- c(tableRow, "NA")
        }
        
        if (stateFirstYearHosp | stateFutureHosp | FIRSTYEARtest | FUTUREtest) {
          
          if (!(sum(dataAll$ROC) > 1)) {
            oddsRatio  <- "NA"
            oddsPvalue <- "NA"
          } else {
            coxFit <- coxph(formula = Surv(dataAll$time, dataAll$ROC) ~ dataAll$PREDICTOR)
            if (!(summary(coxFit)$coefficients[[4]] == "NaN")) {
              oddsRatio  <- summary(coxFit)$coefficients[[2]]
              oddsPvalue <- summary(coxFit)$coefficients[[5]]
            } else {
              oddsRatio  <- "Did not converge"
              oddsPvalue <- "Did not converge"
            }
            rm(coxFit)
          }
          
          tableRow <- c(tableRow, oddsRatio, oddsPvalue)
        }
      }  # end else: both ROC classes have finite predictors
      # PERF: Append to list instead of rbind-ing
      tableRows[[length(tableRows) + 1]] <- tableRow
      
      rm(dataAll)
    }
    
    cat(".")
  }
}

# -------------------------------------------------------
# PERF: Single rbind call over the collected list of rows,
# instead of the old incremental rbind inside the loop.
# -------------------------------------------------------
table <- as.data.frame(do.call(rbind, tableRows), stringsAsFactors = FALSE)
colnames(table) <- tableColNames

#------------------------------------
# Create the output file path
if (correctTies) {
  csvOutput <- paste0("predictions-output-CORRECT-TIES ", testName, Sys.Date())
} else {
  csvOutput <- paste0("predictions-output", testName, Sys.Date())
}
if (LEVELS)    csvOutput <- paste0(csvOutput, "-levels")
if (slopes)    csvOutput <- paste0(csvOutput, "-slopes")
if (MAX)       csvOutput <- paste0(csvOutput, "-MAX")
if (maxSlopes) csvOutput <- paste0(csvOutput, "-maxSlopes")
csvOutput <- paste0(csvOutput, ".csv")

csvOutput <- file.path(csvOutputFolder, csvOutput)
csvOutput <- normalizePath(csvOutput, winslash = "\\")

write.csv(table, file = csvOutput)
cat("\nPrediction output file created: ", csvOutput, "\n")