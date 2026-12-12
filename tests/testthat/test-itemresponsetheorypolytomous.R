context("[IRT] Polytomous Item Response Theory")

options("jaspRoundToPrecision" = function(x) signif(round(x, digits = 2), digits = 2))

# Consistency test 1, file: nominal.csv, model: partial credit #################

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristicItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "Rasch"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$covariates <- list()
options$tableDifAnalysis <- TRUE
options$groupingVariable <- "Group"
options$tableDifAnalysisDifficulty <- TRUE
options$tableDifAnalysisDiscrimination <- TRUE
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-1")
})

test_that("Differential Item Functioning (DIF) (partial credit, nominal.csv)", {
  table <- results[["results"]][["tableDifAnalysis"]]
  # OpenBLAS kernels give AIC differences up to 1.02e-5, shared by the other likelihood statistics.
  likelihoodTolerance <- list(atol = 1.1e-5)
  jaspTools::expect_snapshot_table(
    table, "differential-item-functioning-dif-partial-credit-nominal-csv",
    columns = list(aic = likelihoodTolerance, bic = likelihoodTolerance, hq = likelihoodTolerance,
                   sabic = likelihoodTolerance, x2 = likelihoodTolerance, p = list(rtol = 4.2e-6))
  )
})

test_that("Additional Fit Statistics (partial credit, nominal.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-partial-credit-nominal-csv")
})

test_that("Item Information (partial credit, nominal.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-partial-credit-nominal-csv")
})

test_that("Model Summary (partial credit, nominal.csv)", {
  table <- results[["results"]][["tableSummary"]]
  # On macOS M2 differs by 4.08e-4. The p-value follows the chi-squared tail with 3 df.
  jaspTools::expect_snapshot_table(table, "model-summary-partial-credit-nominal-csv",
                                  columns = list(m2 = list(atol = 4.5e-4), p = list(rtol = 1.8e-4)))
})

# Consistency test 2, file: nominal2.csv, model: partial credit ################

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "Rasch"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal2.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-2")
})

test_that("Additional Fit Statistics (partial credit, nominal2.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-partial-credit-nominal2-csv",
                                  columns = list(rmsea = list(rtol = 2e-8)))
})

test_that("Item Information (partial credit, nominal2.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  # With OpenBLAS 0.3.32 the largest difficulty difference is 6.93e-8.
  jaspTools::expect_snapshot_table(
    table, "item-information-partial-credit-nominal2-csv",
    columns = list("Difficulty b1" = list(atol = 7.5e-8), "Difficulty b2" = list(atol = 1.8e-8),
                   "Difficulty b3" = list(atol = 1.8e-8), "Difficulty b4" = list(atol = 6e-9),
                   p = list(rtol = 2e-8), rmsea = list(rtol = 6e-8))
  )
})

test_that("Model Summary (partial credit, nominal2.csv)", {
  table <- results[["results"]][["tableSummary"]]
  # Hosted macOS M2 differs by 8.2e-5. The p-value follows the chi-squared tail with 4 df.
  jaspTools::expect_snapshot_table(
    table, "model-summary-partial-credit-nominal2-csv",
    columns = list(m2 = list(atol = 1e-4), p = list(rtol = 4.5e-5))
  )
})

# Consistency test 3, file: nominal.csv, model: generalized partial credit #####

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "gpcm"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$covariates <- list()
options$tableDifAnalysis <- TRUE
options$groupingVariable <- "Group"
options$tableDifAnalysisDifficulty <- TRUE
options$tableDifAnalysisDiscrimination <- TRUE
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-3")
})

test_that("Differential Item Functioning (DIF) (generalized partial credit, nominal.csv)", {
  table <- results[["results"]][["tableDifAnalysis"]]
  jaspTools::expect_snapshot_table(table, "differential-item-functioning-dif-generalized-partial-credit-nominal-csv")
})

test_that("Item Information (generalized partial credit, nominal.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-generalized-partial-credit-nominal-csv")
})

test_that("Model Summary (generalized partial credit, nominal.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-generalized-partial-credit-nominal-csv")
})

# Consistency test 4, file: nominal2.csv, model: generalized partial credit ####

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "gpcm"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal2.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-4")
})

test_that("Item Information (generalized partial credit, nominal2.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-generalized-partial-credit-nominal2-csv")
})

test_that("Model Summary (generalized partial credit, nominal2.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-generalized-partial-credit-nominal2-csv")
})

# Consistency test 5, file: nominal.csv, model: rating scale ###################

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "rsm"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-5")
})

test_that("Item Information (rating scale, nominal.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  # With OpenBLAS 0.3.32, the two middle thresholds and difficulty differ by up to 3.4e-9.
  jaspTools::expect_snapshot_table(
    table, "item-information-rating-scale-nominal-csv",
    columns = list("Threshold 2" = list(atol = 3.8e-9), "Threshold 3" = list(atol = 3.8e-9),
                   "Difficulty b" = list(atol = 1.8e-9))
  )
})

test_that("Model Summary (rating scale, nominal.csv)", {
  table <- results[["results"]][["tableSummary"]]
  # M2 differs by up to 6.84e-5 across OpenBLAS kernels, changing the chi-squared p-value.
  jaspTools::expect_snapshot_table(
    table, "model-summary-rating-scale-nominal-csv",
    columns = list(m2 = list(atol = 7.5e-5), p = list(rtol = 8.5e-6))
  )
})

# Consistency test 6, file: nominal2.csv, model: rating scale ##################

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "rsm"
options$items <- c("Q1", "Q2", "Q4", "Q5", "Q6", "Q7", "Q8")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal2.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-6")
})

test_that("Item Information (rating scale, nominal2.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-rating-scale-nominal2-csv")
})

test_that("Model Summary (rating scale, nominal2.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-rating-scale-nominal2-csv")
})

# Consistency test 7, file: nominal.csv, model: generalized rating scale #######

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "grsm"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-7")
})

test_that("Item Information (generalized rating scale, nominal.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-generalized-rating-scale-nominal-csv",
                                  columns = list(rmsea = list(atol = 1e-10)))
})

test_that("Model Summary (generalized rating scale, nominal.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-generalized-rating-scale-nominal-csv")
})

# Consistency test 8, file: nominal2.csv, model: generalized rating scale ######

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "grsm"
options$items <- c("Q1", "Q2", "Q4", "Q5", "Q6", "Q7", "Q8")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal2.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-8")
})

test_that("Item Information (generalized rating scale, nominal2.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-generalized-rating-scale-nominal2-csv")
})

test_that("Model Summary (generalized rating scale, nominal2.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-generalized-rating-scale-nominal2-csv")
})

# Consistency test 9, file: nominal.csv, model: graded responses ###############

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "graded"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-9")
})

test_that("Additional Fit Statistics (graded responses, nominal.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-graded-responses-nominal-csv")
})

test_that("Item Information (graded responses, nominal.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(
    table, "item-information-graded-responses-nominal-csv",
    # macOS shifts the graded thresholds by about 1e-9 near zero.
    columns = list("Difficulty b1" = list(atol = 2e-9), "Difficulty b2" = list(atol = 2e-9),
                   "Difficulty b3" = list(atol = 2e-9), "Difficulty b4" = list(atol = 2e-9))
  )
})

test_that("Model Summary (graded responses, nominal.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-graded-responses-nominal-csv")
})

# Consistency test 10, file: nominal2.csv, model: graded responses #############

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "graded"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal2.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-10")
})

test_that("Additional Fit Statistics (graded responses, nominal2.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-graded-responses-nominal2-csv")
})

test_that("Item Information (graded responses, nominal2.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(
    table, "item-information-graded-responses-nominal2-csv",
    columns = list("Difficulty b1" = list(atol = 4e-10), "Difficulty b3" = list(atol = 5e-10))
  )
})

test_that("Model Summary (graded responses, nominal2.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-graded-responses-nominal2-csv")
})

# Consistency test 11, file: nominal.csv, model: nominal responses #############

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "nominal"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal.csv", options)

test_that("Histogram of Latent Ability plot matches", {
  plotName <- results[["results"]][["plotHistogramAbility"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-latent-ability-11")
})

test_that("Additional Fit Statistics (nominal responses, nominal.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-nominal-responses-nominal-csv",
                                  columns = list(upper = list(rtol = 1.7e-8)))
})

test_that("Item Information (nominal responses, nominal.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(
    table, "item-information-nominal-responses-nominal-csv",
    columns = list("Difficulty b2" = list(atol = 3e-10), "Difficulty b4" = list(atol = 6e-10),
                   "Discrimination a3" = list(rtol = 1.5e-8))
  )
})

test_that("Model Summary (nominal responses, nominal.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-nominal-responses-nominal-csv",
                                  columns = list(p = list(rtol = 2e-8)))
})

# Consistency test 12, file: nominal2.csv, model: nominal responses ############

options <- initIRTOptions("itemResponseTheoryPolytomous")
options$emTolerance <- 0.0001
options$explanatoryText <- FALSE
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristic <- FALSE
options$plotItemCharacteristicGroup <- FALSE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "nominal"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryPolytomous", "nominal2.csv", options)

test_that("Additional Fit Statistics (nominal responses, nominal2.csv)", {
  skip("Does not reproduce")
  table <- results[["results"]][["tableFitStatistics"]][["data"]]
  jaspTools::expect_equal_tables(
    table,
    list(0.861225443624931, 0, 0.0647068929173772, 0.650394867593575, 0.123961175879142)
  )
})

test_that("Item Information (nominal responses, nominal2.csv)", {
  skip("Does not reproduce")
  table <- results[["results"]][["tableItemStatistics"]][["data"]]
  jaspTools::expect_equal_tables(
    table,
    list(
      -0.127775800851189, -0.822333004728258, -0.336523987915768, -0.607506559368792,
      1.89413935286401, -1.68446375609925, 0.895949210982845, 0.405410549512482,
      -0.582116071279846, 0.965220066883766, 1, "Q1", 0.0204334033425304,
      0.298789475062434, 5.37448236999616, -0.597538757547457, -1.38707904642339,
      0.321659350137459, 0.14003289602282, 1.52292555781057, 0.214640332646518,
      -1.63028527109706, -0.252545324790196, 0.457059695800487, 1.21113056744025,
      3, "Q2", 0.000193499719796615, 0.33731033901884, 19.7254049269237,
      0.706131776632888, -0.260187154465021, -0.409802342670098, -0.0361422794977692,
      "", -4.11971131840883, 1.25136679706652, 0.663023046020739,
      2.20532147532157, "", 2, "Q3", 0.390455611982278, 0, 1.88088197172592,
      0.308429348849331, -0.0129018852766586, -0.68345703954572, -0.451014750963881,
      0.838944326936928, -0.673848516038793, -0.244183961814204, 0.232210168537958,
      0.151234902706464, 0.534587406608574, 4, "Q4", 0.0370331926117729,
      0.178000754797005, 10.2101166668275, 0.895025021393822, -0.0842571581755814,
      -0.411595782436685, -0.0236827047303236, -0.375489376051232,
      -0.776862756722378, -0.386652132097975, -0.330538233956202,
      0.399372312328005, 1.09468081044855, 5, "Q5", 0.056364246398843,
      0.153322644476604, 10.7594191607783, -0.366232414013858, -1.34991856631675,
      0.0386525989219329, -0.419324244904923, 2.09682262631359, 0.485607022585105,
      -0.757954234652825, -0.01162990013883, -0.445753509511426, 0.729730621717976,
      1, "Q6", 0.0502331278548387, 0.240478266719622, 3.8336600414592,
      0.275530243223719, -0.578185137502791, -0.802584015498205, 0.178458507984575,
      0.926780401792702, -1.03798627712755, -0.240124986083961, 0.149796366353153,
      0.144687716080944, 0.983627180777416, 4, "Q7", 0.194594112863833,
      0.102559371811861, 6.06161125030293, 3.06549466096712, 0.460467643882553,
      1.21606735999356, -2.91741465440728, -1.82461501043596, -3.49304449786102,
      -3.04235295266569, -1.67341938112842, 3.89990183734807, 4.30891499430706,
      0, "Q8", "NaN", "NaN", "NaN", 0.39036960260815, -0.867066600767563,
      0.128974688466137, -0.30120352640682, 0.648925836100095, -0.839610410388543,
      -0.185236450135111, -0.487533332264062, 0.155088162266861, 1.35729203052086,
      2, "Q9", 0.000342760753791786, 0.377382982673973, 15.9569557299666,
      0.509397352210777, 0.267849197004034, -1.13167879504965, 0.440853828219752,
      -0.0864215823849133, -1.4980953968166, -0.905156581384452, -0.63032809375022,
      0.699891383632641, 2.33368868831863, 4, "Q10", 0.421210796493179,
      0, 3.8891844056935, 0.839150491649984, -1.45512429189441, -0.0131722721090085,
      0.225169196147994, 0.40397687620544, -2.06371733621241, -1.98312298809894,
      0.642880995359104, 0.402374482358921, 3.00158484659332, 0, "Q11",
      "NaN", "NaN", "NaN", 0.949184559679346, -0.363899360429114,
      -1.42420493234735, 0.318125997996055, 0.520793735101066, -0.919118632550891,
      -0.743426675067172, 1.04410144416687, 0.334322448530259, 0.284121414920937,
      5, "Q12", 0.0247491224135985, 0.179087572238572, 12.8577278399249,
      -0.239276409261185, -0.543301848552289, -0.960574925744855,
      -0.0645973965881249, 1.80775058014645, -0.792992492235483, -0.97065640771885,
      -0.630011136341734, 0.640850327624953, 1.75280970867111, 0,
      "Q13", "NaN", "NaN", "NaN", 0.979742353991651, 0.533391620840791,
      -0.730278067866549, -0.929044767137, 0.146188860171107, -1.29170607126302,
      0.278716748749894, -0.591230555654906, 0.643532051016549, 0.960687827151484,
      4, "Q14", 0.00490898060536642, 0.235843476059733, 14.9019404591879,
      2.11783128962152, -15.7788036125258, -17.5567581639854, 12.4332223428197,
      18.7845081440699, 1.15294814348897, -11.5525897756869, -13.0721990841714,
      8.73095127488666, 14.7408894414827, 0, "Q15", "NaN", "NaN",
      "NaN", -0.490072801555337, -1.95977575079719, 0.551591818998134,
      0.149893877233023, 1.74836285612137, -0.37173174725345, -1.9315574345215,
      0.0461625492593204, 0.83561710794869, 1.42150952456695, 2, "Q16",
      0.0349116801752341, 0.219225623700508, 6.70986766051394, 1.40870148674351,
      0.776844701727224, -0.229125586817017, -0.880253292593084, -1.07616730906064,
      -1.34261388256935, 0.388675824210382, -0.826379273896893, -0.128643779679796,
      1.90896111193566, 3, "Q17", 0.010765549707629, 0.235969253934827,
      11.1851788539762, 1.93444294137124, -0.118041346348128, 0.522993351450851,
      0.175426970074183, -2.51482191654814, -1.77364906317985, 0.73278339616551,
      -1.38472452958368, -0.843381070417702, 3.26897126701572, 2,
      "Q18", 0.0836398395693419, 0.173865730656124, 4.9624706450656,
      -1.09667812039712, 0.454473970695061, -0.197019670939239, -0.0188796549681425,
      0.858103475609445, -2.12127716558844, 0.0367987675539059, 0.288487011876433,
      0.251056874711552, 1.54493451144655, 3, "Q19", 0.000657599477182315,
      0.310279176154643, 17.152155571815, 0.889658448488172, 0.0948774879412778,
      -0.920127320274627, -0.883329424741039, 0.818920808586217, -0.359196021149659,
      -0.306993554445993, -0.410978432133529, 0.430142578720574, 0.647025429008606,
      4, "Q20", 0.00250706066773324, 0.251704480785261, 16.417608546886
    )
  )
})

test_that("Model Summary (nominal responses, nominal2.csv)", {
  skip("Does not reproduce")
  table <- results[["results"]][["tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(
    table,
    list(
      2496.11691149247, 2798.21654635012, 52, 20, 62.6684301131213,
      50, 0.147671706203592
    )
  )
})

################################################################################
