context("[IRT] Dichotomous Item Response Theory")

options("jaspRoundToPrecision" = function(x) signif(round(x, digits = 2), digits = 2))

# Consistency test 1, file: binary.csv, model: Rasch ###########################

options <- initIRTOptions("itemResponseTheoryDichotomous")
options$explanatoryText <- FALSE
options$emTolerance <- 0.0001
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristicItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$plotItemCharacteristicGroup <- TRUE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "Rasch"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$covariates <- list()
options$tableDifAnalysis <- TRUE
options$groupingVariable <- "Group"
options$tableDifAnalysisDifficulty <- TRUE
options$tableDifAnalysisDiscrimination <- TRUE
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryDichotomous", "binary.csv", options)

test_that("Differential Item Functioning (DIF) (Rasch, binary.csv)", {
  table <- results[["results"]][["tableDifAnalysis"]]
  # Windows and Linux likelihood statistics differ by up to 2.1e-8.
  likelihoodTolerance <- list(atol = 2.5e-8)
  jaspTools::expect_snapshot_table(
    table, "differential-item-functioning-dif-rasch-binary-csv",
    columns = list(aic = likelihoodTolerance, sabic = likelihoodTolerance,
                   x2 = likelihoodTolerance, p = list(rtol = 6e-8))
  )
})

test_that("Additional Fit Statistics (Rasch, binary.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-rasch-binary-csv")
})

test_that("Item Information (Rasch, binary.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-rasch-binary-csv")
})

test_that("Model Summary (Rasch, binary.csv)", {
  table <- results[["results"]][["tableSummary"]]
  # On macOS M2 differs by 8.64e-4. The p-value follows the chi-squared tail with 902 df.
  jaspTools::expect_snapshot_table(table, "model-summary-rasch-binary-csv",
                                  columns = list(m2 = list(atol = 1e-3), p = list(rtol = 1.2e-5)))
})

# Consistency test 2, file: binary2.csv, model: Rasch ##########################

options <- initIRTOptions("itemResponseTheoryDichotomous")
options$explanatoryText <- FALSE
options$emTolerance <- 0.0001
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristicItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$plotItemCharacteristicGroup <- TRUE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "Rasch"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryDichotomous", "binary2.csv", options)

test_that("Additional Fit Statistics (Rasch, binary2.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-rasch-binary2-csv")
})

test_that("Item Information (Rasch, binary2.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  # Near-zero difficulty estimates differ by up to 1.9e-9 across Windows and Linux.
  jaspTools::expect_snapshot_table(table, "item-information-rasch-binary2-csv",
                                  columns = list("Difficulty b" = list(atol = 2.5e-9)))
})

test_that("Model Summary (Rasch, binary2.csv)", {
  table <- results[["results"]][["tableSummary"]]
  # On macOS M2 differs by 1.31e-4. The p-value follows the chi-squared tail with 189 df.
  jaspTools::expect_snapshot_table(table, "model-summary-rasch-binary2-csv",
                                  columns = list(m2 = list(atol = 1.5e-4), p = list(rtol = 8e-6)))
})

# Consistency test 3, file: binary.csv, model: 2pl #############################

options <- initIRTOptions("itemResponseTheoryDichotomous")
options$explanatoryText <- FALSE
options$emTolerance <- 0.0001
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristicItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$plotItemCharacteristicGroup <- TRUE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "2PL"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$covariates <- list()
options$tableDifAnalysis <- TRUE
options$groupingVariable <- "Group"
options$tableDifAnalysisDifficulty <- TRUE
options$tableDifAnalysisDiscrimination <- TRUE
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryDichotomous", "binary.csv", options)

test_that("Differential Item Functioning (DIF) (2pl, binary.csv)", {
  table <- results[["results"]][["tableDifAnalysis"]]
  jaspTools::expect_snapshot_table(table, "differential-item-functioning-dif-2pl-binary-csv")
})

test_that("Additional Fit Statistics (2pl, binary.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-2pl-binary-csv")
})

test_that("Item Information (2pl, binary.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-2pl-binary-csv")
})

test_that("Model Summary (2pl, binary.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-2pl-binary-csv")
})

# Consistency test 4, file: binary2.csv, model: 2pl ############################

options <- initIRTOptions("itemResponseTheoryDichotomous")
options$explanatoryText <- FALSE
options$emTolerance <- 0.0001
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristicItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$plotItemCharacteristicGroup <- TRUE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "2PL"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryDichotomous", "binary2.csv", options)

test_that("Additional Fit Statistics (2pl, binary2.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-2pl-binary2-csv")
})

test_that("Item Information (2pl, binary2.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-2pl-binary2-csv")
})

test_that("Model Summary (2pl, binary2.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-2pl-binary2-csv")
})

# Consistency test 5, file: binary.csv, model: 3pl #############################

options <- initIRTOptions("itemResponseTheoryDichotomous")
options$explanatoryText <- FALSE
options$emTolerance <- 0.0001
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristicItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$plotItemCharacteristicGroup <- TRUE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "3PL"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryDichotomous", "binary.csv", options)

test_that("Additional Fit Statistics (3pl, binary.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-3pl-binary-csv")
})

test_that("Item Information (3pl, binary.csv)", {
  table <- results[["results"]][["tableItemStatistics"]]
  jaspTools::expect_snapshot_table(table, "item-information-3pl-binary-csv")
})

test_that("Model Summary (3pl, binary.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-3pl-binary-csv")
})

# Consistency test 6, file: binary2.csv, model: 3pl ############################

options <- initIRTOptions("itemResponseTheoryDichotomous")
options$explanatoryText <- FALSE
options$emTolerance <- 0.0001
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristicItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$plotItemCharacteristicGroup <- TRUE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "3PL"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryDichotomous", "binary2.csv", options)

test_that("Additional Fit Statistics (3pl, binary2.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-3pl-binary2-csv")
})

test_that("Item Information (3pl, binary2.csv)", {
  skip("Does not reproduce")
  table <- results[["results"]][["tableItemStatistics"]][["data"]]
  jaspTools::expect_equal_tables(
    table,
    list(
      -0.146892433065302, 0.966537456966073, 0.572756657002018, 3, "Q1",
      0.259072196423997, 0.0833908839461425, 4.02224381022189, -0.262805762661129,
      1.08006381097532, 4.64027613238988e-05, 5, "Q2", 0.475911300865684,
      0, 4.52976189979313, 0.236305982035246, 1.59764762846641, 3.30864463301996e-05,
      3, "Q3", 0.0890857493010215, 0.154626386480568, 6.51466995121757,
      1.69966705721332, 18.1557768739952, 0.437576807156044, 8, "Q4",
      0.331386230867123, 0.0537082285142825, 9.13075293357582, -0.136424003163538,
      2.90755760465753, 1.5944319228692e-05, 3, "Q5", 0.178477773691323,
      0.113999300050998, 4.91038854058126, -1.6466451714284, 0.619708242585515,
      0.000376786933550902, 4, "Q6", 0.0125604302825832, 0.211296937374358,
      12.7506935657815, -0.682935786101285, 0.232626069961233, 0.00164360414964464,
      8, "Q7", 0.262403229209318, 0.0720952413950247, 10.0375077420683,
      2.22075151022514, 0.848981838681522, 0.119880190877167, 3, "Q8",
      0.360820026756083, 0.0375113925930117, 3.20684437241726, 0.290962170296299,
      30.3625821165254, 0.836423855548854, 0, "Q9", "NaN", "NaN",
      "NaN", 1.79592099632069, 2.2632431400451, 0.308105409359825,
      6, "Q10", 0.19648887833553, 0.0942898595525247, 8.61382981864384,
      0.035160849246651, 1.42575957118616, 0.207154450879904, 5, "Q11",
      0.0536612152256213, 0.155015237614538, 10.8872823537094, 0.136823006246252,
      6.53860672379508, 1.50966750461797e-05, 1, "Q12", 0.0631596570946981,
      0.223716697439183, 3.45240887494166, 1.38226464329981, 17.8790386663263,
      0.308838974807598, 5, "Q13", 0.013307976014119, 0.195781162490918,
      14.3909145786423, 1.20280587643497, 12.7512343351675, 0.575483975867749,
      6, "Q14", 0.528328366889789, 0, 5.12148984511239, -0.814481089574208,
      2.65101347845542, 8.36491706087968e-05, 1, "Q15", 0.0284177862739553,
      0.278572948538991, 4.80254149522766, -0.684218095177725, 1.21647219585552,
      0.00101900468356004, 4, "Q16", 0.163574409292424, 0.113375020528978,
      6.51936347486943, 1.17496306222254, 0.613919655899343, 8.6680728646815e-05,
      6, "Q17", 0.212260971030603, 0.0897754373619475, 8.36953097113751,
      0.0101183469886922, 0.916412382185355, 7.38348043348495e-05,
      5, "Q18", 0.71799171101759, 0, 2.88317032170923, 1.0140257667306,
      16.222396135675, 0.532176823808941, 6, "Q19", 0.192831473258365,
      0.0953479688895243, 8.67282314037916, -1.27146807761978, 0.265313040300518,
      0.0425122528370684, 6, "Q20", 0.334641908089458, 0.0538689411032895,
      6.85314766778336
    )
  )
})

test_that("Model Summary (3pl, binary2.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-3pl-binary2-csv")
})

# Consistency test 7, file: binary.csv, model: 4pl #############################

options <- initIRTOptions("itemResponseTheoryDichotomous")
options$explanatoryText <- FALSE
options$emTolerance <- 0.0001
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristicItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$plotItemCharacteristicGroup <- TRUE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "4PL"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22", "Q23", "Q24", "Q25", "Q26", "Q27", "Q28", "Q29", "Q30", "Q31", "Q32", "Q33", "Q34", "Q35", "Q36", "Q37", "Q38", "Q39", "Q40", "Q41", "Q42", "Q43")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryDichotomous", "binary.csv", options)

test_that("Additional Fit Statistics (4pl, binary.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-4pl-binary-csv")
})

test_that("Item Information (4pl, binary.csv)", {
  skip("Does not reproduce")
  table <- results[["results"]][["tableItemStatistics"]][["data"]]
  jaspTools::expect_equal_tables(
    table,
    list(
      -1.19527109795163, 2.04619158162465, 2.5220064614277e-05, 0.801797418085518,
      9, "Q1", 0.107821448541665, 0.0784651594713966, 14.4302810632688,
      0.502345325561257, 7.48587947573003, 0.196181268458914, 0.915942734642142,
      9, "Q2", 0.341947538977795, 0.035416390622188, 10.1063108791884,
      -0.464175586640837, 1.63227499798451, 2.7247495620994e-05, 0.999987354894002,
      8, "Q3", 0.652172558093341, 0, 5.9558939168857, -1.27217989214561,
      1.62615743377799, 3.83213017457169e-05, 0.999994290888759, 5,
      "Q4", 0.0269654078055508, 0.124890793950572, 12.6428781026661,
      0.127087264332577, 1.17772151567555, 2.84751369256861e-05, 0.680576088262359,
      11, "Q5", 0.864949484016329, 0, 6.12420690406739, -0.0268762114327477,
      38.3823877823373, 0.22417673125628, 0.843632295327953, 7, "Q6",
      0.116100685584575, 0.0815037835437645, 11.5570065781169, -0.96660344520661,
      0.930436225215547, 6.26828067276669e-05, 0.999929407203298,
      10, "Q7", 0.0732552793009962, 0.0848193804240173, 17.0504407496039,
      -0.270327631973072, 1.67255877889699, 0.150382548592529, 0.99999152573859,
      8, "Q8", 0.541137682351863, 0, 6.95830683376766, -0.0779703629280668,
      1.36175872309365, 1.80048606530954e-05, 0.999972153042357, 10,
      "Q9", 0.32266732487472, 0.0386254661967642, 11.462088106139,
      -0.338585658900348, 50.2261829044935, 0.245195406117604, 0.856459551465303,
      8, "Q10", 0.104891303469399, 0.0815035454763116, 13.207977093364,
      -0.0424617240303241, 2.31852264434542, 0.130486625260352, 0.831525871668328,
      10, "Q11", 0.329675069620358, 0.0373435209083218, 11.3666477827537,
      -0.453059127756062, 3.53636449818669, 3.69001524036654e-05,
      0.755422973594255, 9, "Q12", 0.237190223407606, 0.0542291184259228,
      11.5937832055929, -0.151996474596934, 43.1314526947603, 0.500855802174386,
      0.976015212942748, 6, "Q13", 0.234663644381016, 0.0590057653607826,
      8.0472280433373, -0.292876565891354, 5.91127326047833, 0.38365638384334,
      0.922226593600642, 8, "Q14", 0.780808129047748, 0, 4.78002201559293,
      -0.209242589787073, 5.06297250794574, 0.624905028525748, 0.948561598569412,
      8, "Q15", 0.398038320030851, 0.0217709853702402, 8.37159703032911,
      -1.23252177604441, 1.36813594264538, 5.60047693805664e-05, 0.999985725012489,
      7, "Q16", 0.151982175013299, 0.0734974161785791, 10.7056829468601,
      -0.0191631222390125, 0.5427969382993, 0.000664756123774943,
      0.999496657398871, 14, "Q17", 0.265903010265378, 0.0453355790567453,
      16.8198918073791, -0.668236732907446, 1.51274456484405, 3.23519909738716e-05,
      0.888749209232099, 9, "Q18", 0.42863291876986, 0.0103295252481675,
      9.09410859901393, 0.351981835033319, 2.05937381576462, 0.201909127820686,
      0.999974193500102, 10, "Q19", 0.585267706038353, 0, 8.44692800977408,
      0.499471392721254, 1.9421487239134, 0.111163984285872, 0.999982189122762,
      10, "Q20", 0.642868470207492, 0, 7.85632585959849, -0.129869946766355,
      54.8489001615127, 0.0964554477880284, 0.82033421641952, 6, "Q21",
      0.0615383445401122, 0.101178076685031, 12.0193578825891, -0.305422634856035,
      58.8721396289606, 0.322789992473999, 0.670188743420129, 11,
      "Q22", 0.273094258843689, 0.0463639985190529, 13.3172907466514,
      -0.509187480620718, 36.6253988111661, 0.165157579871558, 0.637162342804259,
      13, "Q23", 0.340192879760382, 0.0342105820518844, 14.4910436395948,
      -0.88448667073611, 46.7818108398618, 6.89155741561197e-06, 0.429484214777094,
      13, "Q24", 0.320301153385475, 0.0375398067089922, 14.7953680497916,
      -0.762731284880245, 2.08100639384741, 7.24949781159518e-05,
      0.999996228844147, 6, "Q25", 0.00179322711927094, 0.160012454925397,
      21.0551436099763, -0.57029399227146, 1.75779492688776, 2.01126329920667e-05,
      0.85829633474832, 9, "Q26", 0.318187375401103, 0.0400084641140115,
      10.4117972910722, 0.46340519624631, 2.79679976949229, 0.311951195932706,
      0.99999051618735, 11, "Q27", 0.0698580686828222, 0.0836352347879286,
      18.5404509928784, 0.674056258242842, 0.809671175677051, 0.16186118972384,
      0.999479443275233, 13, "Q28", 0.0627354054289184, 0.081922464230349,
      21.5501836454598, 0.70770836043022, 39.0644650888215, 0.338273154884913,
      0.999993255628656, 12, "Q29", 0.226752707188049, 0.0527699898527411,
      15.2747740709727, 1.07979601018867, 27.5633614462627, 0.157522047510369,
      0.870422147913979, 7, "Q30", 0.0794628994758363, 0.0912442138389618,
      12.7112974995359, -0.34911853680878, 3.98478622560886, 0.0868103328836352,
      0.60709608523356, 12, "Q31", 0.60574588475898, 0, 10.1164423630037,
      0.459204517818275, 2.27113818696339, 5.57667055476308e-06, 0.999945937247103,
      8, "Q32", 0.3590996565507, 0.0320235004868963, 8.80399559341245,
      -0.0985507195458111, 54.8027227956632, 0.277674565287057, 0.766323149857726,
      9, "Q33", 0.14035824559973, 0.071605962994274, 13.5223790918495,
      0.755499606865486, 1.18575187575389, 0.454915206172935, 0.999940938066897,
      11, "Q34", 0.515874249943479, 0, 10.1620283642173, 0.614357167013484,
      33.0995487592598, 0.384736945889682, 0.999995713888664, 11,
      "Q35", 0.489859975929551, 0, 10.45639996732, -0.389456895303074,
      1.3590334280243, 3.15438072110859e-05, 0.919275251505518, 10,
      "Q36", 0.564014705556634, 0, 8.66654570295417, -2.08160603869119,
      0.711820220135184, 0.0110871106621568, 0.911345740439862, 10,
      "Q37", 0.0735333994380835, 0.0847428526196845, 17.0377240487191,
      -1.00302252758323, 0.957658617105512, 7.97227975265606e-05,
      0.999974711099736, 9, "Q38", 0.568504246264531, 0, 7.66229104522188,
      -0.891283584665222, 45.8267684938382, 0.236782917962859, 0.947067347144437,
      2, "Q39", 0.166593791212624, 0.0899090707084935, 3.58439363515032,
      1.68088465456798, 23.4634823616382, 0.080329403618657, 0.999935321373809,
      4, "Q40", 0.251746927155155, 0.0590347713323183, 5.36616085669357,
      -0.294345394070301, 53.8310967894179, 2.78186103973457e-06,
      0.256493456441306, 5, "Q41", 0.0203183582073595, 0.130533070644443,
      13.3490524406149, -0.887222195838198, 43.1906355172925, 9.83995824156112e-06,
      0.381785082491502, 13, "Q42", 0.116786353468516, 0.0698072749837657,
      19.2082728861997, -0.760059709721915, 3.51500449671219, 2.2485182907563e-05,
      0.557790100899884, 12, "Q43", 0.204854690745366, 0.0561716276790103,
      15.7105760651846
    )
  )
})

test_that("Model Summary (4pl, binary.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-4pl-binary-csv")
})

# Consistency test 8, file: binary2.csv, model: 4pl ############################

options <- initIRTOptions("itemResponseTheoryDichotomous")
options$explanatoryText <- FALSE
options$emTolerance <- 0.0001
options$tableFitStatistics <- TRUE
options$tableFitStatisticsCI <- 0.95
options$tableItemStatistics <- TRUE
options$tableParameterEstimates <- FALSE
options$plotHistogramAbility <- TRUE
options$plotTestInformation <- TRUE
options$plotItemInformationItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$plotItemInformationLabels <- FALSE
options$plotItemCharacteristicItems <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$plotItemCharacteristicGroup <- TRUE
options$plotItemCharacteristicLabels <- FALSE
options$plotPriorPosterior <- FALSE
options$plotPriorPosteriorLabels <- FALSE
options$model <- "4PL"
options$items <- c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20")
options$covariates <- list()
options$seed <- 1
options$emIterations <- 2000
set.seed(1)
results <- runAnalysis("itemResponseTheoryDichotomous", "binary2.csv", options)

test_that("Additional Fit Statistics (4pl, binary2.csv)", {
  table <- results[["results"]][["tableFitStatistics"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-statistics-4pl-binary2-csv")
})

test_that("Item Information (4pl, binary2.csv)", {
  skip("Does not reproduce")
  table <- results[["results"]][["tableItemStatistics"]][["data"]]
  jaspTools::expect_equal_tables(
    table,
    list(
      -0.516835524880631, 53.7270974237299, 0.54330127446293, 0.905562878878879,
      1, "Q1", 0.171546745293163, 0.13320035689766, 1.86937441880553,
      -0.483634424921032, 2.89324076176843, 1.35617485090429e-05,
      0.839124676547814, 3, "Q2", 0.613879851865128, 0, 1.80485109801346,
      -0.125519327534892, 2.2704513886206, 1.38257395791751e-05, 0.807843803810123,
      2, "Q3", 0.038688769618147, 0.214390731971354, 6.50441182361087,
      -1.70478505206717, 47.5997732699023, 3.7672523013978e-07, 0.487199441083752,
      7, "Q4", 0.175057711448606, 0.0972803893662705, 10.2459716352518,
      -0.390864725575515, 4.74648336311153, 3.79461196663932e-06,
      0.85898062645667, 3, "Q5", 0.115040291932619, 0.141192999630874,
      5.93051308228031, -1.4407492000014, 26.2388498589184, 8.66469352473149e-06,
      0.783263159338693, 3, "Q6", 0.0064386849885902, 0.251455234758274,
      12.2947710578388, -1.70250141205652, 47.5624974656754, 9.06429062560076e-06,
      0.572004967206708, 6, "Q7", 0.36875694362495, 0.0415644081759424,
      6.50791440794281, 0.725658216975978, 29.8121111634672, 0.128425495824532,
      0.680527728005031, 1, "Q8", 0.112216234882306, 0.17628414978652,
      2.52272897183185, 0.135486863634035, 40.1651008940763, 0.81629017447498,
      0.999998345390905, 0, "Q9", "NaN", "NaN", "NaN", 1.36087039203878,
      27.9793013466495, 0.296974746246249, 0.999951998075809, 4, "Q10",
      0.0976014163253728, 0.139978702139172, 7.84043126230315, -0.450185615366541,
      1.09821912682485, 2.4992248199532e-05, 0.999974196628347, 5,
      "Q11", 0.0677443444715244, 0.146767478719353, 10.2774697383608,
      -0.126697459395523, 48.1840139012519, 1.70716457304508e-06,
      0.842539972030721, 1, "Q12", 0.166070757820103, 0.136879160058736,
      1.91805931846087, 1.09715969713165, 19.2921409978608, 0.258160960434399,
      0.999991805290512, 3, "Q13", 0.0605618945668149, 0.172732549380883,
      7.38597044149601, -0.102444002134771, 52.266688354266, 0.490546496005589,
      0.728526926663286, 5, "Q14", 0.411616498623333, 0.0119624296047381,
      5.03505943190184, -0.791548360903507, 3.06489189950315, 7.04539422760357e-06,
      0.999994849375535, 0, "Q15", "NaN", "NaN", "NaN", -0.706333128433553,
      25.3107601123175, 0.26843645895447, 0.772288129528126, 3, "Q16",
      0.173442854919768, 0.115988084289606, 4.9776256474844, -0.811295686041314,
      35.9011180427978, 3.39583958652081e-06, 0.42141086589777, 5,
      "Q17", 0.0567203017110647, 0.153104046797252, 10.7430080406953,
      -0.476268589817363, 51.5975507083229, 0.0913612345996084, 0.669774420807043,
      3, "Q18", 0.361038286194402, 0.0373734950590482, 3.20532638554052,
      0.728581625761746, 34.9771933719655, 0.474522175234437, 0.999993442139624,
      5, "Q19", 0.227598094401548, 0.0882406202813509, 6.9076697315712,
      -1.70073949549541, 47.7875332834881, 9.03504068594659e-06, 0.635572684443006,
      6, "Q20", 0.143313034640576, 0.110406094043093, 9.58371464694456
    )
  )
})

test_that("Model Summary (4pl, binary2.csv)", {
  table <- results[["results"]][["tableSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary-4pl-binary2-csv")
})

################################################################################
