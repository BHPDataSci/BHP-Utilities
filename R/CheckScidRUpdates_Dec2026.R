#' Check one analysis for updates to SciDataReportR 23.0.0
#'
#' Read an R script or the R chunks in an R Markdown or Quarto document.
#' The analysis is never run or edited. Bare function names are assumed to
#' refer to SciDataReportR. Dynamic calls and code in sourced files are not
#' resolved. Review results are prompts to check, not proof of a change.
#'
#' @param File Path to one UTF-8 .R, .Rmd or .qmd file.
#' @param OutputFile Optional path for a standalone .html report. By default
#'   the report is temporary. Check code excerpts before sharing it.
#' @param Open Open the report in the default browser. Set FALSE for scripts.
#' @return A data frame of findings. See attr(df_Review, "ReportFile") and
#'   attr(df_Review, "ReviewComplete") for the path and parsing status.
#' @examples
#' df_Review <- CheckScidRUpdates_Dec2026(here::here("BiomarkerAnalysis.qmd"))
CheckScidRUpdates_Dec2026 <- local({
  # Frozen against the version 23 NAMESPACE, NEWS, migration guide and Rd
  # argument descriptions. Keep these here so the GitHub loader can remove
  # its temporary directory and users need not install the target version.
  Target <- "23.0.0"

  Renamed <- c(
    AddToCodebook = "Codebook_AddVariable",
    AnalyzeFeatureDifferentialAbundance = "DifferentialAbundance_Analyze",
    AnalyzeFeatureMediation = "Mediation_AnalyzeFeatures",
    AnalyzeFeatureSetGSEA = "FeatureSet_AnalyzeGSEA",
    AnalyzeFeatureSetORA = "FeatureSet_AnalyzeORA",
    AnalyzeFeatureSetOutcomes = "FeatureSet_AnalyzeOutcomes",
    AnalyzeJointFeatureMediation = "Mediation_AnalyzeJointFeatures",
    AnnotateFeatureSignatures = "FeatureSet_AnnotateSignatures",
    ApplyNormativeTScores = "NormativeTScore_Apply",
    CalcPEERObj = "PEER_CreateObject",
    CalculatePathwayOverlap = "Pathway_CalculateOverlap",
    CheckSOMResiduals = "SOM_CheckResiduals",
    ClusterModelSelectionTable = "Cluster_ModelSelectionTable",
    CodebookMergeApp = "Codebook_MergeApp",
    CompareClusterMethodStability = "Cluster_CompareMethodStability",
    CompareClusterModels = "Cluster_CompareModels",
    CompareClusterStructure = "Cluster_CompareStructure",
    CompareDatasets = "Dataset_Compare",
    ComputeModuleFeatureSetEnrichment = "WGCNA_ComputeModuleFeatureSetEnrichment",
    ConfirmClusterMethodStability = "Cluster_ConfirmMethodStability",
    CreateAnomalyReviewQueue = "Anomaly_CreateReviewQueue",
    createBinaryMapping = "CreateBinaryMapping",
    CreateDataAnomalyReport = "Anomaly_CreateReport",
    CreateFeatureSetScoreObj = "FeatureSet_CreateScoreObject",
    CreateMCAObject = "MCA_CreateObject",
    CreateMScoreObject = "MScore_CreateObject",
    CreateNormativeTScoreModel = "NormativeTScore_CreateModel",
    CreatePCAObject = "PCA_CreateObject",
    CreateRCIObject = "RCI_CreateObject",
    CreateTSNEObj = "TSNE_CreateObject",
    CreateUMAPObj = "UMAP_CreateObject",
    CreateVariableTypesTemplate = "Codebook_CreateTemplate",
    CreateWGCNAObj = "WGCNA_CreateObject",
    CreateZScoreObject = "ZScore_CreateObject",
    DefaultClusterBenchmarkCandidates = "Cluster_DefaultBenchmarkCandidates",
    DetectDataAnomalies = "Anomaly_Detect",
    DetectLongitudinalAnomalies = "Anomaly_DetectLongitudinal",
    DiagnosticLikelihoodRatioTable = "DiagnosticLR_CreateTable",
    EvaluateBiomarkerPerformance = "Biomarker_EvaluatePerformance",
    ExplainSOMAssignment = "SOM_ExplainAssignment",
    ExploreDataAnomalies = "Anomaly_Explore",
    ExploreDatasetComparison = "Dataset_ExploreComparison",
    ExploreMergeValidation = "Merge_ExploreValidation",
    ExportAnomalyReviewQueue = "Anomaly_ExportReviewQueue",
    ExportClusterProbabilities = "Cluster_ExportProbabilities",
    ExtractPCAComponentSummary = "PCA_ExtractComponentSummary",
    FormatLeadingEdgeMembers = "FeatureSet_FormatLeadingEdgeMembers",
    FormattedDataDictionary = "Codebook_FormattedDictionary",
    getBinaryVars = "GetBinaryVars",
    getCatVars = "GetCatVars",
    getNumVars = "GetNumVars",
    ImportAnomalyReviewDecisions = "Anomaly_ImportReviewDecisions",
    MakeDataDictionary = "Codebook_MakeDictionary",
    merge_detail = "Merge_Detail",
    merge_summary_table = "Merge_SummaryTable",
    MergeCodebooks = "Codebook_Merge",
    MergeFragmentedRecords = "Merge_FragmentedRecords",
    PlotClusterComposition = "Cluster_PlotComposition",
    PlotClusterFitReview = "Cluster_PlotFitReview",
    PlotClusterMap = "Cluster_PlotMap",
    PlotClusterSilhouette = "Cluster_PlotSilhouette",
    PlotClusterSplits = "Cluster_PlotSplits",
    PlotDataAnomalyTrajectories = "Anomaly_PlotTrajectories",
    PlotDiagnosticLRForest = "DiagnosticLR_PlotForest",
    PlotDiagnosticLRHeatmap = "DiagnosticLR_PlotHeatmap",
    PlotFeatureModuleTraitHeatmap = "WGCNA_PlotModuleTraitHeatmap",
    PlotFeatureWGCNADendrogram = "WGCNA_PlotDendrogram",
    PlotFeatureWGCNASoftThreshold = "WGCNA_PlotSoftThreshold",
    PlotMaskRecovery = "Cluster_PlotMaskRecovery",
    PlotMembershipNovelty = "Cluster_PlotMembershipNovelty",
    PlotMergeValidation = "Merge_PlotValidation",
    PlotNoveltyCalibration = "Cluster_PlotNoveltyCalibration",
    PlotPathwayEnrichment = "Pathway_PlotEnrichment",
    PlotPathwayOverlapNetwork = "Pathway_PlotOverlapNetwork",
    plotPCA = "PCA_Plot",
    plotSigAssociations = "PlotSigAssociations",
    plotSigCorrelations = "PlotSigCorrelations",
    plotSigInteractions = "PlotSigInteractions",
    PlotSoftMembership = "SOM_PlotSoftMembership",
    PlotSOMMap = "SOM_PlotMap",
    PlotSOMMap3D = "SOM_PlotMap3D",
    PrepareMaskedProjection = "Cluster_PrepareMask",
    ProjectCluster = "Cluster_Project",
    ProjectFeatureSetScores = "FeatureSet_ProjectScores",
    ProjectPCA = "PCA_Project",
    ProjectPEER = "PEER_Project",
    ProjectRCI = "RCI_Project",
    ProjectUMAP = "UMAP_Project",
    ProjectZScore = "ZScore_Project",
    RefitSOMSensitivity = "SOM_RefitSensitivity",
    removeString = "RemoveString",
    reverseFactorLevels = "ReverseFactorLevels",
    safe_merge = "Merge_SafeMerge",
    SaveDataAnomalyExplorer = "Anomaly_SaveExplorer",
    ScreenBiomarkerPerformance = "Biomarker_ScreenPerformance",
    ScreenSOMGrid = "SOM_ScreenGrid",
    ScreenSOMGridStability = "SOM_ScreenGridStability",
    SelectSOMGrid = "SOM_SelectGrid",
    ShareableClusterModel = "Cluster_CreateShareableModel",
    SOMGridDecisionTable = "SOM_GridDecisionTable",
    SummarizeAnomalyDecisions = "Anomaly_SummarizeDecisions",
    UpdateCodebook = "Codebook_Update",
    ValidateMerge = "Merge_Validate",
    windsorize = "Winsorize"
  )

  Deprecated <- c(
    `%!in%` = "%notin%",
    AnalyzeLongitudinalFeatures = "FitLongitudinalMixedModels",
    BuildFeatureWGCNA = "WGCNA_CreateObject",
    CalcMScore = "MScore_CreateObject",
    CalcZScore = "ZScore_CreateObject",
    CreateMCATable = "MCA_CreateObject",
    CreateNormativeTScores = "NormativeTScore_CreateModel",
    CreatePCATable = "PCA_CreateObject",
    CreateSOMClusterModel = "CreateClusterModel_SOM_MClust",
    CreateZScorePlot = "PlotZScore",
    Make_DataDictionary = "Codebook_MakeDictionary",
    MakeCoxRegressionTable = "Survival_Analyze",
    Pipeline_SOM_MClust = "CreateClusterModel_SOM_MClust",
    Pipeline_SOMClust = "CreateClusterModel_SOM_MClust",
    PlotClusterBoxplot = "PlotGroupBoxplot",
    plotForestFromTable = "PlotForestFromTable",
    Project_SOMClust = "Cluster_Project",
    Project_ZScore = "ZScore_Project",
    ProjectSOMCluster = "Cluster_Project",
    UnivariateRegressionTable = "MakeUnivariateRegressionTable",
    ZScore_Plot = "PlotZScore"
  )

  Removed <- c(
    AnalysisDiagnostics = "Read $Diagnostics on the result object. Check $Overview and $ExcludedRows for coverage.",
    AnalyzeFeatureModuleTraits = "Use module eigengenes as predictors in your regression model.",
    AnalyzePCASignature = "Check the loadings and scoring method in PCA_CreateObject() before reusing a signature.",
    calculate_pathway_results = "Review the pathway analysis in MetabolomicsAnalyzeR.",
    CalculatePathwayLimits = "Use AssemblePlots() with CommonLimits.",
    CheckNoveltyCalibration = "Use Cluster_PlotNoveltyCalibration(object, return_data = TRUE)$CalibrationTable for the table.",
    Codebook_Combine = "Use Codebook_Merge() and review conflicts and the output structure.",
    CombineCodebooks = "Review conflicts in Codebook_Merge() before using the merged codebook.",
    CompareAnalysisResults = "Match estimates by variable and effect scale. Check sample sizes and unmatched rows.",
    CompareFeatureGroups = "Choose the test for the study design. For two independent groups, consider stats::t.test().",
    CompareTwoVisitChanges = "Pair the visits with PrepareVisitChanges() and model the changes separately.",
    ConfirmSOMGridStability = "Use SOM_ScreenGridStability() and check the grid selection.",
    createFacetLabels = "Internal. Use the labels attached to the variables.",
    CreatePathwayPlot_KT = "See MetabolomicsAnalyzeR::PlotPathway_KT().",
    Dataset_PlotComparison = "Use $Plots from Dataset_Compare(). For interactive plots, set interactive = TRUE when comparing the datasets.",
    DeriveFreesurferVolumes = "Load BHP Utilities and remove the SciDataReportR namespace from this call.",
    DifferentialAbundance_Plot = "Use $Plot or $Plots from DifferentialAbundance_Analyze(). Use plot(fit, contrast = ...) for a specific contrast.",
    FitFeatureRegressions = "Use MakeUnivariateRegressionTable(). For separate continuous models, check Standardization = \"predictor\", standardization_sample = \"model_complete\" and fdr_scope = \"per_outcome\". Confirm the same participants and predictors contribute.",
    FormatProjectionP = "Format the projection p-value directly. This helper is internal.",
    InspectCategoricalSummary = "Use PlotCategoricalDistributions() with Output = \"data\".",
    PlotCatInteractionEffectsMatrix = "Use PlotInteractionEffectsMatrix() and check the interaction test.",
    PlotClusterCentreHeatmap = "Review group summaries in PlotGroupHeatmap().",
    PlotClusterCentreProfile = "Review the profiles retained in the fitted object.",
    PlotClusterDiagnostic = "This helper is internal. Check the diagnostics in the fitted model.",
    PlotDatasetComparison = "Use $Plots from Dataset_Compare().",
    PlotFeatureDifferentialAbundance = "Use $Plot or $Plots from DifferentialAbundance_Analyze().",
    PlotGroupProfiles = "Review the profiles retained in your fitted object. This helper is internal.",
    PlotNumInteractionEffectsMatrix = "Use PlotInteractionEffectsMatrix() and check the simple slopes.",
    PlotPathway_KT = "See MetabolomicsAnalyzeR::PlotPathway_KT().",
    PlotVolcanoPanels = "Pass the individual plots to AssemblePlots().",
    PrepNumericData = "Internal. Check that columns supplied to a correlation analysis are numeric.",
    ReplaceMissingCode = "Check the other recoding instructions before using RevalueData().",
    ReValueFactors = "Check level ordering and recode delimiters in RevalueData().",
    ShareSensitivity = "This helper is internal. Review export sensitivity before sharing a model.",
    SOMMapSupport = "Review the support reported in the model fit table.",
    UpdateDataDictionary = "Use Codebook_Update() with RemoveMissing = FALSE to retain unmeasured variables.",
    WGCNA_AnalyzeModuleTraits = "Fit a regression using the non-grey columns of fit$EigengeneData."
  )

  Arguments <- list(
    Anomaly_CreateReport = c(Title = "title"),
    Anomaly_Explore = c(TopN = "top_n", Title = "title"),
    Anomaly_PlotTrajectories = c(TopN = "top_n"),
    AssessFeatureMissingness = c(missing_threshold = "max_missing"),
    Biomarker_EvaluatePerformance = c(PositiveLevel = "positive_level", OutcomeType = "outcome_type", Verbose = "verbose"),
    Biomarker_ScreenPerformance = c(PositiveLevel = "positive_level", OutcomeType = "outcome_type"),
    Cluster_CompareMethodStability = c(stability_seed = "seed_stability"),
    Cluster_PlotNoveltyCalibration = c(ReturnData = "return_data"),
    Codebook_AddVariable = c(CB = "codebook"),
    Codebook_CreateTemplate = c(DataFrame = "data"),
    Codebook_FormattedDictionary = c(DataFrame = "data", numdecimals = "digits"),
    Codebook_MakeDictionary = c(DataFrame = "data", numdecimals = "digits"),
    Codebook_Update = c(Dataframe = "data", Codebook = "codebook"),
    ConvertOrdinalToNumeric = c(Data = "data", Variables = "variables"),
    CreateBinaryMapping = c(Data = "data"),
    CreateClusterModel_MCA_MClust = c(mca_variance_threshold = "variance_threshold", components = "n_components"),
    CreateClusterModel_PCA_KMeans = c(components = "n_components", pca_variance_threshold = "variance_threshold"),
    CreateClusterModel_PCA_MClust = c(components = "n_components", pca_variance_threshold = "variance_threshold"),
    CreateStatisticsTable = c(Data = "data"),
    CreateSummaryTable = c(Data = "data", Variables = "variables", numdecimals = "digits", MissingThreshold = "max_missing"),
    Dataset_Compare = c(Keys = "keys"),
    Dataset_ExploreComparison = c(TopN = "top_n", Title = "title"),
    FeatureSet_AnalyzeGSEA = c(nperm = "n_perm"),
    GetBinaryVars = c(DataFrame = "data"),
    GetCatVars = c(DataFrame = "data"),
    GetNumVars = c(DataFrame = "data"),
    IQROutliers = c(df = "data", id = "id_var"),
    KeepEnv = c(Quiet = "quiet"),
    MakeComparisonTable = c(DataFrame = "data", CompVariable = "group_var", Variables = "variables", Covariates = "covariates", ValueDigits = "value_digits", pDigits = "p_digits", EffectSizeDigits = "effect_size_digits"),
    MakeFacetCatComparisonTable = c(DataFrame = "data", Variables = "variables", Covariates = "covariates", ValueDigits = "value_digits", pDigits = "p_digits", EffectSizeDigits = "effect_size_digits"),
    MakePairwiseHeatmap = c(p_adjust_method = "adjust_method"),
    MakeTable1 = c(DataFrame = "data", Variables = "variables"),
    MakeUnivariateRegressionTable = c(Data = "data", OutcomeVars = "outcome_vars", PredictorVars = "predictor_vars", Covars = "covariates", Standardize = "standardize", ReturnModels = "return_models"),
    MCA_CreateObject = c(minThresh = "variance_threshold", Data = "data", VarsToReduce = "variables", numComponents = "n_components"),
    Merge_ByClosestTime = c(MergeBy = "keys"),
    Merge_Detail = c(TopN = "top_n"),
    Merge_ExploreValidation = c(TopN = "top_n", Title = "title"),
    Merge_FragmentedRecords = c(df = "data"),
    Merge_PlotValidation = c(Interactive = "interactive"),
    Merge_Validate = c(Keys = "keys"),
    MScore_CreateObject = c(df = "data"),
    MultivariableRegressionTable = c(Data = "data", OutcomeVars = "outcome_vars", PredictorVars = "predictor_vars", Covars = "covariates", Standardize = "standardize"),
    NormativeTScore_Apply = c(df = "data"),
    NormativeTScore_CreateModel = c(df = "data"),
    PCA_CreateObject = c(imputeMethod = "ImputeMethod", Data = "data", VarsToReduce = "variables", minThresh = "variance_threshold", numComponents = "n_components", SuppressWarnings = "suppress_warnings"),
    PCA_Plot = c(t = "ColorType", Components = "component_indices", Title = "title"),
    PCA_Project = c(Data = "data", VarsToReduce = "variables"),
    PEER_CreateObject = c(VarsToReduce = "variables"),
    Plot2GroupStats = c(label_q = "Pthresh", Data = "data", Variables = "variables", GroupVar = "group_var", missing_threshold = "max_missing"),
    PlotAnovaRelationshipsMatrix = c(Data = "data", Covariates = "covariates"),
    PlotAssociations = c(DataFrame = "data"),
    PlotBetaProfile = c(AdjustMethod = "adjust_method"),
    PlotBlandAltman = c(DataFrame = "data"),
    PlotCategoricalDistributions = c(DataFrame = "data", Variables = "variables"),
    PlotChiSqCovar = c(Data = "data", xVars = "predictor_vars", yVars = "outcome_vars", covars = "covariates"),
    PlotContinuousDistributions = c(DataFrame = "data", Variables = "variables"),
    PlotCorrelationsHeatmap = c(Data = "data", xVars = "predictor_vars", yVars = "outcome_vars", covars = "covariates"),
    PlotDirectionalHeatmaps = c(Data = "data", xVars = "predictor_vars", yVars = "outcome_vars"),
    PlotEmbedding = c(Components = "component_indices"),
    PlotForestFromTable = c(TopN = "top_n", pSize = "p_size"),
    PlotGroupBoxplot = c(Data = "data", Variables = "variables", Codebook = "codebook", GroupLabel = "group_label", Palette = "palette", YLabel = "y_label", BaseSize = "base_size"),
    PlotInteractionEffectsContinuous = c(Data = "data", outcomeVar = "outcome_var", predictorVar = "predictor_var", covars = "covariates"),
    PlotInteractionEffectsMatrix = c(Data = "data", outcomeVars = "outcome_vars", predictorVars = "predictor_vars", covars = "covariates"),
    PlotMiningMatrix = c(Data = "data", OutcomeVars = "outcome_vars", PredictorVars = "predictor_vars", Covariates = "covariates"),
    PlotMissingData = c(DataFrame = "data", Variables = "variables"),
    PlotPairwiseMiningMatrix = c(p_adjust_method = "adjust_method"),
    PlotPartialRegressionScatter = c(DataFrame = "data", Covariates = "covariates"),
    PlotPhiHeatmap = c(Data = "data"),
    PlotPointCorrelationsHeatmap = c(Data = "data", Covariates = "covariates"),
    PlotPValueComparisons = c(Data = "data", GroupVariable = "group_var", Variables = "variables", missing_threshold = "max_missing"),
    PlotSigAssociations = c(DataFrame = "data"),
    PlotSigCorrelations = c(DataFrame = "data"),
    PlotSpiderChart = c(Data = "data", Variables = "variables", GroupVariable = "group_var", TooltipDigits = "tooltip_digits", MakeInteractive = "interactive", Palette = "palette", PointSize = "point_size", PlotTitle = "plot_title"),
    PlotSplitViolin = c(Group = "group_var", covars = "covariates"),
    PlotSwimmerTransitions = c(make_interactive = "interactive"),
    PlotTimeDistribution = c(Data = "data"),
    PlotTimeSwimmer = c(Data = "data", ID = "id_var", Codebook = "codebook", Time = "time_var", SortBy = "sort_by", TimeUnit = "time_unit", PointSize = "point_size", BaseSize = "base_size"),
    PlotVolcanoEffects = c(Data = "data", xVars = "predictor_vars", yVar = "outcome_var", Covariates = "covariates", Codebook = "codebook", AdjustMethod = "adjust_method", TopN = "top_n", OutcomeType = "outcome_type", ColorBy = "color_by"),
    PlotZScore = c(Data = "data", Variables = "variables"),
    RCI_CreateObject = c(Data = "data", Variables = "variables", ID = "id_var"),
    RCI_Project = c(Data = "data", ID = "id_var", Object = "object"),
    ReplaceMissingLabels = c(df = "data"),
    RevalueData = c(DatatoRevalue = "data", VarTypes = "codebook"),
    ReverseFactorLevels = c(df = "data"),
    SOM_ScreenGridStability = c(stability_seed = "seed_stability"),
    Survival_Analyze = c(Standardize = "standardize", ReturnModels = "return_models"),
    TSNE_CreateObject = c(VarsToReduce = "variables"),
    UMAP_CreateObject = c(VarsToReduce = "variables"),
    Winsorize = c(Data = "data"),
    ZScore_CreateObject = c(df = "data"),
    ZScore_Project = c(df = "data")
  )

  # Arguments with a unit change need a value conversion as well as a name.
  Conversions <- c("MCA_CreateObject.minThresh" = "percent",
                   "CreateClusterModel_MCA_MClust.mca_variance_threshold" = "percent",
                   "CreateSummaryTable.MissingThreshold" = "valid")
  Retired <- list(MCA_CreateObject = c("scale", "center"),
                  MakeTable1 = "AutoDetectDistribution", Cluster_Project = "missing_variables")

  # These are prompts for a person rerunning an older analysis. Avoid inferring
  # the contents of a data frame or the version used to create a saved result.
  ReviewNotes <- c(
    RevalueData = "If numeric codes were stored as factors, compare the recoded values and missing counts. Version 23 reads the printed values rather than the factor positions.",
    Merge_SafeMerge = "Check matches and exclusions for IDs with leading zeros. Character IDs such as 001 and 1 now remain distinct.",
    Codebook_Merge = "Check unresolved recoding conflicts. The first nonblank entry in source order is used unless strict = TRUE.",
    PCA_CreateObject = "Check the number and order of retained components before using earlier PC labels. Truncated fits now use total variance. Rotation is skipped for a single component.",
    RCI_CreateObject = "Multiple follow-ups now use a separate regression per visit. Compare the visit definitions and reference samples with the original fit.",
    FitLongitudinalMixedModels = "Check Coverage$Observed against Coverage$Measurements for exclusions from missing groups or covariates. Both formats require two time points.",
    MultivariableRegressionTable = "Check which terms are testable. BH correction includes testable coefficients across outcomes and covariates.",
    PlotVolcanoEffects = "Check the reference level and effect direction. The contrast uses the second observed factor level versus the first.",
    PlotBlandAltman = "Check the number of complete pairs. Missing values in unrelated columns no longer exclude a pair.",
    PlotZScore = "Compare tests for each outcome. Welch tests are now the default and small groups may remain visible.",
    PlotMiningMatrix = "Recheck findings near the cutoff. ANOVA and ANCOVA corrections use unrounded p-values.",
    PlotAnovaRelationshipsMatrix = "Review the selected tests. Unrounded p-values now determine the adjusted results and significance symbols.",
    PlotPairwiseMiningMatrix = "Check sparse categorical tests and Cramer's V. Two-by-two tables now use the uncorrected Pearson statistic.",
    PlotAssociations = "For sparse categorical data, verify which test CatMethod selects. The automatic rule now follows MakeComparisonTable().",
    MakePairwiseHeatmap = "Check contrast direction and adjustment. Named referents now give comparison minus referent. Stars default to raw p-values.",
    PlotBetaProfile = "FDR contains BH-adjusted values. For a different adjustment method, check Results$AdjustedPValue.",
    PlotCorrelationsHeatmap = "Check the BH family. Self-tests, failed adjustments and duplicate matrix-wide hypotheses are excluded. Adjusted Spearman correlations use residualized ranks."
  )

  Review <- function(name, values) {
    Has <- function(key) key %in% names(values)
    Matches <- function(key, choices) Has(key) && values[[key]] %in% choices
    notes <- unname(ReviewNotes[names(ReviewNotes) == name])
    if (name == "MakeComparisonTable") {
      adjusted <- Has("covariates") && !Matches("covariates", "NULL")
      if (!Matches("Parametric", "FALSE")) {
        if (adjusted && !Has("ancova_method")) {
          notes <- c(notes, "For adjusted continuous outcomes, check the HC3 ANCOVA default and degrees of freedom. Compare the analysis sample and confidence intervals.")
        } else if (!adjusted && !Has("anova_method")) {
          notes <- c(notes, "For three or more independent groups, check the Welch ANOVA default against the original analysis.")
        }
      }
      if (Matches("AddEffectSize", "TRUE")) {
        notes <- c(notes, "Use Results$effect_size for standardized effects. Estimates stay on the test scale. Recheck Cramer's V for categorical variables.")
      }
    }
    if (name == "GetBinaryVars" && Matches("Revalued", c("FALSE", "F")) && !Has("count_missing")) {
      notes <- "Raw binary selection now ignores missing values. Use count_missing = TRUE to reproduce the older selection."
    }
    if (name %in% c("Biomarker_EvaluatePerformance", "Biomarker_ScreenPerformance") &&
        (!Has("positive_level") || Matches("positive_level", "NULL"))) {
      notes <- "Confirm the positive outcome. Numeric levels follow numeric order. For codes 2 and 10, the default positive level is now 10."
    }
    if (name == "PlotCorrelationsHeatmap" && Has("covariates") &&
        Matches("method", c('"kendall"', "'kendall'")) && !Matches("covariates", "NULL")) {
      notes <- c(notes, "Adjusted Kendall correlations are unavailable. Review the method before rerunning.")
    }
    paste(notes, collapse = " ")
  }

  EmptyFindings <- function() {
    data.frame(File = character(), Line = integer(), EndLine = integer(),
               Column = integer(), Chunk = character(), Function = character(),
               Severity = character(), Issue = character(), OriginalCode = character(),
               SuggestedCode = character(), Explanation = character(),
               stringsAsFactors = FALSE)
  }

  # R reports columns in characters, with tabs at eight-column stops.
  # Translate once to offsets in the original text, including any indentation.
  Positions <- function(lines, df_Tokens) {
    offsets <- c(0L, cumsum(nchar(lines) + 1L))
    Position <- function(line, column) {
      for (i in grep("\t", lines, fixed = TRUE)) {
        at <- which(line == i)
        if (!length(at)) next
        chars <- strsplit(lines[i], "", fixed = TRUE)[[1L]]
        cols <- cumsum(rep(1L, length(chars)))
        for (tab in which(chars == "\t")) {
          tail <- tab:length(chars)
          cols[tail] <- cols[tail] + (8L - cols[tab] %% 8L) %% 8L
        }
        column[at] <- match(column[at], cols)
      }
      offsets[line] + column
    }
    df_Tokens$start <- Position(df_Tokens$line1, df_Tokens$col1)
    df_Tokens$end <- Position(df_Tokens$line2, df_Tokens$col2)
    df_Tokens
  }

  Unquote <- function(x) sub("^([`'\"])(.*)\\1$", "\\2", x)

  # Work from the actual call tokens. Only edit the name tokens within this
  # call, keeping comments, whitespace, nested expressions and strings intact.
  ScanCode <- function(lines, offset, label, Add, Incomplete) {
    source_text <- paste(lines, collapse = "\n")
    parsed <- tryCatch(parse(text = lines, keep.source = TRUE), error = identity)
    if (inherits(parsed, "error")) {
      msg <- strsplit(conditionMessage(parsed), "\n", fixed = TRUE)[[1L]][1L]
      location <- regmatches(msg, regexec("^.*?:([0-9]+):([0-9]+): (.*)$", msg))[[1L]]
      line <- if (length(location)) min(length(lines), as.integer(location[2L])) else 1L
      Incomplete(offset + line, label, if (length(location)) location[4L] else msg)
      return(invisible(NULL))
    }
    df_Tokens <- utils::getParseData(parsed)
    if (is.null(df_Tokens) || !nrow(df_Tokens)) return(invisible(NULL))
    df_Code <- Positions(lines, df_Tokens)
    children <- split(seq_len(nrow(df_Code)), df_Code$parent)
    parent <- match(df_Code$parent, df_Code$id)
    Kids <- function(i) children[[as.character(df_Code$id[i])]]
    Text <- function(i) {
      if (!length(i)) return(character())
      substring(source_text, df_Code$start[i], df_Code$end[i])
    }
    names_in_code <- Unquote(df_Code$text)
    calls <- which(df_Code$token == "SYMBOL_FUNCTION_CALL")
    quoted <- calls[names_in_code[calls] %in% c("quote", "expression", "substitute", "alist", "bquote")]
    skip <- parent[parent[quoted]]
    IsQuoted <- function(i) {
      if (!length(skip)) return(FALSE)
      while (!is.na(i)) {
        if (i %in% skip) return(TRUE)
        i <- parent[i]
      }
      FALSE
    }

    # Accumulate edits for nested calls from the inside out.
    edits <- list()
    blocked <- integer()
    Rewrite <- function(node, changes) {
      left <- df_Code$start[node]
      right <- df_Code$end[node]
      result <- Text(node)
      for (change in changes[order(vapply(changes, function(x) x$from, numeric(1)), decreasing = TRUE)]) {
        if (change$from < left || change$to > right) next
        result <- paste0(substr(result, 1L, change$from - left), change$value,
                         substring(result, change$to - left + 2L))
      }
      result
    }

    FindCall <- function(i) {
      if (IsQuoted(i)) return(NULL)
      name <- names_in_code[i]
      operator <- df_Code$token[i] == "SPECIAL"
      node <- if (operator) parent[i] else parent[parent[i]]
      if (is.na(node)) return(NULL)
      head <- if (operator) i else Kids(parent[i])
      qualified <- any(df_Code$token[head] %in% c("NS_GET", "NS_GET_INT"))
      if (qualified) {
        if (names_in_code[head[1L]] != "SciDataReportR") return(NULL)
      } else if (length(head) != 1L || name == "DeriveFreesurferVolumes") {
        return(NULL)
      }
      direct <- Kids(node)
      direct <- direct[df_Code$token[direct] != "COMMENT"]
      if (!operator && (length(direct) < 3L || df_Code$token[direct[2L]] != "'('")) return(NULL)
      original <- Text(node)
      Record <- function(severity, issue, explanation, suggestion = NA_character_) {
        Add(offset + df_Code$line1[node], offset + df_Code$line2[node], df_Code$col1[node], label,
            name, severity, issue, original, suggestion, explanation)
      }
      replacements <- list()
      Replace <- function(index, value, from = df_Code$start[index], to = df_Code$end[index]) {
        replacements[[length(replacements) + 1L]] <<- list(from = from, to = to, value = value)
      }
      canonical <- name
      issue <- reason <- character()
      severity <- "Deprecated"
      manual <- FALSE
      if (name %in% names(Removed)) {
        severity <- "Required change"
        issue <- "Function no longer exported"
        reason <- Removed[[name]]
        if (name == "DeriveFreesurferVolumes") {
          Replace(i, name, from = df_Code$start[node])
        } else if (name == "AnalysisDiagnostics" && length(direct) == 4L &&
                   df_Code$token[direct[3L]] == "expr" && grepl("^[.[:alpha:]_][.[:alnum:]_]*$", Text(direct[3L]))) {
          Replace(node, paste0(Text(direct[3L]), "$Diagnostics"))
        } else {
          manual <- TRUE
        }
      } else if (name %in% c(names(Renamed), names(Deprecated))) {
        required <- name %in% names(Renamed)
        canonical <- if (required) Renamed[[name]] else Deprecated[[name]]
        if (required) severity <- "Required change"
        issue <- if (required) "Renamed function" else "Deprecated function"
        reason <- sprintf("Use %s in place of %s.", canonical, name)
        Replace(i, if (startsWith(canonical, "%") && !operator) paste0("`", canonical, "`") else canonical)
      }

      # EQ_SUB belongs directly to this call, unlike arguments to nested calls.
      eq <- which(df_Code$token[direct] == "EQ_SUB")
      keys <- direct[eq - 1L]
      vals <- direct[eq + 1L]
      old <- names_in_code[keys]
      current <- old
      map <- Arguments[[canonical]]
      if (name == "PlotClusterBoxplot") map <- c(map, ClusterVar = "group_var", ClusterLabel = "group_label")
      changed <- which(old %in% names(map))
      current[changed] <- unname(map[old[changed]])
      if (length(changed)) {
        issue <- c(issue, "Deprecated arguments")
        for (j in changed) {
          Replace(keys[j], current[j])
          conversion <- Conversions[paste(canonical, old[j], sep = ".")]
          if (canonical == "PCA_Plot" && old[j] == "t") {
            val <- Text(vals[j])
            reason <- c(reason, "Set ColorType to auto, factor or continuous based on the variable being plotted.")
            if (grepl("^['\"](NULL|Factor|Continuous|Numeric)['\"]$", val)) {
              color <- switch(Unquote(val), "NULL" = "auto", "Factor" = "factor", "continuous")
              Replace(vals[j], encodeString(color, quote = '"'))
            } else {
              manual <- TRUE
            }
          } else if (is.na(conversion)) {
            reason <- c(reason, sprintf("Change %s to %s.", old[j], current[j]))
          } else {
            valid <- conversion == "valid"
            reason <- c(reason, if (valid)
              "Convert percent valid to proportion missing using (100 - MissingThreshold) / 100." else
              "Convert the old percentage to a proportion by dividing it by 100.")
            val <- Text(vals[j])
            number <- suppressWarnings(as.numeric(val))
            if (!is.finite(number) || number < 0 || number > 100 || (!valid && number == 0)) {
              manual <- TRUE
              reason <- c(reason, sprintf("Check %s before setting %s.", old[j], current[j]))
            } else {
              converted <- if (valid) (100 - number) / 100 else number / 100
              Replace(vals[j], format(converted, decimal.mark = ".", scientific = FALSE, trim = TRUE))
            }
          }
        }
        if (anyDuplicated(current)) {
          issue <- c(issue, "Conflicting arguments")
          severity <- "Required change"
          reason <- c(reason, "Keep only one value for each argument. Check which value the original analysis intended.")
          manual <- TRUE
        }
      }
      ignored <- intersect(old, Retired[[canonical]])
      if (length(ignored)) {
        issue <- c(issue, "Unused arguments")
        reason <- c(reason, paste("Review and remove", paste(ignored, collapse = ", "), "because the current function ignores it."))
        manual <- TRUE
      }
      if (length(changed) && any(df_Code$token[vals[changed]] != "expr")) {
        manual <- TRUE
        reason <- c(reason, "Check the missing argument value before updating this call.")
      }
      if (name == "MakeCoxRegressionTable") {
        if ("method" %in% current) {
          manual <- TRUE
          reason <- c(reason, "Confirm that the method is Cox regression.")
        } else {
          open <- direct[2L]
          Replace(open, if (length(direct) > 3L) '(method = "cox", ' else '(method = "cox"')
        }
      }
      if (length(issue)) {
        if (any(blocked > df_Code$start[node] & blocked <= df_Code$end[node])) {
          manual <- TRUE
          reason <- c(reason, "Review the nested call before copying this expression.")
        }
        suggestion <- NA_character_
        if (!manual) {
          candidate <- Rewrite(node, c(edits, replacements))
          valid <- tryCatch({ parse(text = candidate); TRUE }, error = function(e) FALSE)
          if (valid) suggestion <- candidate
        }
        if (is.na(suggestion)) blocked <<- c(blocked, df_Code$start[node]) else edits <<- c(edits, replacements)
        Record(severity, paste(issue, collapse = " / "), paste(reason, collapse = " "), suggestion)
      }
      notes <- Review(canonical, stats::setNames(Text(vals), current))
      if (nzchar(notes)) Record("Review results", "Check the analysis", notes)
    }
    known <- c(names(Renamed), names(Deprecated), names(Removed), names(Arguments),
               names(Retired), names(ReviewNotes), "GetBinaryVars", "MakeComparisonTable",
               "Biomarker_EvaluatePerformance", "Biomarker_ScreenPerformance")
    candidates <- c(calls[names_in_code[calls] %in% known],
                    which(df_Code$token == "SPECIAL" & df_Code$text == "%!in%"))
    for (i in rev(sort(candidates))) FindCall(i)
    invisible(NULL)
  }

  # Match the outer fence before looking inside. This skips non-R blocks,
  # including four-backtick examples that contain a literal R chunk.
  ScanDocument <- function(lines, Add, Incomplete) {
    fence <- ""
    in_comment <- FALSE
    count <- 0L
    is_r <- FALSE
    for (i in seq_along(lines)) {
      line <- trimws(lines[i])
      if (!nzchar(fence)) {
        if (startsWith(line, "<!--")) in_comment <- TRUE
        if (in_comment) {
          if (grepl("-->", line, fixed = TRUE)) in_comment <- FALSE
          next
        }
        opening <- regmatches(line, regexec("^(`{3,}|~{3,})(.*)$", line))[[1L]]
        if (!length(opening)) next
        fence <- opening[2L]
        header <- trimws(opening[3L])
        is_r <- grepl("^\\{[rR]([,[:space:]}]|$)", header)
        if (!is_r) next
        start <- i
        count <- count + 1L
        rest <- trimws(sub("^\\{[rR][,[:space:]]*", "", header))
        label <- trimws(sub("[,}].*$", "", rest))
        if (grepl("^label\\s*=", label)) label <- trimws(sub("^label\\s*=", "", label))
        if (!nzchar(label) || grepl("=", label, fixed = TRUE)) label <- paste("Chunk", count)
        label <- Unquote(label)
        if (!grepl("\\}\\s*$", header)) Incomplete(i, label, "Incomplete R chunk header.")
        next
      }
      if (startsWith(line, fence) && !nzchar(gsub(substr(fence, 1L, 1L), "", line, fixed = TRUE))) {
        if (is_r && i > start + 1L) {
          code <- lines[(start + 1L):(i - 1L)]
          ScanCode(code, start, label, Add, Incomplete)
        }
        fence <- ""
        is_r <- FALSE
      } else if (is_r && grepl("^#\\|\\s*label\\s*:", line)) {
        label <- Unquote(trimws(sub("^#\\|\\s*label\\s*:", "", line)))
      }
    }
    if (is_r) Incomplete(start, label, "Unclosed R chunk. Check the final fence.")
    count
  }

  ScanFile <- function(File, lines, script) {
    rows <- list()
    complete <- TRUE
    Add <- function(line, end, column, label, name, severity, issue, original, suggestion, reason) {
      rows[[length(rows) + 1L]] <<- data.frame(
        File = basename(File), Line = line, EndLine = end, Column = column, Chunk = label,
        Function = name, Severity = severity, Issue = issue, OriginalCode = original,
        SuggestedCode = suggestion, Explanation = reason, stringsAsFactors = FALSE,
        row.names = NULL
      )
    }
    Incomplete <- function(line, label, message) {
      complete <<- FALSE
      Add(line, line, NA_integer_, label, NA_character_, "Required change",
          "Incomplete review", NA_character_, NA_character_,
          paste("This section could not be checked.", message))
    }
    if (script) {
      ScanCode(lines, 0L, "R script", Add, Incomplete)
      count <- 1L
    } else {
      count <- ScanDocument(lines, Add, Incomplete)
      if (!count) Incomplete(1L, "Document", "No fenced R chunks found.")
    }
    df_Review <- if (length(rows)) do.call(rbind, rows) else EmptyFindings()
    df_Review <- df_Review[order(df_Review$Line, df_Review$Column), , drop = FALSE]
    rownames(df_Review) <- NULL
    attr(df_Review, "ReviewComplete") <- complete
    attr(df_Review, "Sections") <- count
    attr(df_Review, "TargetVersion") <- Target
    df_Review
  }


  # Escape every file-derived value. No analysis text goes into JavaScript,
  # and a saved copy needs neither an internet connection nor an asset folder.
  Escape <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    gsub('"', "&quot;", x, fixed = TRUE)
  }

  Styles <- r"(
    *{box-sizing:border-box}
    body{margin:0;background:#f5f7fa;color:#18344a;font:16px/1.5 -apple-system,BlinkMacSystemFont,'Segoe UI',sans-serif}
    main{max-width:1160px;margin:0 auto;padding:34px 32px}
    h1{margin:6px 0;font-size:clamp(1.5rem,4vw,2.1rem);line-height:1.25;overflow-wrap:anywhere}
    p{margin:8px 0 14px} header{border-top:5px solid #147674;padding-top:20px}
    .kicker,.label{font-size:12px;font-weight:700;letter-spacing:.09em;text-transform:uppercase;color:#216866}
    .meta,footer,#count,small{color:#4c6276;font-size:14px}
    .warning{background:#fff1db;color:#803809;padding:12px 16px;border-left:4px solid #bf6400}
    button,input{font:inherit;border:1px solid #bccbd6;background:white;border-radius:7px;color:inherit;padding:8px 14px}
    button,summary{cursor:pointer}button:hover{border-color:#227570;background:#f1fbfa}
    :focus-visible{outline:3px solid #2786a3;outline-offset:3px}
    nav{display:grid;grid-template-columns:repeat(4,1fr);gap:12px;margin:24px 0 18px}
    nav button{padding:13px 18px;text-align:left;font-weight:600}
    nav button[aria-pressed=true]{box-shadow:inset 0 0 0 2px #165a63;border-color:#165a63}
    strong{display:block;font-size:26px;line-height:1.3}
    .s1{--ink:#9a283c;--bg:#fbe9ed}.s2{--ink:#894309;--bg:#fff0dd}.s3{--ink:#69520f;--bg:#fff6cf}
    nav button,.badge{color:var(--ink,#18344a)}
    .tools,.bar{display:flex;gap:12px;align-items:center;justify-content:space-between;flex-wrap:wrap}
    input{width:min(100%,450px)}.tools{margin:6px 0 18px}
    details{border:1px solid #d6dfe7;background:white;border-radius:9px;margin:10px 0;overflow:hidden}
    summary{display:grid;align-items:center;gap:12px;grid-template-columns:154px minmax(110px,1fr) minmax(150px,1.6fr) minmax(130px,1.3fr) 14px;padding:17px 18px}
    summary::-webkit-details-marker{display:none}summary:after{content:'+';color:#166560;font-size:21px}
    details[open] summary:after{content:'−'}summary:hover,details[open] summary{background:#f8fbfc}
    summary > span{overflow-wrap:anywhere}small{display:block}
    .badge{background:var(--bg);font-size:14px;font-weight:650;border-radius:5px;padding:5px 9px;justify-self:start}
    .body{padding:10px 20px 18px;border-top:1px solid #dde6ed}.body p{max-width:85ch}
    .code{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(380px,100%),1fr));gap:14px}
    .pane{min-width:0}.bar{min-height:38px}
    pre{margin:5px 0 0;padding:15px;border-radius:6px;background:#f0f4f8;white-space:pre-wrap;overflow-wrap:anywhere;tab-size:4}
    pre,code{font:14px/1.65 ui-monospace,Menlo,Consolas,monospace}
    .suggested pre{background:#e9f6f1}.copy{font-size:14px;background:#116661;color:white;padding:5px 12px}
    .copy:hover{background:#104d50}footer{margin-top:26px;padding-top:14px;border-top:1px solid #cbd7df}
    [hidden]{display:none!important}
    @media(max-width:800px){main{padding:16px}nav{grid-template-columns:1fr 1fr;gap:8px}nav button{padding:10px;font-size:14px}
      summary{grid-template-columns:1fr 1fr;gap:8px}summary:after{display:none}input{width:100%}}
  )"

  Interactions <- r"(
    const filters = [...document.querySelectorAll('nav button')];
    const findings = [...document.querySelectorAll('details')];
    const search = document.querySelector('#search');
    const expand = document.querySelector('#expand');
    let selection = 'all';
    function update() {
      let shown = 0;
      const q = search.value.toLowerCase().trim();
      for (const item of findings) {
        item.hidden = !(selection === 'all' || item.classList.contains(selection)) ||
          !item.textContent.toLowerCase().includes(q);
        if (!item.hidden) shown++;
      }
      document.querySelector('#count').textContent = shown + ' of ' + findings.length + ' findings';
      document.querySelector('#none').hidden = shown !== 0;
      expand.disabled = shown === 0;
    }
    for (const button of filters) {
      button.onclick = () => {
        selection = button.dataset.filter;
        filters.forEach(b => b.setAttribute('aria-pressed', String(b === button)));
        update();
      };
    }
    search.oninput = update;
    expand.onclick = () => {
      const open = expand.textContent === 'Expand all';
      findings.forEach(item => { if (!item.hidden) item.open = open; });
      expand.textContent = open ? 'Collapse all' : 'Expand all';
    };
    for (const button of document.querySelectorAll('.copy')) {
      button.onclick = async () => {
        const pre = button.closest('.pane').querySelector('pre');
        try {
          await navigator.clipboard.writeText(pre.textContent);
          button.textContent = 'Copied';
        } catch {
          const range = document.createRange();
          range.selectNodeContents(pre);
          const selection = window.getSelection();
          selection.removeAllRanges();
          selection.addRange(range);
          try {
            if (!document.execCommand('copy')) throw new Error();
            button.textContent = 'Copied';
          } catch { button.textContent = 'Selected · copy manually'; }
        }
        setTimeout(() => { button.textContent = 'Copy code'; }, 2800);
      };
    }
    update();
  )"

  Report <- function(df_Review, filename) {
    levels <- c("Required change", "Review results", "Deprecated")
    counts <- c(nrow(df_Review), tabulate(match(df_Review$Severity, levels), nbins = 3L))
    cards <- paste0('<button data-filter="', c("all", "s1", "s2", "s3"),
                    '" class="s', 0:3, '" aria-pressed="', c("true", rep("false", 3)),
                    '"><strong>', counts, '</strong>', c("All findings", levels), '</button>')
    Finding <- function(i) {
      row <- df_Review[i, ]
      location <- if (row$Line == row$EndLine) paste("Line", row$Line) else
        paste0("Lines ", row$Line, "–", row$EndLine)
      title <- if (is.na(row$Function)) "Check source" else Escape(row$Function)
      original <- if (!is.na(row$OriginalCode)) paste0(
        '<div class="pane"><div class="bar label">Original code</div><pre>',
        Escape(row$OriginalCode), '</pre></div>') else ""
      suggested <- if (!is.na(row$SuggestedCode)) paste0(
        '<div class="pane suggested"><div class="bar"><span class="label">Suggested code</span>',
        '<button class="copy" aria-live="polite">Copy code</button></div><pre>',
        Escape(row$SuggestedCode), '</pre></div>') else ""
      paste0('<details class="s', match(row$Severity, levels), '"><summary>',
             '<span class="badge">', row$Severity, '</span><span>', location, '<small>',
             Escape(row$Chunk), '</small></span><span><code>', title, '</code></span><span>',
             Escape(row$Issue), '</span></summary><div class="body"><p>', Escape(row$Explanation),
             '</p><div class="code">', original, suggested, '</div></div></details>')
    }
    count <- attr(df_Review, "Sections")
    complete <- attr(df_Review, "ReviewComplete")
    coverage <- if (tolower(tools::file_ext(filename)) == "r") "R script" else
      paste(count, if (count == 1L) "R chunk" else "R chunks")
    c('<!doctype html><html lang="en"><head><meta charset="utf-8">',
      '<meta name="viewport" content="width=device-width, initial-scale=1">',
      paste0('<title>SciDataReportR review · ', Escape(filename), '</title><style>'),
      Styles, '</style></head><body><main><header>',
      '<div class="kicker">BHP Utilities &nbsp; / &nbsp; SciDataReportR update review</div>',
      paste0('<h1>', Escape(filename), '</h1><div class="meta">SciDataReportR ', Target,
             ' &nbsp; · &nbsp; ', coverage, ' &nbsp; · &nbsp; ', Sys.Date(), '</div></header>'),
      if (!complete) '<p class="warning"><b>Incomplete review.</b> Check the flagged sections before relying on this report.</p>',
      '<nav aria-label="Filter by severity">', cards, '</nav>',
      '<div class="tools"><input type="search" id="search" aria-label="Search findings" placeholder="Search functions, chunks or code">',
      '<span id="count" role="status"></span><button id="expand">Expand all</button></div>',
      if (nrow(df_Review)) '<p id="none" hidden>No findings match these filters.</p>' else
        '<p id="none">No known migration issues found in the code checked.</p>',
      vapply(seq_len(nrow(df_Review)), Finding, character(1)),
      '<footer>Open a finding to see the code and explanation. A call can have both a code change and a result to review.',
      '<p>This check reads the script or fenced R chunks without running them. It assumes unqualified names refer to SciDataReportR. Inline prose, dynamic calls and external scripts are outside the review. Compare estimates and sample sizes before using updated results.</p>',
      'Review code excerpts for identifiers and file paths before sharing.</footer></main>',
      '<script>', Interactions, '</script></body></html>')
  }

  function(File, OutputFile = NULL, Open = TRUE) {
    IsPath <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
    if (!IsPath(File) || !file.exists(File) || dir.exists(File) ||
        !tolower(tools::file_ext(File)) %in% c("r", "rmd", "qmd")) {
      stop("Supply one existing .R, .Rmd or .qmd file.", call. = FALSE)
    }
    if (!is.logical(Open) || length(Open) != 1L || is.na(Open)) {
      stop("Open must be TRUE or FALSE.", call. = FALSE)
    }
    if (is.null(OutputFile)) OutputFile <- tempfile("SciDataReportR-review-", fileext = ".html")
    if (!IsPath(OutputFile) || !grepl("[.]html?$", OutputFile, ignore.case = TRUE) ||
        !dir.exists(dirname(OutputFile)) || dir.exists(OutputFile)) {
      stop("Supply an HTML filename in an existing folder.", call. = FALSE)
    }
    if (file.exists(OutputFile) || isTRUE(nzchar(Sys.readlink(OutputFile), keepNA = TRUE))) {
      stop("The report path already exists. Choose a new HTML filename.", call. = FALSE)
    }
    if (any(readBin(File, "raw", n = file.size(File)) == as.raw(0))) {
      stop("Unexpected null bytes. Check the source encoding and save as UTF-8.", call. = FALSE)
    }
    lines <- readLines(File, warn = FALSE, encoding = "UTF-8")
    if (!all(validUTF8(lines))) stop("Save the source file as UTF-8 and try again.", call. = FALSE)
    if (length(lines)) lines[1L] <- sub("^\ufeff", "", lines[1L])
    df_Review <- ScanFile(File, lines, tolower(tools::file_ext(File)) == "r")
    html <- Report(df_Review, basename(File))
    writeLines(enc2utf8(html), OutputFile, useBytes = TRUE)
    path <- normalizePath(OutputFile, winslash = "/", mustWork = TRUE)
    attr(df_Review, "ReportFile") <- path
    if (Open) {
      encoded <- utils::URLencode(path, reserved = TRUE, repeated = TRUE)
      encoded <- gsub("%2F", "/", encoded, fixed = TRUE)
      encoded <- sub("^([A-Za-z])%3A/", "/\\1:/", encoded)
      utils::browseURL(paste0("file://", encoded))
    }
    df_Review
  }
})
