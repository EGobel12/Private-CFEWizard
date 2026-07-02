package cfe.calc;

import java.io.BufferedReader;
import java.io.File;
import java.io.FileReader;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.logging.Logger;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.apache.commons.io.FileUtils;
import org.apache.poi.openxml4j.util.ZipSecureFile;
import org.apache.poi.xssf.usermodel.XSSFSheet;
import org.apache.poi.xssf.usermodel.XSSFWorkbook;

import com.opencsv.CSVReader;

import cfe.model.CfeResults;
import cfe.model.CfeResultsFileType;
import cfe.model.CfeResultsSheets;
import cfe.model.CfeResultsType;
import cfe.model.DiagnosisType;
import cfe.model.VersionNumber;
import cfe.services.CfeResultsService;
import cfe.utils.CohortDataTable;
import cfe.utils.DataTable;
import cfe.utils.FileUtil;
import cfe.utils.GeneExpressionFile;
import cfe.utils.WebAppProperties;


public class TestingScoresCalc {

	private static final Logger log = Logger.getLogger(TestingScoresCalc.class.getName());
	
	private static final String END_OF_PHENES_MARKER   = "END_OF_PHENES";
	private static final String START_OF_PHENES_MARKER = "START_OF_PHENES";
	
	// study types
	public static final String CROSS_SECTIONAL = "cross-sectional";
	public static final String LONGITUDINAL    = "longitudinal";
	
	// test types
	public static final String STATE      = "state";
	public static final String FIRST_YEAR = "first-year";     // first year hospitalizations
	public static final String FUTURE     = "future";         // future hospitalizations

	private Map<String, Object> webSession;

    private File geneExpressionCsv;
    private String geneExpressionCsvContentType;
    private String geneExpressionCsvFileName;

    private File updatedPredictorListCsv;
    private String updatedPredictorListCsvContentType;
    private String updatedPredictorListCsvFileName;
    private String updatedPredictorListTempFile;

    private File updatedMasterSheetCsv;
    private String updatedMasterSheetCsvContentType;
    private String updatedMasterSheetCsvFileName;
    private String updatedMasterSheetTempFile;
    
	private Long testingDataId;
	private List<CfeResults> cfeResults;
	
	private String predictorListFile;
	private String testingMasterSheetFile;
	   
	private CfeResults testingData;
    private String scriptDir;
    private String scriptFile;
    
    private List<String> genesNotFoundInPrioritization = new ArrayList<String>();
    private String scriptOutput;
    private String tempDir;
    private String testingScoringCommand;
    
    private double scoreCutoff = 8.0;
    private double comparisonThreshold = 0.0001;
    
    private ArrayList<String> phenes;

    private Date scoresGeneratedTime;
    
    private boolean stateCrossSectional;
    private boolean stateLongitudinal;
    
    private String predictionPhene;
    private Double predictionPheneHighCutoff;
    private Double predictionComparisonThreshold;
    
    private boolean firstYearCrossSectional;
    private boolean firstYearLongitudinal;

    private boolean futureCrossSectional;
    private boolean futuretLongitudinal;
    
    private String finalMasterSheetFile;
    
    private String predictionOutputFile;
    
    // R script output text
    private String rScriptOutputStateCrossSectional;
    private String rScriptOutputStateLongitudinal;

    private String rScriptOutputFirstYearCrossSectional;
    private String rScriptOutputFirstYearLongitudinal;
    
    private String rScriptOutputFutureCrossSectional;
    private String rScriptOutputFutureLongitudinal;
    
    // R script output files
    private String rScriptOutputFileStateCrossSectional;
    private String rScriptOutputFileStateLongitudinal;

    private String rScriptOutputFileFirstYearCrossSectional;
    private String rScriptOutputFileFirstYearLongitudinal;
    
    private String rScriptOutputFileFutureCrossSectional;
    private String rScriptOutputFileFutureLongitudinal;
    
    // R script commands
    private String rCommandStateCrossSectional;
    private String rCommandStateLongitudinal;
    private String rCommandFirstYearCrossSectional;
    private String rCommandFirstYearLongitudinal;
    private String rCommandFutureCrossSectional;
    private String rCommandFutureLongitudinal;
    
    private Long cfeResultsId;

    private String diagnosisType;
	
    
	public CfeResults calculate(
	        CfeResults testingCohorts,
	        double scoreCutoff,
	        double comparisonThreshold,
	        File geneExpressionCsv,
	        String geneExpressionCsvFileName,
	        File updatedPredictorListCsv,
	        String updatedPredictorListCsvFileName,
	        File updatedMasterSheetCsv,
	        String updatedMasterSheetCsvFileName,
	        
	        boolean stateCrossSectional,
	        boolean stateLongitudinal,
	        boolean firstYearCrossSectional,
	        boolean firstYearLongitudinal,
	        boolean futureCrossSectional,
	        boolean futuretLongitudinal,
	        
            String predictionPhene,
            Double predictionPheneHighCutoff,
            Double predictionComparisonThreshold,
            String diagnosisType,
            
            Double testingAllScore,
            Double testingGenderScore,
            Double testingGenderDiagnosisScore
            
	) throws Exception {
	    
	    this.testingData               = testingCohorts;
	    
	    this.scoreCutoff               = scoreCutoff;
	    this.comparisonThreshold       = comparisonThreshold;
	    
        this.geneExpressionCsv         = geneExpressionCsv;
        this.geneExpressionCsvFileName = geneExpressionCsvFileName;
        
        this.updatedPredictorListCsv         = updatedPredictorListCsv; 
        this.updatedPredictorListCsvFileName = updatedPredictorListCsvFileName;
	    
        this.updatedMasterSheetCsv         = updatedMasterSheetCsv;
        this.updatedMasterSheetCsvFileName = updatedMasterSheetCsvFileName;
        
        this.stateCrossSectional     = stateCrossSectional;
        this.stateLongitudinal       = stateLongitudinal;
        this.firstYearCrossSectional = firstYearCrossSectional;
        this.firstYearLongitudinal   = firstYearLongitudinal;
        this.futureCrossSectional    = futureCrossSectional;
        this.futuretLongitudinal     = futuretLongitudinal;
        
        this.predictionPhene               = predictionPhene;
        this.predictionPheneHighCutoff     = predictionPheneHighCutoff;
        this.predictionComparisonThreshold = predictionComparisonThreshold;
        
        this.diagnosisType = diagnosisType;
        
        
        log.info("Testing calculation diagnosis type: " + diagnosisType);
        CfeResults cfeResults = null;
        
        if (testingData == null) {
            throw new Exception("No testing cohorts specified for testing scores calculation.");
        }
        
        this.testingDataId = testingData.getCfeResultsId();
        if (testingDataId == null) {
            throw new Exception("The testing cohorts specified do not have an ID.");    
        }
        
        GeneExpressionFile.checkFile(this.geneExpressionCsv);
        
        if (!this.geneExpressionCsvFileName.endsWith(".csv")) {
            throw new Exception("This gene expression file \"" + this.geneExpressionCsvFileName + "\" is not a .csv file.");
        }


        if (!this.stateCrossSectional && !this.stateLongitudinal && !this.firstYearCrossSectional && !this.firstYearLongitudinal
                && !this.futureCrossSectional && !this.futuretLongitudinal) {
            String message = "No testing calculations were specified.";
            throw new Exception(message);    
        }

        //testingData = CfeResultsService.get(testingDataId);
        //if (testingData == null) {
        //    throw new Exception("Unable to retrieve testing data for ID " + testingDataId + ".");
        //}

        XSSFWorkbook workbook = testingData.getResultsSpreadsheet();
        if (workbook == null) {
            throw new Exception("Unable to retrieve resulta workbook for testing data ID " + testingDataId + ".");
        }

        XSSFSheet sheet = workbook.getSheet(CfeResultsSheets.COHORT_DATA);
        if (sheet == null) {
            String message = "Could not find sheet \"" + CfeResultsSheets.COHORT_DATA + "\""
                    + " for testing scoring data workbook.";
            throw new Exception(message);
        }

        CohortDataTable cohortDataTable = new CohortDataTable();
        cohortDataTable.setKey(null);
        cohortDataTable.initializeToWorkbookSheet(sheet);
        // cohortDataTable.setKey("Subject Identifiers.AffyVisit");

        phenes = new ArrayList<String>();
        phenes.add("");
        phenes.addAll(cohortDataTable.getPheneList());

        //--------------------------------------------
        // Create predictor list
        //--------------------------------------------
        DataTable predictorList = this.createPredictorList(this.testingDataId, diagnosisType);
        if (predictorList == null) {
            throw new Exception("Could not create testing predictor list.");
        }

        String predictorListCsv = predictorList.toCsv();
        File predictorListCsvTmp = FileUtil.createTempFile("predictor-list-testing-",  ".csv");
        if (predictorListCsv != null) {
            FileUtils.write(predictorListCsvTmp, predictorListCsv, "UTF-8");
        }
        this.predictorListFile = predictorListCsvTmp.getAbsolutePath();

        if (this.predictorListFile == null || this.predictorListFile.isEmpty()) {
            throw new Exception("Could not create testing predictor list file.");
        }
        log.info("Predictor List file in testing scoring specification: \"" + predictorListFile + "\" created.");

        //--------------------------------------------------------------------
        // Create testing master sheet
        //--------------------------------------------------------------------
        this.testingMasterSheetFile = this.createTestingMasterSheet(
                this.testingDataId,
                predictorList,
                this.geneExpressionCsv,
                diagnosisType
        );

        log.info("Master Sheet file name: " + this.testingMasterSheetFile);

        if (this.testingMasterSheetFile == null || this.testingMasterSheetFile.isEmpty()) {
            throw new Exception("Could not create testing master sheet.");
        }


        //-----------------------------------------------------------------------------------
        // Process updated predictor list, if any.
        //------------------------------------------------------------------------------------
        this.updatedPredictorListTempFile = "";
        if (this.updatedPredictorListCsvFileName != null && this.updatedPredictorListCsvFileName != "") {
            if (!this.updatedPredictorListCsvFileName.endsWith(".csv")) {
                String errorMessage = "The updated predictor list file \"" + this.updatedPredictorListCsvFileName + "\" "
                            + " is not a CSV file.";
                log.severe(errorMessage);
                throw new Exception(errorMessage);
            }
           
            File tempFile = FileUtil.createTempFile("testing-updated-predictor-list-", ".csv");
            FileUtils.copyFile(this.getUpdatedPredictorListCsv(), tempFile);
            this.updatedPredictorListTempFile = tempFile.getAbsolutePath();
        }

        
        //------------------------------------------------------------------------
        // Process updated master sheet, if any
        //------------------------------------------------------------------------
        this.updatedMasterSheetTempFile = null;
        if (this.updatedMasterSheetCsvFileName != null && !this.updatedMasterSheetCsvFileName.isEmpty()) {
            if (!this.updatedMasterSheetCsvFileName.endsWith(".csv")) {
                String errorMessage = "The updated master sheet file \"" + this.updatedMasterSheetCsvFileName + "\" "
                        + " is not a CSV file.";
                log.severe(errorMessage);
                throw new Exception(errorMessage);
            }
            
            File tempFile = FileUtil.createTempFile("testing-updated-master-sheet-", ".csv");
            FileUtils.copyFile(this.updatedMasterSheetCsv, tempFile);
            this.updatedMasterSheetTempFile = tempFile.getAbsolutePath();
        }
        
        // Needs to use AffyVisit
        DataTable masterSheet = new DataTable("Subject Identifiers.AffyVisit");
        if (updatedMasterSheetTempFile != null) {
            masterSheet.initializeToCsv(updatedMasterSheetTempFile);
        }
        else {
            masterSheet.initializeToCsv(testingMasterSheetFile);
        }
        int startIndex = masterSheet.getColumnIndex(START_OF_PHENES_MARKER);
        int endIndex   = masterSheet.getColumnIndex(END_OF_PHENES_MARKER);
        
        // Delete unneeded phene columns
        for (int i = endIndex; i >= startIndex; i--) {
            if (predictionPhene != null && !predictionPhene.isEmpty()
                    && predictionPhene.equals(masterSheet.getColumnName(i))) {
                ; // keep this column
            }
            else {
                masterSheet.deleteColumn(i);
            }
        }
        log.info("Uneeded phene columns deleted."); 
        
        boolean convertDatesToTimestamps = false;
        String csv = masterSheet.toCsv(convertDatesToTimestamps);
        File tempFile = FileUtil.createTempFile("final-master-sheet-", ".csv");
        FileUtils.write(tempFile,  csv, "UTF-8");
        this.finalMasterSheetFile = tempFile.getAbsolutePath();
        log.info("Final master sheet file created: " + this.finalMasterSheetFile);
              

        DataTable cohortData = testingData.getSheetAsDataTable(CfeResultsSheets.COHORT_DATA, null);
        if (cohortData == null) {
            throw new Exception("Unable to retrieve sheet \"" + CfeResultsSheets.COHORT_DATA + "\" from testing data.");
        }
        Set<String> diagnoses = cohortData.getUniqueValues("DxCode");
        Set<String> genderDiagnoses = cohortData.getUniqueCombinedValues("Gender(M/F)", "DxCode", "-");
        
        // Map from sheet name to data table
        LinkedHashMap<String, DataTable> resultsTables = new LinkedHashMap<String, DataTable>();
        resultsTables = testingData.getDataTables();

        String testType  = null;
        String studyType = null;
        
        if (this.predictionPhene == null) {
            this.predictionPhene = "";
        }
        
        if (this.predictionPheneHighCutoff == null) {
            this.predictionPheneHighCutoff = 0.0;
        }

        
        //-------------------------------------------------------
        // Make specified calculations
        //-------------------------------------------------------

        // Add Testing scores sheet
        DataTable testingScoringResultsDataTable = new DataTable();
        testingScoringResultsDataTable.setName(CfeResultsSheets.TESTING_SCORING_RESULTS);
        testingScoringResultsDataTable.addColumn("Predictor", "");
        testingScoringResultsDataTable.addColumn("State Score", "");
        testingScoringResultsDataTable.addColumn("First-Year Score", "");
        testingScoringResultsDataTable.addColumn("Future Score", "");
        testingScoringResultsDataTable.addColumn("Testing Score", "");
        
        // STATE CROSS-SECTIONAL
        if (this.stateCrossSectional) {
            log.info("Testing state cross-sectional");
            testType  = STATE;
            studyType = CROSS_SECTIONAL;

            this.rScriptOutputStateCrossSectional = this.runScript(
                    testType, studyType,
                    this.predictionPhene,
                    (this.predictionPheneHighCutoff - this.predictionComparisonThreshold),
                    //diagnoses,
                    //genderDiagnoses,
                    this.finalMasterSheetFile,
                    this.predictorListFile,
                    this.updatedPredictorListTempFile
            );      
            

            tempFile = FileUtil.createTempFile("state-cross-sectional-r-log-",  ".txt");
            FileUtils.write(tempFile, this.rScriptOutputStateCrossSectional, "UTF-8");
            this.rScriptOutputFileStateCrossSectional = tempFile.getAbsolutePath();
            
            DataTable dataTable = this.getRScriptOutputFile(this.rScriptOutputStateCrossSectional);
            
            this.calculateTestingScores(dataTable, testingScoringResultsDataTable, testType, studyType, testingAllScore, testingGenderScore, testingGenderDiagnosisScore);

            resultsTables.put(CfeResultsSheets.TESTING_STATE_CROSS_SECTIONAL, dataTable);
        }
        
        
        // STATE LONGITUDINAL
        if (this.stateLongitudinal) {
            log.info("Testing state longitudinal");
            testType  = STATE;
            studyType = LONGITUDINAL;
            this.rScriptOutputStateLongitudinal = this.runScript(
                    testType, studyType,
                    this.predictionPhene, this.predictionPheneHighCutoff - this.predictionComparisonThreshold,
                    //diagnoses, genderDiagnoses,
                    this.finalMasterSheetFile,
                    this.predictorListFile, this.updatedPredictorListTempFile
            );
            
            tempFile = FileUtil.createTempFile("state-longitduinal-r-log-",  ".txt");
            FileUtils.write(tempFile, this.rScriptOutputStateLongitudinal, "UTF-8");
            this.rScriptOutputFileStateLongitudinal = tempFile.getAbsolutePath();
            
            DataTable dataTable = this.getRScriptOutputFile(this.rScriptOutputStateLongitudinal);
            
            this.calculateTestingScores(dataTable, testingScoringResultsDataTable, testType, studyType, testingAllScore, testingGenderScore, testingGenderDiagnosisScore);
            
            resultsTables.put(CfeResultsSheets.TESTING_STATE_LONGITUDINAL, dataTable);
        }

        // FIRST YEAR CROSS-SECTIONAL 
        if (this.firstYearCrossSectional) {
            log.info("Testing first year cross-sectional");
            testType  = FIRST_YEAR;
            studyType = CROSS_SECTIONAL;
            this.rScriptOutputFirstYearCrossSectional = this.runScript(
                    testType, studyType,
                    this.predictionPhene, this.predictionPheneHighCutoff,
                    //diagnoses, genderDiagnoses,
                    this.finalMasterSheetFile,
                    this.predictorListFile, this.updatedPredictorListTempFile
            );
            
            tempFile = FileUtil.createTempFile("first-year-cross-sectional-r-log-",  ".txt");
            FileUtils.write(tempFile, this.rScriptOutputFirstYearCrossSectional, "UTF-8");
            this.rScriptOutputFileFirstYearCrossSectional = tempFile.getAbsolutePath();
                                
            DataTable dataTable = this.getRScriptOutputFile(this.rScriptOutputFirstYearCrossSectional);
            
            this.calculateTestingScores(dataTable, testingScoringResultsDataTable, testType, studyType, testingAllScore, testingGenderScore, testingGenderDiagnosisScore);
            
            resultsTables.put(CfeResultsSheets.TESTING_FIRST_YEAR_CROSS_SECTIONAL, dataTable);
        }
        
        // FIRST YEAR LONGITUDINAL
        if (this.firstYearLongitudinal) {
            log.info("Testing first year longitudinal");
            testType  = FIRST_YEAR;
            studyType = LONGITUDINAL;
            this.rScriptOutputFirstYearLongitudinal = this.runScript(
                    testType, studyType,
                    this.predictionPhene, this.predictionPheneHighCutoff,
                    //diagnoses, genderDiagnoses,
                    this.finalMasterSheetFile,
                    this.predictorListFile, this.updatedPredictorListTempFile
            );
            
            tempFile = FileUtil.createTempFile("first-year-longitudinal-r-log-",  ".txt");
            FileUtils.write(tempFile, this.rScriptOutputFirstYearLongitudinal, "UTF-8");
            this.rScriptOutputFileFirstYearLongitudinal = tempFile.getAbsolutePath();                    
            
            DataTable dataTable = this.getRScriptOutputFile(this.rScriptOutputFirstYearLongitudinal);
            
            this.calculateTestingScores(dataTable, testingScoringResultsDataTable, testType, studyType, testingAllScore, testingGenderScore, testingGenderDiagnosisScore);
            
            resultsTables.put(CfeResultsSheets.TESTING_FIRST_YEAR_LONGITUDINAL, dataTable);
        }
        
        
        // FUTURE CROSS-SECTIONAL
        // FUTURE CROSS-SECTIONAL
        if (this.futureCrossSectional) {
            log.info("=== STARTING FUTURE CROSS-SECTIONAL PREDICTION ===");
            testType = FUTURE;
            studyType = CROSS_SECTIONAL;
            try {
                this.rScriptOutputFutureCrossSectional = this.runScript(
                        testType, studyType,
                        this.predictionPhene, this.predictionPheneHighCutoff,
                        this.finalMasterSheetFile,
                        this.predictorListFile, this.updatedPredictorListTempFile
                );
                log.info("Future cross-sectional R script finished. Output length: " + 
                        (this.rScriptOutputFutureCrossSectional != null ? this.rScriptOutputFutureCrossSectional.length() : "null"));
            } catch (Exception e) {
                log.severe("Future cross-sectional R script threw exception: " + e.getMessage());
                e.printStackTrace();
            }

            tempFile = FileUtil.createTempFile("future-cross-sectional-r-log-", ".txt");
            FileUtils.write(tempFile, this.rScriptOutputFutureCrossSectional != null ? this.rScriptOutputFutureCrossSectional : "null output", "UTF-8");
            this.rScriptOutputFileFutureCrossSectional = tempFile.getAbsolutePath();

            try {
                DataTable dataTable = this.getRScriptOutputFile(this.rScriptOutputFutureCrossSectional);
                log.info("Future cross-sectional CSV loaded successfully: rows = " + dataTable.getNumberOfRows());
                this.calculateTestingScores(dataTable, testingScoringResultsDataTable, testType, studyType, testingAllScore, testingGenderScore, testingGenderDiagnosisScore);
                resultsTables.put(CfeResultsSheets.TESTING_FUTURE_CROSS_SECTIONAL, dataTable);
            } catch (Exception e) {
                log.severe("Future cross-sectional failed during CSV load or scoring: " + e.getMessage());
                e.printStackTrace();
            }
            log.info("=== END FUTURE CROSS-SECTIONAL ===");
        }
        
        
        // FUTURE LONGITUDINAL
        // FUTURE LONGITUDINAL
        if (this.futuretLongitudinal) {
            log.info("=== STARTING FUTURE LONGITUDINAL PREDICTION ===");
            testType = FUTURE;
            studyType = LONGITUDINAL;
            try {
                this.rScriptOutputFutureLongitudinal = this.runScript(
                        testType, studyType,
                        this.predictionPhene, this.predictionPheneHighCutoff,
                        this.finalMasterSheetFile,
                        this.predictorListFile, this.updatedPredictorListTempFile
                );
                log.info("Future longitudinal R script finished. Output length: " + 
                        (this.rScriptOutputFutureLongitudinal != null ? this.rScriptOutputFutureLongitudinal.length() : "null"));
            } catch (Exception e) {
                log.severe("Future longitudinal R script threw exception: " + e.getMessage());
                e.printStackTrace();
            }

            tempFile = FileUtil.createTempFile("future-longitudinal-r-log-", ".txt");
            FileUtils.write(tempFile, this.rScriptOutputFutureLongitudinal != null ? this.rScriptOutputFutureLongitudinal : "null output", "UTF-8");
            this.rScriptOutputFileFutureLongitudinal = tempFile.getAbsolutePath();

            try {
                DataTable dataTable = this.getRScriptOutputFile(this.rScriptOutputFutureLongitudinal);
                log.info("Future longitudinal CSV loaded successfully: rows = " + dataTable.getNumberOfRows());
                this.calculateTestingScores(dataTable, testingScoringResultsDataTable, testType, studyType, testingAllScore, testingGenderScore, testingGenderDiagnosisScore);
                resultsTables.put(CfeResultsSheets.TESTING_FUTURE_LONGITUDINAL, dataTable);
            } catch (Exception e) {
                log.severe("Future longitudinal failed during CSV load or scoring: " + e.getMessage());
                e.printStackTrace();
            }
            log.info("=== END FUTURE LONGITUDINAL ===");
        }
        
        
        
        // Set generate time
        this.scoresGeneratedTime = new Date();

        
        //-------------------------------------------------------------------------
        // Calculate testing scores and add "testing scoring results" sheet
        //-------------------------------------------------------------------------
        for (int i = 0; i < testingScoringResultsDataTable.getNumberOfRows(); i++) {
            double state     = testingScoringResultsDataTable.getDoubleValue(i, 1);
            double firstYear = testingScoringResultsDataTable.getDoubleValue(i, 2);
            double future    = testingScoringResultsDataTable.getDoubleValue(i, 3);
            double testingScore = state + firstYear + future;
            testingScoringResultsDataTable.setValue(i, 4, testingScore + "");
        }
        resultsTables.put(CfeResultsSheets.TESTING_SCORING_RESULTS, testingScoringResultsDataTable);
        
        
        //-------------------------------------------------------------------
        // Add testing scores info table
        //-------------------------------------------------------------------
        DataTable testingScoresInfo = this.createTestingScoresInfoTable();
        resultsTables.put(CfeResultsSheets.TESTING_SCORES_INFO, testingScoresInfo);
        
        //---------------------------------------------------------
        // Add CFE scores table
        //---------------------------------------------------------
        DataTable cfeScoresDataTable = new DataTable();
        cfeScoresDataTable.setName(CfeResultsSheets.TESTING_SCORING_RESULTS);
        cfeScoresDataTable.addColumn("Predictor", "");
        cfeScoresDataTable.addColumn("Discovery Score", "");
        cfeScoresDataTable.addColumn("Prioritization Score", "");
        cfeScoresDataTable.addColumn("Validation Score", "");
        cfeScoresDataTable.addColumn("Testing Score", "");
        cfeScoresDataTable.addColumn("CFE2 Score", "");
        cfeScoresDataTable.addColumn("CFE3 Score", "");
        cfeScoresDataTable.addColumn("CFE4 Score", "");
        
        
        // Create Discovery scores map
        DataTable discoveryScoresDataTable = resultsTables.get(CfeResultsType.DISCOVERY_SCORES);
        HashMap<String,Double> discoveryScoresMap = new HashMap<String,Double>();
        for (int i = 0; i < discoveryScoresDataTable.getNumberOfRows(); i++) {
            String probeset = discoveryScoresDataTable.getValue(i, "Probe Set ID");
            String gene = discoveryScoresDataTable.getValue(i, "Genecards Symbol");
            String predictor = gene + "biom" + probeset;
            Double score = discoveryScoresDataTable.getDoubleValue(i, "DE Score");
            discoveryScoresMap.put(predictor, score);
        }

        
        // Create Prioritization scores map
        DataTable prioritizationScoresDataTable = resultsTables.get(CfeResultsType.PRIORITIZATION_SCORES);
        HashMap<String,Double> prioritizationScoresMap = new HashMap<String,Double>();
        for (int i = 0; i < prioritizationScoresDataTable.getNumberOfRows(); i++) {
            String gene = prioritizationScoresDataTable.getValue(i, "Gene");
            Double score = prioritizationScoresDataTable.getDoubleValue(i, "Score");
            prioritizationScoresMap.put(gene, score);
        }
        
        // Create Validation scores map
        DataTable validationScoresDataTable = new DataTable();
        HashMap<String,Double> validationScoresMap = new HashMap<String,Double>();
        if (resultsTables.containsKey(CfeResultsType.VALIDATION_SCORES)) {
            validationScoresDataTable = resultsTables.get(CfeResultsType.VALIDATION_SCORES);
       
            for (int i = 0; i < validationScoresDataTable.getNumberOfRows(); i++) {
                String predictor = validationScoresDataTable.getValue(i, "Gene");
                Double score = validationScoresDataTable.getDoubleValue(i, "ValidationScore");
                validationScoresMap.put(predictor, score);
            }
        }
        
        
        for (int i = 0; i < testingScoringResultsDataTable.getNumberOfRows(); i++) {
            cfeScoresDataTable.addRow(new String[8]);
            
            String predictor = testingScoringResultsDataTable.getValue(i, "Predictor");
            
            // Get the gene from the predictor
            String gene = "";
            int biomIndex = predictor.indexOf("biom");
            if (biomIndex > 0) {
                gene = predictor.substring(0, biomIndex);
            }
         
            // Add the predictor and Testing score from Testing score results
            Double testingScore = testingScoringResultsDataTable.getDoubleValue(i,  "Testing Score");
            cfeScoresDataTable.setValue(i, "Predictor", predictor);
            cfeScoresDataTable.setValue(i, "Testing Score", testingScore + "");
            
            // Add Discovery score
            Double discoveryScore = discoveryScoresMap.get(predictor);
            if (discoveryScore == null) {
                discoveryScore = 0.0;
            }
            cfeScoresDataTable.setValue(i, "Discovery Score", discoveryScore + "");
            
            // Add Prioritization score
            Double prioritizationScore = prioritizationScoresMap.get(gene);
            if (prioritizationScore == null) {
                prioritizationScore = 0.0;
            }
            cfeScoresDataTable.setValue(i, "Prioritization Score", prioritizationScore + "");
            
            // Add Validation score
            Double validationScore = validationScoresMap.get(predictor);
            if (validationScore == null) {
                validationScore = 0.0;
            }
            cfeScoresDataTable.setValue(i, "Validation Score", validationScore + "");
            
            // Add CFE 2 score
            Double cfe2Score = discoveryScore + prioritizationScore;
            cfeScoresDataTable.setValue(i, "CFE2 Score", cfe2Score + "");
            
            // Add CFE3 score
            Double cfe3Score = discoveryScore + prioritizationScore + validationScore;
            cfeScoresDataTable.setValue(i, "CFE3 Score", cfe3Score + "");
            
            // Add CFE4 score
            Double cfe4Score = discoveryScore + prioritizationScore + validationScore + testingScore;
            cfeScoresDataTable.setValue(i, "CFE4 Score", cfe4Score + "");
        }
        
        resultsTables.put(CfeResultsSheets.CFE_SCORES, cfeScoresDataTable);
        
        //---------------------------------------------------------
        // Create results workbook
        //---------------------------------------------------------
        XSSFWorkbook resultsWorkbook = DataTable.createWorkbook(resultsTables);
        log.info("Testing results workbook created.");

        
        //--------------------------------------------------
        // Save the results in the database
        //--------------------------------------------------
        cfeResults = new CfeResults(
                resultsWorkbook,
                CfeResultsType.TESTING_SCORES,
                this.scoresGeneratedTime, testingData.getPhene(),
                testingData.getLowCutoff(), testingData.getHighCutoff()
        );
        
        log.info("cfeResults object created.");
        log.info("CFE RESULTS: \n" + cfeResults.asString());
        
        //cfeResults.setDiscoveryRScriptLog(testingData.getDiscoveryRScriptLog());
        //log.info("Added discovery R script log text to cfeResults.");

        //------------------------------------------------------
        // Add files
        //------------------------------------------------------
        
        // Add files from input results
        log.info("Adding CSV and text files from input data to Testing Scoring CFE Results...");
        cfeResults.addCsvAndTextFiles(testingData);
        log.info("Input data CSV and text files added to Testing Scoring CFE Results.");
        
        // Add the testing R script command
        //cfeResults.addTextFile(CfeResultsFileType.TESTING_R_SCRIPT_COMMAND, this.testingScoringCommand);
        
        // Add the testing R script command and log files
        if (this.rCommandStateCrossSectional != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_STATE_CROSS_SECTIONAL_R_SCRIPT_COMMAND,
                    this.rCommandStateCrossSectional
            );
            log.info("Testing R script command file added for state cross-sectional.");
        }
        
        if (this.rScriptOutputStateCrossSectional != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_STATE_CROSS_SECTIONAL_R_SCRIPT_LOG,
                    this.rScriptOutputStateCrossSectional
            );
            log.info("Testing R script log file added for state cross-sectional.");
        }
        
        
        if (this.rCommandStateLongitudinal != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_STATE_LONGITUDINAL_R_SCRIPT_COMMAND,
                    this.rCommandStateLongitudinal
            );
            log.info("Testing R script command file added for state longitudinal.");
        }
        
        if (this.rScriptOutputStateLongitudinal != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_STATE_LONGITUDINAL_R_SCRIPT_LOG,
                    this.rScriptOutputStateLongitudinal
            );
            log.info("Testing R script log file added for state longitudinal.");
        }
        
        
        if (this.rCommandFirstYearCrossSectional != null) {
            log.info("Adding Testing R script command file for first year cross-sectional...");
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_FIRST_YEAR_CROSS_SECTIONAL_R_SCRIPT_COMMAND,
                    this.rCommandFirstYearCrossSectional
            );
            log.info("Testing R script command file added for first year cross-sectional.");
        }
        
        if (this.rScriptOutputFirstYearCrossSectional != null) {
            log.info("Adding Testing R script log file for first year cross-sectional...");
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_FIRST_YEAR_CROSS_SECTIONAL_R_SCRIPT_LOG,
                    this.rScriptOutputFirstYearCrossSectional
            );
            log.info("Testing R script log file added for first year cross-sectional.");
        }
        
        
        if (this.rCommandFirstYearLongitudinal != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_FIRST_YEAR_LONGITUDINAL_R_SCRIPT_COMMAND,
                    this.rCommandFirstYearLongitudinal
            );
        }
        
        if (this.rScriptOutputFirstYearLongitudinal != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_FIRST_YEAR_LONGITUDINAL_R_SCRIPT_LOG,
                    this.rScriptOutputFirstYearLongitudinal
            );
        }
        
        if (this.rCommandFutureCrossSectional != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_FUTURE_CROSS_SECTIONAL_R_SCRIPT_COMMAND,
                    this.rCommandFutureCrossSectional
            );
        }
        
        if (this.rScriptOutputFutureCrossSectional != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_FUTURE_CROSS_SECTIONAL_R_SCRIPT_LOG,
                    this.rScriptOutputFutureCrossSectional
            );
        }
        
        
        if (this.rCommandFutureLongitudinal != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_FUTURE_LONGITUDINAL_R_SCRIPT_COMMAND,
                    this.rCommandFutureLongitudinal
            );
        }
        
        if (this.rScriptOutputFutureLongitudinal != null) {
            cfeResults.addTextFile(
                    CfeResultsFileType.PREDICTION_FUTURE_LONGITUDINAL_R_SCRIPT_LOG,
                    this.rScriptOutputFutureLongitudinal
            );
        }

        // Add the master sheet file
        log.info("Adding Testing master sheet...");
        File masterSheetFile = new File(this.testingMasterSheetFile);
        //String masterSheetContents = FileUtils.readFileToString(masterSheetFile, StandardCharsets.UTF_8);
        byte[] masterSheetContents = FileUtils.readFileToByteArray(masterSheetFile);
        cfeResults.addCsvFile(CfeResultsFileType.TESTING_MASTER_SHEET, masterSheetContents);
        log.info("Testing master sheet added to CFE Results.");
        
        // Add the predictor list file
        File predictorFile = new File(this.predictorListFile);
        //String predictorListContents = FileUtils.readFileToString(predictorFile, StandardCharsets.UTF_8);
        byte[] predictorListContents = FileUtils.readFileToByteArray(predictorFile);
        cfeResults.addCsvFile(CfeResultsFileType.TESTING_PREDICTOR_LIST, predictorListContents);
        log.info("Testing predictor list added to CFE Results");
        
        // Add the updated master sheet, if any
        if (this.updatedMasterSheetCsv != null) {
            String updatedMasterSheetContents = FileUtils.readFileToString(this.updatedMasterSheetCsv, StandardCharsets.UTF_8);
            cfeResults.addCsvFile(CfeResultsFileType.TESTING_UPDATED_MASTER_SHEET, updatedMasterSheetContents);
        }
        
        // Add the updated predictor list, if any
        if (this.updatedPredictorListCsv != null) {
            String updatedPredictorListContents = FileUtils.readFileToString(this.updatedPredictorListCsv, StandardCharsets.UTF_8);
            cfeResults.addCsvFile(CfeResultsFileType.TESTING_UPDATED_PREDICTOR_LIST, updatedPredictorListContents);
        }                
        
        log.info("Saving Testing Scores CFE Results...");
        CfeResultsService.save(cfeResults);
        log.info("cfeResults object saved.");
        
        this.cfeResultsId = cfeResults.getCfeResultsId();
        if (this.cfeResultsId < 1) {
            throw new Exception("Testing scoring results id is not >= 1: " + cfeResultsId);
        }
        log.info("Testing Scoring CFE Results ID: " + cfeResultsId);

        return cfeResults;
	}

	/**
	 * Combines state, first-year, and future scores into an aggregate testing score.
	 * 
	 * @param dataTable
	 * @param testingScoringResultsDataTable
	 * @param testType
	 * @param studyType
	 * @param testingAllScore
	 * @param testingGenderScore
	 * @param testingGenderDiagnosisScore
	 * @throws Exception
	 */
	public void calculateTestingScores(DataTable dataTable, DataTable testingScoringResultsDataTable, String testType, String studyType, 
	        Double testingAllScore, Double testingGenderScore, Double testingGenderDiagnosisScore)
	        throws Exception
	{   
	    log.info("calculateTestingScores called for " + testType + " " + studyType + 
             ". dataTable null? " + (dataTable == null) + 
             ". rows = " + (dataTable != null ? dataTable.getNumberOfRows() : "N/A"));
        if (dataTable == null) {
            log.warning("dataTable is null — skipping scoring to avoid NPE");
            return;
        }
	    
	    String oneTailPValueColumnName = "1-tail p-value";
        if (testType == FUTURE) {
            dataTable.addColumn(oneTailPValueColumnName, "0");
        }
        
	    // Add score column
        String scoreColumnName = "Score";
        dataTable.addColumn(scoreColumnName, "0");
        
        // Set up predictor to row number map. Initialize with values from testing scores results data table.
        HashMap<String,Integer> predictorToRowNumberMap = new HashMap<String,Integer>();
        for (int rowNum = 0; rowNum < testingScoringResultsDataTable.getNumberOfRows(); rowNum++) {
            String predictor = testingScoringResultsDataTable.getValue(rowNum, 0);
            predictorToRowNumberMap.put(predictor, rowNum); 
        }
        
        
        //-----------------------------------------
        // Set the results column index
        //-----------------------------------------
        int resultsColumnIndex = 0;
        
        if (testType == STATE) {
            resultsColumnIndex = 1;
        }
        else if (testType == FIRST_YEAR) {
            resultsColumnIndex = 2;
        }
        else if (testType == FUTURE) {
            resultsColumnIndex = 3;
        }
        
        //--------------------------------------------------------
        // Get column indexes
        //--------------------------------------------------------
        int predictorIndex = dataTable.getColumnIndex("Predictor");
        if (predictorIndex < 0) {
            throw new Exception("Column \"Predictor\" not found in testing scores results.");
        }
        
        int genderIndex = dataTable.getColumnIndex("Gender");
        if (genderIndex < 0) {
            throw new Exception("Column \"Gender\" not found in testing scores results.");
        }
        
        int dxIndex = dataTable.getColumnIndex("Dx");
        if (dxIndex < 0) {
            throw new Exception("Column \"Dx\" not found in testing scores results.");
        }
        
        int aucIndex = dataTable.getColumnIndex("AUC");
        if (aucIndex < 0) {
            throw new Exception("Column \"AUC\" not found in testing scores results.");
        }
        
        int aucPValueIndex = dataTable.getColumnIndex("AUC.p.value");
        if (aucPValueIndex < 0) {
            throw new Exception("Column \"AUC.p.value\" not found in testing scores results.");
        }
        
        //--------------------------------------------------------------
        // Set score values
        //--------------------------------------------------------------
        for (int i = 0; i < dataTable.getNumberOfRows(); i++) {
            
            //-----------------------------------------------------------
            // Add predictor to scoring results if not already added,
            // and get the row number for the predictor
            //-----------------------------------------------------------
            String predictor = dataTable.getValue(i, predictorIndex);
            
            //--------------------------------------------------------------------------
            // Reverse substitution to biomarker name made for R script
            //--------------------------------------------------------------------------
            predictor = predictor.replaceAll(ValidationScoresCalc.PREDICTOR_SLASH_REPLACEMENT, "/");
            predictor = predictor.replaceAll(ValidationScoresCalc.PREDICTOR_HYPHEN_REPLACEMENT, "-");
            dataTable.setValue(i, predictorIndex, predictor);
            
            int resultsRowNumber = 0;
            

            if (predictorToRowNumberMap.containsKey(predictor)) {
                resultsRowNumber = predictorToRowNumberMap.get(predictor);
            }
            else {
                String[] row = {"", "0", "0", "0", "0"};
                testingScoringResultsDataTable.addRow(row);
                resultsRowNumber = testingScoringResultsDataTable.getNumberOfRows() - 1;
                testingScoringResultsDataTable.setValue(resultsRowNumber, 0, predictor); // zero for first column number
                predictorToRowNumberMap.put(predictor, resultsRowNumber);
            }
            //-----------------------------------------------------------
            
            String gender = dataTable.getValue(i, genderIndex);
            String dx = dataTable.getValue(i, dxIndex);
            Double auc = dataTable.getDoubleValue(i, aucIndex);
            Double aucPValue = dataTable.getDoubleValue(i, aucPValueIndex);

            Double score = 0.0;
            
            if (testType == STATE || testType == FIRST_YEAR) {
                if (auc != null && auc > 0.5 && aucPValue != null && aucPValue < 0.05) {
                    if (gender != null && gender.equalsIgnoreCase("All")) {
                        score = testingAllScore;
                    }
                    else if (dx != null && gender != null && gender.equalsIgnoreCase("F") && dx.equalsIgnoreCase("F")) { 
                        score = testingGenderScore; 
                    }
                    else if (dx != null && gender != null && gender.equalsIgnoreCase("M") && dx.equalsIgnoreCase("M")) { 
                        score = testingGenderScore; 
                    }
                    else {
                        score = testingGenderDiagnosisScore;
                    }
                }
                else {
                    score = 0.0;
                }
                dataTable.setValue(i, scoreColumnName, score + ""); 
            }
            else if (testType == FUTURE) {
                Double oddsRatio = dataTable.getDoubleValue(i, "Odds.ratio");
                Double pValueForOddsRatio = dataTable.getDoubleValue(i, "p.value.for.odds.ratio");

                log.info("Future mode - Predictor: " + predictor + 
                " | oddsRatio = " + (oddsRatio != null ? oddsRatio : "null/'Did not converge'") +
                " | pValueForOddsRatio = " + (pValueForOddsRatio != null ? pValueForOddsRatio : "null"));

                Double oneTailPValue = pValueForOddsRatio / 2.0;
                
                dataTable.setValue(i, oneTailPValueColumnName, oneTailPValue != null ? oneTailPValue + "" : "NA");
                if (oddsRatio != null && oddsRatio > 1 && oneTailPValue != null && oneTailPValue < 0.05) {
                    log.info("Future mode - Predictor " + predictor + " QUALIFIES for score (OR > 1 and one-tail p < 0.05)");
                    if (gender.equalsIgnoreCase("All")) {
                        score = testingAllScore;
                    } else if (dx != null && gender != null && gender.equalsIgnoreCase("F") && dx.equalsIgnoreCase("F")) {
                        score = testingGenderScore;
                    } else if (dx != null && gender != null && gender.equalsIgnoreCase("M") && dx.equalsIgnoreCase("M")) {
                        score = testingGenderScore;
                    } else {
                        score = testingGenderDiagnosisScore;
                    }
                } else {
                    log.info("Future mode - Predictor " + predictor + " does NOT qualify (score = 0)");
                    score = 0.0;
                }
                dataTable.setValue(i, scoreColumnName, score + "");
            }
            
            //----------------------------------------------------
            // Update scoring results table
            //----------------------------------------------------
            double currentScore = testingScoringResultsDataTable.getDoubleValue(resultsRowNumber, resultsColumnIndex);
            if (score > currentScore) {
                // Scores for cross-sectional and longitudinal studies should be stored in the same cell for each
                // test type, so this code should in effect take the maximum of each.
                testingScoringResultsDataTable.setValue(resultsRowNumber, resultsColumnIndex, score + "");
            }
        }
	}
   
	
    public String createTestingMasterSheet(Long testingDataId, DataTable predictorList, File geneExpressionCsvFile, String diagnosisType)
            throws Exception
    {
        ZipSecureFile.setMinInflateRatio(0.001);   // Get an error if this is not included
        
        // Get the results from the previous pipeline step
        CfeResults cfeResults = CfeResultsService.get(testingDataId);
        if (cfeResults == null) {
            throw new Exception("Could not get saved results for ID " + testingDataId + ".");
        }
        
        XSSFWorkbook workbook = cfeResults.getResultsSpreadsheet();
        if (workbook == null) {
            throw new Exception("Unable to get results spreadsheet from database for results ID "
                + testingDataId + ".");
        }
        //Use Subject Identifiers.AffyVisit
        String key = "Subject Identifiers.AffyVisit";
        
        XSSFSheet sheet = workbook.getSheet(CfeResultsSheets.TESTING_COHORT_DATA);
        if (sheet == null) {
            throw new Exception("Could not find \"" + CfeResultsSheets.TESTING_COHORT_DATA + "\" sheet in results workbook.");
        }
        
        DataTable masterSheetDataTable = new DataTable(key);
        masterSheetDataTable.initializeToWorkbookSheet(sheet);
        
        log.info("Initial master sheet data table number of rows: " + masterSheetDataTable.getNumberOfRows());
        log.info("Initial master sheet data table number of columns: " + masterSheetDataTable.getNumberOfColumns());
        
        masterSheetDataTable.deleteColumn(0);
        
        masterSheetDataTable.moveColumn("Subject", 0);
        
        masterSheetDataTable.moveColumn("Subject Identifiers.AffyVisit", 1);
        
        masterSheetDataTable.moveColumn("AffyVisit", 2);
        
        masterSheetDataTable.moveColumn("Visit Date", 3);
        
        masterSheetDataTable.convertTimestampsToDates(3);
        
        masterSheetDataTable.moveColumn("Demographics.PheneVisit", 4);
        
        masterSheetDataTable.insertColumn("dx", 5, "");
        
        String value = "";
        for (int rowIndex = 0; rowIndex < masterSheetDataTable.getNumberOfRows(); rowIndex++) {
            if (diagnosisType.equals(DiagnosisType.GENDER)) {
                value = masterSheetDataTable.getValue(rowIndex, "Gender(M/F)");                
            }
            else {
                value =
                    masterSheetDataTable.getValue(rowIndex, "Gender(M/F)")
                    + "-"
                    + masterSheetDataTable.getValue(rowIndex, "DxCode")
                    ;
            }

            masterSheetDataTable.setValue(rowIndex, "dx", value);
        }
        
        masterSheetDataTable.moveColumn("Gender(M/F)", 6);
        masterSheetDataTable.moveColumn("Age at testing (Years)", 7);
        masterSheetDataTable.moveColumn("DxCode", 8);
        masterSheetDataTable.moveColumn("HospitalizationCohort", 9);
        masterSheetDataTable.insertColumn("Hospitalization.VisitNumber", 10, "");
        masterSheetDataTable.moveColumn("HospFreq", 11);


        masterSheetDataTable.moveColumn("First Year Cohort", 12);
        masterSheetDataTable.renameColumn("First Year Cohort", "FirstYearCohort");
        masterSheetDataTable.insertColumn("FirstYear.VisitNumber", 13, "");
        masterSheetDataTable.moveColumn("FirstYearScore", 14);
        masterSheetDataTable.moveColumn("time", 15);
        masterSheetDataTable.renameColumn("time", "Time to 1st Hosp");
        
        masterSheetDataTable.moveColumn("TestCohort", 16); 
        masterSheetDataTable.insertColumn("Test.VisitNumber", 17, "");
        masterSheetDataTable.moveColumn("Time Future", 18);
        masterSheetDataTable.insertColumn(START_OF_PHENES_MARKER, 19,  "");
        
        String[] unneededColumns = {"SubjectID copy", "Hospitalizations Follow-up Database.SubjectID",
                "TestingDate", "Last Note", "Date Order", "PheneVisit Date", "first - last",
                "Length of Follow up for Future", "yes/no", "duped phene", "Score", "First Date",
                "Number of all future Hospitilzation", "VisitNumber", "Cohort",
                "Validation", "ValCategory", "ValidationCohort",
                "TestingCohort", "Vet/Non-Vet?", "inpt or lab CHIP Examiner",
                "Checker+ Date", "Comments on check", "COVID positive?", "COVID vaccine date",
                "Blood draw&Meal time", "Age at Onset of Illness",
                "Race/Ethnicity", "Diagnosis.PheneVisit", "Primary DIGS DX",
                "Specifiers", "Per Chip", "Confidence Rating", "DIGS Rater", "Other Dx",
                "TestingVisit", "inpt or lab", "CHIP Examiner"
        };
        
        // Delete last column, which is microarray data table column
        int lastColumnIndex = masterSheetDataTable.getNumberOfColumns() - 1;
        String lastColumnName = masterSheetDataTable.getColumnName(lastColumnIndex);
        masterSheetDataTable.renameColumn(lastColumnName, END_OF_PHENES_MARKER);
        
        for (String column: unneededColumns) {
            masterSheetDataTable.deleteColumnIfExists(column);
        }
        
        //---------------------------------------------------------
        // Set the visit numbers
        //---------------------------------------------------------
        masterSheetDataTable.sort("Subject", "Visit Date");
        String previousSubject = "";
        
        int testVisitNumber            = 0;
        int firstYearVisitNumber       = 0;
        int hospitalizationVisitNumber = 0;
        
        int cohortTestVisitNumber            = 1;
        int cohortFirstYearVisitNumber       = 1;
        int cohortHospitalizationVisitNumber = 1;
        
        int nonCohortTestVisitNumber            = 101;
        int nonCohortFirstYearVisitNumber       = 101;
        int nonCohortHospitalizationVisitNumber = 101;
        
        for (int i = 0; i < masterSheetDataTable.getNumberOfRows(); i++) {
            String subject = masterSheetDataTable.getValue(i, "Subject");
            
            String time = masterSheetDataTable.getValue(i, "Time to 1st Hosp");
            if (time.equalsIgnoreCase("N/A") || time.equalsIgnoreCase("NA")) {
                masterSheetDataTable.setValue(i, "Time to 1st Hosp", "");
            }
            
            time = masterSheetDataTable.getValue(i, "Time Future");
            if (time.equalsIgnoreCase("N/A") || time.equalsIgnoreCase("NA")) {
                masterSheetDataTable.setValue(i, "Time Future", "");
            }
            
            String testCohort            = masterSheetDataTable.getValue(i, "TestCohort");
            String firstYearCohort       = masterSheetDataTable.getValue(i, "FirstYearCohort");
            String hospitalizationCohort = masterSheetDataTable.getValue(i, "HospitalizationCohort");            
            
            //-----------------------------------------------------------
            // Make sure cohort values that are not one are set to zero
            //-----------------------------------------------------------
            if (!testCohort.equals("1")) {
                masterSheetDataTable.setValue(i,"TestCohort", "0");
            }
            
            if (!firstYearCohort.equals("1")) {
                masterSheetDataTable.setValue(i,"FirstYearCohort", "0");
            }
            
            if (!hospitalizationCohort.equals("1")) {
                masterSheetDataTable.setValue(i,"HospitalizationCohort", "0");
            }
            
            
            if (!subject.equals(previousSubject)) {
                // If this is a new subject
                cohortTestVisitNumber            = 1;
                cohortFirstYearVisitNumber       = 1;
                cohortHospitalizationVisitNumber = 1;
                
                previousSubject = subject;
            }
            
            if (testCohort.equals("1")) {
                testVisitNumber = cohortTestVisitNumber++;
            }
            else {
                testVisitNumber = nonCohortTestVisitNumber++;
            }
                
            if (firstYearCohort.equals("1")) {
                firstYearVisitNumber = cohortFirstYearVisitNumber++;
            }
            else {
                firstYearVisitNumber = nonCohortFirstYearVisitNumber++;
            }
                
            if (hospitalizationCohort.equals("1")) {
                hospitalizationVisitNumber = cohortHospitalizationVisitNumber++;
            }
            else {
                hospitalizationVisitNumber = nonCohortHospitalizationVisitNumber++;
            }
            
            masterSheetDataTable.setValue(i, "Hospitalization.VisitNumber", hospitalizationVisitNumber + "");
            masterSheetDataTable.setValue(i, "FirstYear.VisitNumber", firstYearVisitNumber + "");
            masterSheetDataTable.setValue(i, "Test.VisitNumber", testVisitNumber + "");
        }
        
        
        
        // Add predictor columns (combination of gene cards symbol, "biom" and pro)beset)
        for (int i = 0; i < predictorList.getNumberOfRows(); i++) {
            String predictor = predictorList.getValue(i, "Predictor");
            masterSheetDataTable.addColumn(predictor, "");
        }

        // Set up Affy Visit to row number map for efficiency reasons
        Map<String, Integer> affyVisitToRowNumMap = new HashMap<String, Integer>();
        for (int rowNum = 0; rowNum < masterSheetDataTable.getNumberOfRows(); rowNum++) {
            String affyVisit = masterSheetDataTable.getValue(rowNum, "AffyVisit");
            affyVisitToRowNumMap.put(affyVisit, rowNum);
        }
        
        log.info("************* AFFY VISIT TO ROW NUM MAP SIZE: " + affyVisitToRowNumMap.size());

        
        //---------------------------------------------------------------------------
        // Read in the gene expression CSV file. It has the following format:
        //
        // ID            <phene-visit> <phene-visit> <phene-visit>
        // <probeset>    <value>       <value>       <value>
        // <probeset>    <value>       <value>       <value>
        //---------------------------------------------------------------------------
        FileReader filereader = new FileReader(geneExpressionCsv);
        CSVReader csvReader = new CSVReader(filereader);
        
        String[] header = csvReader.readNext();
        
        // Create map from probesets to predictors
        HashMap<String,ArrayList<String>> probesetToPredictorsMap = new HashMap<String,ArrayList<String>>();
        List<String> columns = masterSheetDataTable.getColumnNames();
        
        Map<String,Integer> columnNameToIndexMap = new HashMap<String, Integer>();
        
        for (int columnIndex = 0; columnIndex < masterSheetDataTable.getNumberOfColumns(); columnIndex++) {
            String column = masterSheetDataTable.getColumnName(columnIndex);

            // If this is a predictor
            if (column.contains("biom")) {
                columnNameToIndexMap.put(column,  columnIndex);
                String predictor = column;
                predictor = predictor.replaceAll("/", ValidationScoresCalc.PREDICTOR_SLASH_REPLACEMENT);
                predictor = predictor.replaceAll("-", ValidationScoresCalc.PREDICTOR_HYPHEN_REPLACEMENT);
                
                String[] mapValues = column.split("biom");
                String probeset = mapValues[1];
                probeset = probeset.replaceAll("/", ValidationScoresCalc.PREDICTOR_SLASH_REPLACEMENT);
                probeset = probeset.replaceAll("-", ValidationScoresCalc.PREDICTOR_HYPHEN_REPLACEMENT);        
                
                ArrayList<String> predictors = new ArrayList<String>();
                if (probesetToPredictorsMap.containsKey(probeset)) {
                    predictors = probesetToPredictorsMap.get(probeset);
                }
                predictors.add(predictor);
                probesetToPredictorsMap.put(probeset, predictors);
            }
        }
        
      
        String[] row;
        while ((row = csvReader.readNext()) != null) {
            String probeset = row[0];
            probeset = probeset.replaceAll("/", ValidationScoresCalc.PREDICTOR_SLASH_REPLACEMENT);
            probeset = probeset.replaceAll("-", ValidationScoresCalc.PREDICTOR_HYPHEN_REPLACEMENT);
            
            ArrayList<String> predictors = new ArrayList<String>();
            if (probesetToPredictorsMap.containsKey(probeset)) {
                predictors = probesetToPredictorsMap.get(probeset);
            }
            
            for (String predictor: predictors) {

                if (predictor != null && !predictor.isEmpty()) {
                    for (int i = 1; i < row.length; i++) {
                        String pheneVisit = header[i];
                        String rowValue = row[i];
                        
                        predictor = predictor.replaceAll("/", ValidationScoresCalc.PREDICTOR_SLASH_REPLACEMENT);
                        predictor = predictor.replaceAll("-", ValidationScoresCalc.PREDICTOR_HYPHEN_REPLACEMENT);
    
                        // Set mastersheet values (Note: phene visit values here should actually be affy visits)
                        //
                        // ... Biomarker     <gene>biom<probeset>  <gene>biom<probeset> ...
                        // ... <phene-visit> <value>               <value>
                        // ... <phene-visit> <value>               <value>
                        
                        //int rowIndex = masterSheetDataTable.getRowIndex("Subject Identifiers.AffyVisit", pheneVisit);
                        //int rowIndex = masterSheetDataTable.getRowIndex("AffyVisit", pheneVisit);
                        Integer rowIndex = affyVisitToRowNumMap.get(pheneVisit);
                        if (rowIndex != null && rowIndex >= 0) {
                            Integer columnIndex = columnNameToIndexMap.get(predictor);
                            if (columnIndex != null) {
                                masterSheetDataTable.setValue(rowIndex, columnIndex, rowValue);
                            }
                        }
                    }
                }
            }
            
        }
        csvReader.close();
        
        log.info("Finished processing gene expression file.");
        
        if (diagnosisType.equals(DiagnosisType.GENDER)) {
            int columnIndex = masterSheetDataTable.getColumnIndex("dx");
            if (columnIndex < 0) {
                throw new Exception("Could not find column \"dx\" in testing master sheet.");
            }
            masterSheetDataTable.replaceColumnValues("dx", "M", "M-M");
            masterSheetDataTable.replaceColumnValues("dx", "F", "F-F");
            
            log.info("Gender based scoring dx column replacement completed.");
        }
        
        //-----------------------------)--------------------------
        // Write the master sheet to a CSV file
        //-------------------------------------------------------
        boolean convertDatesToTimestamps = false;
        String masterSheetCsv = masterSheetDataTable.toCsv(convertDatesToTimestamps);
        File testingMasterSheetCsvTmp = FileUtil.createTempFile("testing-master-sheet-",  ".csv");
        if (masterSheetCsv != null) {
            FileUtils.write(testingMasterSheetCsvTmp, masterSheetCsv, "UTF-8");
        }
        else {
            throw new Exception("Unable to create testing master sheet.");
        }
        
        log.info("Testing master sheet CSV File created.");
        
        return testingMasterSheetCsvTmp.getAbsolutePath();
    }

    
    public DataTable createPredictorList(Long dataId, String diagnosisType) throws Exception
    {
        ZipSecureFile.setMinInflateRatio(0.001);   // Get an error if this is not included

        CfeResults data = CfeResultsService.get(dataId);
        if (data == null) {
            String message = "Could not find CFE results for ID " + dataId + " for creating testing predictor list.";
            log.severe(message);
            throw new Exception(message);
        }
        
        XSSFWorkbook workbook = data.getResultsSpreadsheet();
        if (workbook == null) {
            String message = "Could not find results workbook for CFE results with ID " + dataId + ".";
            log.severe(message);
            throw new Exception(message);
        }
        
        TreeMap<String,Double> prioritizationScores = this.getPrioritizationScores(workbook);
        
        //----------------------------------------
        // Get the discovery scores
        //----------------------------------------
        XSSFSheet sheet = workbook.getSheet(CfeResultsSheets.DISCOVERY_SCORES);
        if (sheet == null) {
            String message = "Could not find sheet \"" + CfeResultsSheets.DISCOVERY_SCORES
                    + "\" in data for testing scoring.";
            log.severe(message);
            throw new Exception(message);
        }
        
        DataTable discoveryScores = new DataTable();
        discoveryScores.initializeToWorkbookSheet(sheet);

        
        //---------------------------------------------
        // Get validation scores
        //---------------------------------------------
        Map<String,Double> validationScores = null;
        XSSFSheet validationSheet = workbook.getSheet(CfeResultsSheets.VALIDATION_SCORES);
        if (validationSheet != null) {

            DataTable validationScoresDataTable = null;

            if (validationSheet != null) {
                validationScoresDataTable = new DataTable("Gene");
                validationScoresDataTable.initializeToWorkbookSheet(validationSheet);

                validationScores = new HashMap<String,Double>();
                
                for (int i = 0; i < validationScoresDataTable.getNumberOfRows(); i++) {
                    String gene = validationScoresDataTable.getValue(i,  "Gene");
                    String scoreString = validationScoresDataTable.getValue(i, "ValidationScore");
                    double score = 0.0;

                    try {
                        score = Double.parseDouble(scoreString);
                    }
                    catch (NumberFormatException exception) {
                        score = 0.0;
                    }
                    validationScores.put(gene, score);
                }
            }
        }
        
        //---------------------------------------------------
        // Get diagnoses
        //---------------------------------------------------
        sheet = workbook.getSheet(CfeResultsSheets.COHORT_DATA);
        DataTable cohortData = new DataTable(null);
        cohortData.initializeToWorkbookSheet(sheet);
        
        Set<String> diagnoses = null;
        if (diagnosisType.equals(DiagnosisType.GENDER)) {
            diagnoses = cohortData.getUniqueValues("Gender(M/F)");
        }
        else {
            diagnoses = cohortData.getUniqueValues("DxCode");
        }
        
        //---------------------------------------------
        // Create predictor list data table
        //---------------------------------------------
        String key = "Predictor";

        DataTable predictorList = new DataTable();
        
        predictorList.addColumn(key, "");
        predictorList.addColumn("Direction", "");
        predictorList.addColumn("Male", "");
        predictorList.addColumn("Female", "");
        
        // OLD:
        //predictorList.addColumn("BP", "");
        //predictorList.addColumn("MDD", "");
        //predictorList.addColumn("SZ", "");
        //predictorList.addColumn("SZA", "");
        //predictorList.addColumn("PTSD", "");
        //predictorList.addColumn("MOOD", "");
        //predictorList.addColumn("PSYCH", "");
        //predictorList.addColumn("PSYCHOSIS", "");
         
        // NEW:
        for (String dx: diagnoses) {
            predictorList.addColumn(dx,  "");    
        }
        
        predictorList.addColumn("GENDER", "");
        predictorList.addColumn("All", "");
        
        for (int i = 0; i < discoveryScores.getNumberOfRows(); i++) {
            double deScore = 0.0;
            double prioritizationScore = 0.0;
            double rawDeScore = 0.0;
            double dePercentile = 0.0;
            double validationScore = 0.0;
            
            String gene = discoveryScores.getValue(i, "Genecards Symbol");
            String probeset = discoveryScores.getValue(i, "Probe Set ID");
            String rawDeScoreString = discoveryScores.getValue(i, "DE Raw Score");
            String dePercentileString = discoveryScores.getValue(i, "DE Percentile");
            String deScoreString = discoveryScores.getValue(i, "DE Score");
            
            try {
                rawDeScore = Double.parseDouble(rawDeScoreString);
            }
            catch (NumberFormatException exception) {
                rawDeScore = 0.0;
            }
            
            try {
                dePercentile = Double.parseDouble(dePercentileString);
            }
            catch (NumberFormatException exception) {
                dePercentile = 0.0;
            }
                        
            try {
                deScore = Double.parseDouble(deScoreString);
            }
            catch (NumberFormatException exception) {
                deScore = 0.0;
            }
        
            // ? Will validation scores have these substitutions made ???????????????????????
            String predictor = gene + "biom" + probeset;
            predictor = predictor.replaceAll("/", ValidationScoresCalc.PREDICTOR_SLASH_REPLACEMENT);
            predictor = predictor.replaceAll("-", ValidationScoresCalc.PREDICTOR_HYPHEN_REPLACEMENT);
            
            if (prioritizationScores.containsKey(gene)) {
                prioritizationScore = prioritizationScores.get(gene);
            }
            else {
                this.genesNotFoundInPrioritization.add(gene);
                prioritizationScore = 0.0;
            }
            
            if (validationScores != null && validationScores.containsKey(predictor)) {
                validationScore = validationScores.get(predictor);
            }
            else {
                validationScore = 0.0;
            }

            double cfe3Score = deScore + prioritizationScore + validationScore;

            if (dePercentile >= 0.3333333333 && cfe3Score > (this.scoreCutoff - this.comparisonThreshold)) {
                String direction = "I";
                if (rawDeScore < 0.0) {
                    direction = "D";
                }

                ArrayList<String> row = new ArrayList<String>();

                row.add(predictor);
                row.add(direction);
                row.add("1"); // Male
                row.add("1"); // Female
                
                // NEW:
                for (String dx: diagnoses) {
                    row.add("1");
                }
                
                // OLD:
                //row.add("0"); // BP
                //row.add("0"); // MDD
                //row.add("0"); // SZ
                //row.add("0"); // SZA
                //row.add("0"); // PTSD
                //row.add("0"); // MOOD
                //row.add("0"); // PSYCH
                //row.add("0"); // PSYCHOSIS
                
                row.add("1"); // GENDER
                row.add("1"); // All

                predictorList.addRow(row);
            }
        }
        
        return predictorList;
    }
    
    public TreeMap<String,Double> getPrioritizationScores(XSSFWorkbook workbook) throws Exception
    {
        TreeMap<String,Double> scores = new TreeMap<String, Double>(String.CASE_INSENSITIVE_ORDER);
        
        String key = "Gene";
        
        XSSFSheet sheet = workbook.getSheet(CfeResultsSheets.PRIORITIZATION_SCORES);
        if (sheet == null) {
            String message = "Could not find \"" + CfeResultsSheets.PRIORITIZATION_SCORES
                    + "\" sheet in results workbook when trying to get prioritization scores.";
            log.severe(message);
            throw new Exception(message);            
        }
        
        DataTable cfgScoresSheet = new DataTable(key);
        cfgScoresSheet.initializeToWorkbookSheet(sheet);

        // Get scores
        for (int i = 0; i < cfgScoresSheet.getNumberOfRows(); i++) {
            String gene  = cfgScoresSheet.getValue(i, "Gene");
            String score = cfgScoresSheet.getValue(i, "Score");
            
            String[] geneList = gene.split(",");  // If list, change to single upper-case value
            gene = geneList[0].toUpperCase();
            
            Double scoreValue = 0.0;
            try {
                scoreValue = Double.parseDouble(score);
            } catch (NumberFormatException exception) {
                scoreValue = 0.0;
            }
            
            scores.put(gene, scoreValue);
        }

        return scores;
    }
    	
	public DataTable createTestingScoresInfoTable() throws Exception {
        DataTable infoTable = new DataTable("attribute");
        infoTable.insertColumn("attribute", 0, "");
        infoTable.insertColumn("value",  1,  "");
        
        ArrayList<String> row = new ArrayList<String>();
        row.add("CFE Version");
        row.add(VersionNumber.VERSION_NUMBER);
        infoTable.addRow(row);
        
        row = new ArrayList<String>();
        row.add("Time Scores Generated");
        row.add(this.scoresGeneratedTime.toString());
        infoTable.addRow(row);
        
        row = new ArrayList<String>();
        row.add("Gene Expression CSV File");
        row.add(this.geneExpressionCsvFileName);
        infoTable.addRow(row);
        
        row = new ArrayList<String>();
        row.add("Diagnosis Type");
        row.add(this.diagnosisType);
        infoTable.addRow(row);
        
        row = new ArrayList<String>();
        row.add("Score Cutoff");
        row.add(this.scoreCutoff + "");
        infoTable.addRow(row);

        row = new ArrayList<String>();
        row.add("Comparison Threshold");
        row.add(this.comparisonThreshold + "");
        infoTable.addRow(row);        
        
        row = new ArrayList<String>();
        row.add("Prediction Phene");
        row.add(this.predictionPhene);
        infoTable.addRow(row);
        
        row = new ArrayList<String>();
        row.add("Prediction Phene High Cutoff");
        row.add(this.predictionPheneHighCutoff + "");
        infoTable.addRow(row);
        
        row = new ArrayList<String>();
        row.add("Updated Master Sheet File");
        row.add(this.updatedMasterSheetCsvFileName);
        infoTable.addRow(row);
        
        row = new ArrayList<String>();
        row.add("Updated Predictor List File");
        row.add(this.updatedPredictorListCsvFileName);
        infoTable.addRow(row);
        
	    return infoTable;
	}
	

	/**
	 * 
	 * @param testType the type of the test: "state", "first-year", or "future".
	 * @param studyType the type of the study: "cross-sectional" or "longitudinal"
	 * @param phene prediction phene (only for state).
	 * @param pheneHighCutoff prediction phene high cutoff (only for state)
	 * @param masterSheetFile
	 * @param predictorListFile
	 * @param updatedPredictorListFile
	 * @param outputDir
	 * @return
	 * @throws Exception
	 */
    public String runScript(String testType, String studyType,
            String phene, double pheneHighCutoff,
            //Set<String> diagnoses, Set<String> genderDiagnoses,
            String masterSheetFile, String predictorListFile, String updatedPredictorListFile) throws Exception {
        log.info("runScript start.");
        log.info("Starting runScript for test type \"" + testType + "\" and study type \"" + studyType + "\".");
        String result = "";
        
        this.scriptDir  = new File(getClass().getResource("/R").toURI()).getAbsolutePath();
        this.scriptFile = new File(getClass().getResource("/R/Predictions-Script-ALL-Dx.R").toURI()).getAbsolutePath();
        
        this.tempDir = FileUtil.getTempDir();
        log.info("tempDir: " + tempDir + ".");
        
        //String diagnosesString = String.join(",", diagnoses);
        //String genderDiagnosesString = String.join(",", genderDiagnoses);
        
        String[] rScriptCommand = new String[11];
        rScriptCommand[0] = WebAppProperties.getRscriptPath();
        rScriptCommand[1] = this.scriptFile;
        rScriptCommand[2] = scriptDir;
        rScriptCommand[3] = testType;
        rScriptCommand[4] = studyType;
        rScriptCommand[5] = phene;
        rScriptCommand[6] = pheneHighCutoff + "";
        //rScriptCommand[7] = diagnosesString;
        //rScriptCommand[8] = genderDiagnosesString;
        rScriptCommand[7] = masterSheetFile;
        rScriptCommand[8] = predictorListFile;
        rScriptCommand[9] = updatedPredictorListFile;
        rScriptCommand[10] = tempDir;
        
        this.testingScoringCommand = "\"" + String.join("\" \"",  rScriptCommand) + "\"";
        log.info("Testing Scoring Command: " + this.testingScoringCommand);
        
        // Save R command
        if (testType == STATE && studyType == CROSS_SECTIONAL) {
            this.rCommandStateCrossSectional = this.testingScoringCommand;
        }
        else if (testType == STATE && studyType == LONGITUDINAL) {
            this.rCommandStateLongitudinal = this.testingScoringCommand;
        }
        else if (testType == FIRST_YEAR && studyType == CROSS_SECTIONAL) {
            this.rCommandFirstYearCrossSectional = this.testingScoringCommand;
        }
        else if (testType == FIRST_YEAR && studyType == LONGITUDINAL) {
            this.rCommandFirstYearLongitudinal = this.testingScoringCommand;
        }
        else if (testType == FUTURE && studyType == CROSS_SECTIONAL) {
            this.rCommandFutureCrossSectional = this.testingScoringCommand;
        }
        else if (testType == FUTURE && studyType == LONGITUDINAL) {
            this.rCommandFutureLongitudinal = this.testingScoringCommand;
        }
        
        result = this.runCommand(rScriptCommand);
        this.scriptOutput = result;
        
        return result;
    }


    public DataTable getRScriptOutputFile(String rScriptOutput) throws Exception {
        String outputFile = null;

        //---------------------------------------------------------------
        // Find the Prediction script output CSV path
        //---------------------------------------------------------------

        // Matches:
        // Prediction output file created: C:\tmp\file.csv
        // Prediction output file created: /var/lib/tomcat9/work/file.csv
        String predictionFilePatternString =
                "Prediction output file created:\\s*(.*?\\.csv)";

        Pattern predictionFilePattern = Pattern.compile(
                predictionFilePatternString,
                Pattern.CASE_INSENSITIVE
        );

        String[] lines = rScriptOutput.split("\\r?\\n");

        for (String line : lines) {

            Matcher predictionMatcher = predictionFilePattern.matcher(line);

            if (predictionMatcher.find()) {

                outputFile = predictionMatcher.group(1).trim();

                log.info("Extracted prediction CSV path: \"" + outputFile + "\"");

                break;
            }
        }


        //---------------------------------------------------------------
        // No output file found
        //---------------------------------------------------------------

        if (outputFile == null || outputFile.isEmpty()) {

            String message = "Can't find output file from Prediction R script.";

            log.severe(message);
            log.severe("Full R script output:\n" + rScriptOutput);

            throw new Exception(message);
        }


        //---------------------------------------------------------------
        // Normalize path separators
        //---------------------------------------------------------------

        outputFile = outputFile.replace("\"", "").trim();


        //---------------------------------------------------------------
        // Validate file exists
        //---------------------------------------------------------------

        File csvFile = new File(outputFile);

        if (!csvFile.exists()) {

            log.severe("CSV file does not exist: " + outputFile);

            throw new Exception(
                    "Prediction CSV file not found: " + outputFile
            );
        }


        //---------------------------------------------------------------
        // Load CSV
        //---------------------------------------------------------------

        DataTable dataTable = new DataTable(null);

        dataTable.initializeToCsv(outputFile);


        return dataTable;
    }
    
    
	/** 
	 * Executes the specified command and returns the output from the command.
	 *
	 * @param command the command to execute
	 * @return the output generated by the command
	 * @throws Exception
	 */
	public String runCommand(String[] command) throws Exception {
        StringBuilder output = new StringBuilder();
        
        log.info("run command: " + String.join(" ", command));
        
        ProcessBuilder processBuilder = new ProcessBuilder(command);
        // Do NOT redirectErrorStream — we want separate streams to distinguish errors
        // processBuilder.redirectErrorStream(true);
        
        log.info("Before prediction R script process start");
        
        Process process = processBuilder.start();
        
        // Readers for stdout and stderr
        BufferedReader stdOut = new BufferedReader(new InputStreamReader(process.getInputStream()));
        BufferedReader stdErr = new BufferedReader(new InputStreamReader(process.getErrorStream()));
        
        // Read stdout
        String line;
        while ((line = stdOut.readLine()) != null) {
            output.append(line).append("\n");
        }
        
        // Read stderr (R errors/warnings)
        while ((line = stdErr.readLine()) != null) {
            output.append("ERROR: ").append(line).append("\n");
        }
        
        log.info("Going to wait for prediction R script process...");
        int status = process.waitFor();
        
        if (status != 0) {
            log.warning("R script exited with non-zero status code: " + status);
            // Optional: uncomment if you want to throw
            // throw new Exception("Command \"" + String.join(" ", command) + "\" exited with code " + status);
        }
        
        stdOut.close();
        stdErr.close();
        
        log.info("reader closed");
        
        return output.toString();
    }
	
	public void setSession(Map<String, Object> session) {
		this.webSession = session;
		
	}
	
	public void validate() {
	}

	public Map<String, Object> getSession() {
		return webSession;
	}

    public Long getTestingDataId() {
        return testingDataId;
    }

    public void setTestingDataId(Long testingDataId) {
        this.testingDataId = testingDataId;
    }

    public List<CfeResults> getCfeResults() {
        return cfeResults;
    }

    public void setCfeResults(List<CfeResults> cfeResults) {
        this.cfeResults = cfeResults;
    }

    public CfeResults getTestingData() {
        return testingData;
    }

    public void setTestingData(CfeResults testingData) {
        this.testingData = testingData;
    }

    public File getGeneExpressionCsv() {
        return geneExpressionCsv;
    }

    public String getGeneExpressionCsvContentType() {
        return geneExpressionCsvContentType;
    }

    public void setGeneExpressionCsvContentType(String geneExpressionCsvContentType) {
        this.geneExpressionCsvContentType = geneExpressionCsvContentType;
    }

    public String getGeneExpressionCsvFileName() {
        return geneExpressionCsvFileName;
    }

    public void setGeneExpressionCsvFileName(String geneExpressionCsvFileName) {
        this.geneExpressionCsvFileName = geneExpressionCsvFileName;
    }

    public void setGeneExpressionCsv(File geneExpressionCsv) {
        this.geneExpressionCsv = geneExpressionCsv;
    }

    public double getScoreCutoff() {
        return scoreCutoff;
    }

    public void setScoreCutoff(double scoreCutoff) {
        this.scoreCutoff = scoreCutoff;
    }

    public List<String> getGenesNotFoundInPrioritization() {
        return genesNotFoundInPrioritization;
    }

    public void setGenesNotFoundInPrioritization(List<String> genesNotFoundInPrioritization) {
        this.genesNotFoundInPrioritization = genesNotFoundInPrioritization;
    }

    public String getScriptOutput() {
        return scriptOutput;
    }

    public void setScriptOutput(String scriptOutput) {
        this.scriptOutput = scriptOutput;
    }

    public String getTempDir() {
        return tempDir;
    }

    public void setTempDir(String tempDir) {
        this.tempDir = tempDir;
    }

    public String getScriptDir() {
        return scriptDir;
    }

    public void setScriptDir(String scriptDir) {
        this.scriptDir = scriptDir;
    }

    public String getScriptFile() {
        return scriptFile;
    }

    public void setScriptFile(String scriptFile) {
        this.scriptFile = scriptFile;
    }

    public String getTestingScoringCommand() {
        return testingScoringCommand;
    }

    public void setTestingScoringCommand(String testingScoringCommand) {
        this.testingScoringCommand = testingScoringCommand;
    }

    public ArrayList<String> getPhenes() {
        return phenes;
    }

    public void setPhenes(ArrayList<String> phenes) {
        this.phenes = phenes;
    }

    public boolean isStateCrossSectional() {
        return stateCrossSectional;
    }

    public void setStateCrossSectional(boolean stateCrossSectional) {
        this.stateCrossSectional = stateCrossSectional;
    }

    public boolean isStateLongitudinal() {
        return stateLongitudinal;
    }

    public void setStateLongitudinal(boolean stateLongitudinal) {
        this.stateLongitudinal = stateLongitudinal;
    }

    public String getPredictionPhene() {
        return predictionPhene;
    }

    public void setPredictionPhene(String predictionPhene) {
        this.predictionPhene = predictionPhene;
    }

    public Double getPredictionPheneHighCutoff() {
        return predictionPheneHighCutoff;
    }

    public void setPredictionPheneHighCutoff(Double predictionPheneHighCutoff) {
        this.predictionPheneHighCutoff = predictionPheneHighCutoff;
    }

    public boolean isFirstYearCrossSectional() {
        return firstYearCrossSectional;
    }

    public void setFirstYearCrossSectional(boolean firstYearCrossSectional) {
        this.firstYearCrossSectional = firstYearCrossSectional;
    }

    public boolean isFirstYearLongitudinal() {
        return firstYearLongitudinal;
    }

    public void setFirstYearLongitudinal(boolean firstYearLongitudinal) {
        this.firstYearLongitudinal = firstYearLongitudinal;
    }

    public boolean isFutureCrossSectional() {
        return futureCrossSectional;
    }

    public void setFutureCrossSectional(boolean futureCrossSectional) {
        this.futureCrossSectional = futureCrossSectional;
    }

    public boolean isFuturetLongitudinal() {
        return futuretLongitudinal;
    }

    public void setFuturetLongitudinal(boolean futuretLongitudinal) {
        this.futuretLongitudinal = futuretLongitudinal;
    }

    public File getUpdatedPredictorListCsv() {
        return updatedPredictorListCsv;
    }

    public void setUpdatedPredictorListCsv(File updatedPredictorListCsv) {
        this.updatedPredictorListCsv = updatedPredictorListCsv;
    }

    public String getUpdatedPredictorListCsvContentType() {
        return updatedPredictorListCsvContentType;
    }

    public void setUpdatedPredictorListCsvContentType(String updatedPredictorListCsvContentType) {
        this.updatedPredictorListCsvContentType = updatedPredictorListCsvContentType;
    }

    public String getUpdatedPredictorListCsvFileName() {
        return updatedPredictorListCsvFileName;
    }

    public void setUpdatedPredictorListCsvFileName(String updatedPredictorListCsvFileName) {
        this.updatedPredictorListCsvFileName = updatedPredictorListCsvFileName;
    }

    public String getPredictorListFile() {
        return predictorListFile;
    }

    public void setPredictorListFile(String predictorListFile) {
        this.predictorListFile = predictorListFile;
    }

    public String getTestingMasterSheetFile() {
        return testingMasterSheetFile;
    }

    public void setTestingMasterSheetFile(String testingMasterSheetFile) {
        this.testingMasterSheetFile = testingMasterSheetFile;
    }

    public String getUpdatedPredictorListTempFile() {
        return updatedPredictorListTempFile;
    }

    public void setUpdatedPredictorListTempFile(String updatedPredictorListTempFile) {
        this.updatedPredictorListTempFile = updatedPredictorListTempFile;
    }

    public String getFinalMasterSheetFile() {
        return finalMasterSheetFile;
    }

    public void setFinalMasterSheetFile(String finalMasterSheetFile) {
        this.finalMasterSheetFile = finalMasterSheetFile;
    }

    
    //------------------------------------------------
    // Updated master sheet getters and setters
    //------------------------------------------------
    public File getUpdatedMasterSheetCsv() {
        return updatedMasterSheetCsv;
    }

    public void setUpdatedMasterSheetCsv(File updatedMasterSheetCsv) {
        this.updatedMasterSheetCsv = updatedMasterSheetCsv;
    }

    public String getUpdatedMasterSheetCsvContentType() {
        return updatedMasterSheetCsvContentType;
    }

    public void setUpdatedMasterSheetCsvContentType(String updatedMasterSheetCsvContentType) {
        this.updatedMasterSheetCsvContentType = updatedMasterSheetCsvContentType;
    }

    public String getUpdatedMasterSheetCsvFileName() {
        return updatedMasterSheetCsvFileName;
    }

    public void setUpdatedMasterSheetCsvFileName(String updatedMasterSheetCsvFileName) {
        this.updatedMasterSheetCsvFileName = updatedMasterSheetCsvFileName;
    }

    public String getUpdatedMasterSheetTempFile() {
        return updatedMasterSheetTempFile;
    }

    public void setUpdatedMasterSheetTempFile(String updatedMasterSheetTempFile) {
        this.updatedMasterSheetTempFile = updatedMasterSheetTempFile;
    }


    
    public String getPredictionOutputFile() {
        return predictionOutputFile;
    }

    public void setPredictionOutputFile(String predictionOutputFile) {
        this.predictionOutputFile = predictionOutputFile;
    }

    public Date getScoresGeneratedTime() {
        return scoresGeneratedTime;
    }

    public void setScoresGeneratedTime(Date scoresGeneratedTime) {
        this.scoresGeneratedTime = scoresGeneratedTime;
    }

    public Long getCfeResultsId() {
        return cfeResultsId;
    }

    public void setCfeResultsId(Long cfeResultsId) {
        this.cfeResultsId = cfeResultsId;
    }

    public String getrScriptOutputFileStateCrossSectional() {
        return rScriptOutputFileStateCrossSectional;
    }

    public void setrScriptOutputFileStateCrossSectional(String rScriptOutputFileStateCrossSectional) {
        this.rScriptOutputFileStateCrossSectional = rScriptOutputFileStateCrossSectional;
    }

    public String getrScriptOutputFileStateLongitudinal() {
        return rScriptOutputFileStateLongitudinal;
    }

    public void setrScriptOutputFileStateLongitudinal(String rScriptOutputFileStateLongitudinal) {
        this.rScriptOutputFileStateLongitudinal = rScriptOutputFileStateLongitudinal;
    }

    public String getrScriptOutputFileFirstYearCrossSectional() {
        return rScriptOutputFileFirstYearCrossSectional;
    }

    public void setrScriptOutputFileFirstYearCrossSectional(String rScriptOutputFileFirstYearCrossSectional) {
        this.rScriptOutputFileFirstYearCrossSectional = rScriptOutputFileFirstYearCrossSectional;
    }

    public String getrScriptOutputFileFirstYearLongitudinal() {
        return rScriptOutputFileFirstYearLongitudinal;
    }

    public void setrScriptOutputFileFirstYearLongitudinal(String rScriptOutputFileFirstYearLongitudinal) {
        this.rScriptOutputFileFirstYearLongitudinal = rScriptOutputFileFirstYearLongitudinal;
    }

    public String getrScriptOutputFileFutureCrossSectional() {
        return rScriptOutputFileFutureCrossSectional;
    }

    public void setrScriptOutputFileFutureCrossSectional(String rScriptOutputFileFutureCrossSectional) {
        this.rScriptOutputFileFutureCrossSectional = rScriptOutputFileFutureCrossSectional;
    }

    public String getrScriptOutputFileFutureLongitudinal() {
        return rScriptOutputFileFutureLongitudinal;
    }

    public void setrScriptOutputFileFutureLongitudinal(String rScriptOutputFileFutureLongitudinal) {
        this.rScriptOutputFileFutureLongitudinal = rScriptOutputFileFutureLongitudinal;
    }

    public String getrCommandStateCrossSectional() {
        return rCommandStateCrossSectional;
    }

    public void setrCommandStateCrossSectional(String rCommandStateCrossSectional) {
        this.rCommandStateCrossSectional = rCommandStateCrossSectional;
    }

    public String getrCommandStateLongitudinal() {
        return rCommandStateLongitudinal;
    }

    public void setrCommandStateLongitudinal(String rCommandStateLongitudinal) {
        this.rCommandStateLongitudinal = rCommandStateLongitudinal;
    }

    public String getrCommandFirstYearCrossSectional() {
        return rCommandFirstYearCrossSectional;
    }

    public void setrCommandFirstYearCrossSectional(String rCommandFirstYearCrossSectional) {
        this.rCommandFirstYearCrossSectional = rCommandFirstYearCrossSectional;
    }

    public String getrCommandFirstYearLongitudinal() {
        return rCommandFirstYearLongitudinal;
    }

    public void setrCommandFirstYearLongitudinal(String rCommandFirstYearLongitudinal) {
        this.rCommandFirstYearLongitudinal = rCommandFirstYearLongitudinal;
    }

    public String getrCommandFutureCrossSectional() {
        return rCommandFutureCrossSectional;
    }

    public void setrCommandFutureCrossSectional(String rCommandFutureCrossSectional) {
        this.rCommandFutureCrossSectional = rCommandFutureCrossSectional;
    }

    public String getrCommandFutureLongitudinal() {
        return rCommandFutureLongitudinal;
    }

    public void setrCommandFutureLongitudinal(String rCommandFutureLongitudinal) {
        this.rCommandFutureLongitudinal = rCommandFutureLongitudinal;
    }

    public double getComparisonThreshold() {
        return comparisonThreshold;
    }

    public void setComparisonThreshold(double comparisonThreshold) {
        this.comparisonThreshold = comparisonThreshold;
    }
    
    public Double getPredictionComparisonThreshold() {
        return predictionComparisonThreshold;
    }

    public void setPredictionComparisonThreshold(Double predictionComparisonThreshold) {
        this.predictionComparisonThreshold = predictionComparisonThreshold;
    }

    public String getrScriptOutputStateCrossSectional() {
        return rScriptOutputStateCrossSectional;
    }

    public void setrScriptOutputStateCrossSectional(String rScriptOutputStateCrossSectional) {
        this.rScriptOutputStateCrossSectional = rScriptOutputStateCrossSectional;
    }

    public String getrScriptOutputStateLongitudinal() {
        return rScriptOutputStateLongitudinal;
    }

    public void setrScriptOutputStateLongitudinal(String rScriptOutputStateLongitudinal) {
        this.rScriptOutputStateLongitudinal = rScriptOutputStateLongitudinal;
    }

    public String getrScriptOutputFirstYearCrossSectional() {
        return rScriptOutputFirstYearCrossSectional;
    }

    public void setrScriptOutputFirstYearCrossSectional(String rScriptOutputFirstYearCrossSectional) {
        this.rScriptOutputFirstYearCrossSectional = rScriptOutputFirstYearCrossSectional;
    }

    public String getrScriptOutputFirstYearLongitudinal() {
        return rScriptOutputFirstYearLongitudinal;
    }

    public void setrScriptOutputFirstYearLongitudinal(String rScriptOutputFirstYearLongitudinal) {
        this.rScriptOutputFirstYearLongitudinal = rScriptOutputFirstYearLongitudinal;
    }

    public String getrScriptOutputFutureCrossSectional() {
        return rScriptOutputFutureCrossSectional;
    }

    public void setrScriptOutputFutureCrossSectional(String rScriptOutputFutureCrossSectional) {
        this.rScriptOutputFutureCrossSectional = rScriptOutputFutureCrossSectional;
    }

    public String getrScriptOutputFutureLongitudinal() {
        return rScriptOutputFutureLongitudinal;
    }
    
    public void setrScriptOutputFutureLongitudinal(String rScriptOutputFutureLongitudinal) {
        this.rScriptOutputFutureLongitudinal = rScriptOutputFutureLongitudinal;
    }

    public String getDiagnosisType() {
        return diagnosisType;
    }

    public void setDiagnosisType(String diagnosisType) {
        this.diagnosisType = diagnosisType;
    }

}
