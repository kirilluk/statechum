/* Copyright (c) 2013 The University of Sheffield.
 * 
 * This file is part of StateChum.
 * 
 * StateChum is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 * 
 * StateChum is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 * 
 * You should have received a copy of the GNU General Public License
 * along with StateChum.  If not, see <http://www.gnu.org/licenses/>.
 */

package statechum.analysis.learning.experiments.MarkovEDSM;

import java.io.File;
import java.io.IOException;
import java.nio.file.FileSystems;
import java.nio.file.Files;
import java.util.*;
import java.util.concurrent.*;

import statechum.*;
import statechum.Configuration.STATETREE;
import statechum.Configuration.ScoreMode;
import statechum.DeterministicDirectedSparseGraph.CmpVertex;
import statechum.GlobalConfiguration.G_PROPERTIES;
import statechum.analysis.learning.*;
import statechum.analysis.learning.MarkovClassifier.ConsistencyChecker;
import statechum.analysis.learning.experiments.ExperimentRunner;
import statechum.analysis.learning.experiments.PairSelection.PairQualityLearner;
import statechum.analysis.learning.experiments.SGE_ExperimentRunner;
import statechum.analysis.learning.experiments.UASExperiment;
import statechum.analysis.learning.experiments.SGE_ExperimentRunner.RunSubExperiment;
import statechum.analysis.learning.experiments.PairSelection.ExperimentResult;
import statechum.analysis.learning.experiments.PairSelection.LearningAlgorithms;
import statechum.analysis.learning.experiments.PairSelection.LearningSupportRoutines;
import statechum.analysis.learning.experiments.PairSelection.LearningAlgorithms.StateMergingStatistics;
import statechum.analysis.learning.experiments.PairSelection.LearningAlgorithms.ComputeMergeStatisticsWhenTheCorrectSolutionIsKnown;
import statechum.analysis.learning.experiments.PairSelection.LearningAlgorithms.ReferenceLearner;
import statechum.analysis.learning.experiments.PairSelection.PairQualityLearner.DifferenceToReferenceDiff;
import statechum.analysis.learning.experiments.PairSelection.PairQualityLearner.DifferenceToReferenceLanguageBCR;
import statechum.analysis.learning.experiments.PairSelection.PairQualityLearner.SampleData;
import statechum.analysis.learning.experiments.PairSelection.PairQualityLearner.ScoresForGraph;
import statechum.analysis.learning.experiments.mutation.DiffExperiments.MachineGenerator;
import statechum.analysis.learning.observers.ProgressDecorator.LearnerEvaluationConfiguration;
import statechum.analysis.learning.rpnicore.*;
import statechum.analysis.learning.rpnicore.AMEquivalenceClass.IncompatibleStatesException;
import statechum.analysis.learning.rpnicore.RandomPathGenerator.RandomLengthGenerator;

import static statechum.analysis.learning.experiments.MarkovEDSM.MarkovExperiment.RESULT_SECTION.*;
import static statechum.analysis.learning.experiments.MarkovEDSM.MarkovExperiment.RESULT_VALUES.*;
import static statechum.analysis.learning.experiments.MarkovEDSM.MarkovLearningParameters.parseMarkovParametersColumnFromCSV;
import static statechum.analysis.learning.experiments.MarkovEDSM.MarkovLearningParameters.parseMarkovParametersRowFromCSV;
import static statechum.analysis.learning.experiments.PairSelection.LearningAlgorithms.constructLearner;
import static statechum.analysis.learning.experiments.PairSelection.PairQualityLearner.ScoresForGraph.constChunkLen;
import static statechum.analysis.learning.experiments.SGE_ExperimentRunner.PhaseEnum.COUNT_TASKS_PARALLELPTA;
import static statechum.analysis.learning.experiments.SGE_ExperimentRunner.RunSubExperiment.sanitiseFileName;
import static statechum.analysis.learning.rpnicore.AbstractLearnerGraph.LearningAbortedReason.LEARNING_OK;


public class MarkovExperiment
{
	
	public static final String directoryNamePrefix = "markov";
	public static final String directoryExperimentResult = "experimentresult";
	public static final String directoryExperimentStatistics = "experimentstatistics";

	public static final String nameComponentSeparator = "_";
	/** We might have pre-generated a number of PTA with varying transition coverage. Select the best one.
	 *
	 * @param nameOfPerfectPTA name of PTA to be considered perfect (100% transition coverage).
	 * @param ptaNames names of PTAs
	 * @return The one with highest transition coverage (as part of file name) as well as the seed that was used to generate it.
	 */
	public static Pair<File,Long> selectBestPTAFromIncomplete(File nameOfPerfectPTA, File [] ptaNames) {
		int bestCoverage = 0;
		long bestSeed = -1;
		File bestFile = null;

		int perfectNameLen = nameOfPerfectPTA.getName().length();
		for(File fileName:ptaNames)
			if (fileName.getParentFile().getAbsolutePath().equals(nameOfPerfectPTA.getParentFile().getAbsolutePath()) && fileName.getName().startsWith(nameOfPerfectPTA.getName()))
			{
				String [] components =  fileName.getName().substring(perfectNameLen).split(nameComponentSeparator);
				if (components.length != 3 || !components[0].isEmpty())
					continue;
				int newCoverage = Integer.parseInt(components[2]);
				if (newCoverage > bestCoverage) {
					bestCoverage = newCoverage;bestSeed = Long.parseLong(components[1]);bestFile = fileName;
				}
			}

		return new Pair<>(bestFile,bestSeed);
	}

	public static class MarkovLearnerRunner extends UASExperiment<MarkovLearningParameters,ExperimentResult<MarkovLearningParameters>>
	{
		public final String AUTOMATA_PATH="AUTOMATA";
		public final String PTA_PATH="PTA";
		/** Starting point for the seed that is used to generate reference graph. Initial value is zero because it is set by generateReferenceFSM.
		 * Where reference FSM is a case study, the value retains its zero.
		 */
		protected final int referenceGeneratorRandomSeed;
		protected final String automataParameters;
		protected final SGE_ExperimentRunner.FileNameToUse filenameForAutomaton;
		protected final String automataPathName;
		protected String ptaPathName;
		protected SGE_ExperimentRunner.FileNameToUse filenameForPTA;

		protected MachineGenerator mg;

		public SGE_ExperimentRunner.FileNameToUse getFilenameForPTA()
		{
			return filenameForPTA;
		}
		public SGE_ExperimentRunner.FileNameToUse getFilenameForAutomaton()
		{
			return filenameForAutomaton;
		}

		public void constructWalkParameters() {
			String walkParameters = automataParameters + // ensure that automata parameters are stored, next is the type of walk and its parameters
					"#"+(par.walkType != null? (par.walkType+"-"+par.explorationPreference+"-"+par.selectionPenalty):RandomPathGenerator.defaultWalkType().toString())+
					// now report the number of traces and their length, as well as training sample. This is always part of the row ID but we record it just in case.
					"_"+par.traceQuantity+"_"+(int)(par.traceLengthMultiplier * par.states)+"_"+par.trainingSample;

			ptaPathName = graphFileNameDir.fileName + File.separator + PTA_PATH;
			filenameForPTA = new SGE_ExperimentRunner.FileNameToUse(graphFileNameDir.dirToUse,
					ptaPathName + File.separator+sanitiseFileName(nameGENERATEDPTA) + "_" + walkParameters + ".xml");
		}

		public MarkovLearnerRunner(String outDir, MarkovLearningParameters parameters, LearnerEvaluationConfiguration cnf)
		{
			super(outDir,parameters,cnf,null);
			referenceGeneratorRandomSeed = Objects.hash(par.sample,par.perStateSquaredDensityMultipliedBy100,par.states);

			automataParameters =
					par.states+"_"+par.perStateSquaredDensityMultipliedBy100+"_"+par.alphabetMultiplier+"_"+par.sample+"_"+referenceGeneratorRandomSeed;
			automataPathName = graphFileNameDir.fileName + File.separator + AUTOMATA_PATH;
			filenameForAutomaton = new SGE_ExperimentRunner.FileNameToUse(graphFileNameDir.dirToUse, automataPathName + File.separator + automataParameters + ".xml");
			constructWalkParameters();
		}


		/** Constructs a reference graph and assigns it to member variable <pre>referenceGraph</pre>. This is a separate method to permit overriding by subclasses.
		 */
		public void generateReferenceFSM()
		{
			final int alphabet = (int)(par.alphabetMultiplier*par.states);
			// density refers to the number of transitions per state. It is defined as a multiplier of a number
			// of states because we would like 100% to refer to a fully-connected graph (which is hence useless
			// as it accepts everything).
			final double density = (double) (par.states * par.perStateSquaredDensityMultipliedBy100) / 100.;
			MachineGenerator mg = new MachineGenerator(par.states, 400 , (int)Math.round((double)par.states/5));mg.setGenerateConnected(true);

			try {
			// reference graph has no reject-states, because we assume that undefined transitions lead to reject states.
				referenceGraph = mg.nextMachine(alphabet, density,referenceGeneratorRandomSeed, learnerInitConfiguration.config, learnerInitConfiguration.getLabelConverter()).pathroutines.buildDeterministicGraph();
			} catch (IncompatibleStatesException e) {
				Helper.throwUnchecked("failed to generate graph", e);
			}
		}

		/** Constructs a PTA to learn an FSM from. This could be based on a reference graph or obtained externally. */
		public LearnerGraph constructPTA() {
			return constructPTA(false,-1);
		}

		/** Loads a PTA if it has been stored. Otherwise, generates it. The generated PTA is saved if saveGeneratedPTA is true
		 * and the time it took to generate is greater than the provided value. If the provided value is negative, it is
		 * effectively unused (and whether saved is determined by saveGeneratedPTA).
		 *
		 * @param saveGeneratedPTA whether to save generated PTA
		 * @param how_long_it_has_to_take_to_warrant_saving how long it has to take to generate the PTA in order for it to make sense to save it.
		 * @return constructed PTA (either loaded from the disk or generated).
		 */
		public LearnerGraph constructPTA(boolean saveGeneratedPTA, long how_long_it_has_to_take_to_warrant_saving)
		{
			// Use a random generator selector passed as a parameter.
			long attemptCounter = 0;
			LearnerGraph pta = null;

			File ptaPreGenerated = new File(filenameForPTA.toFileName());// get the name for 100% transition coverage
			if (!ptaPreGenerated.exists())// if we do not have one, list existing files, looking for the best coverage we got so far
				// (these PTAs are generated by running experiment with COUNT_TASKS_PARALLELPTA or COUNT_TASKS_PTA).

				ptaPreGenerated = selectBestPTAFromIncomplete(
						ptaPreGenerated,
						new File(filenameForPTA.toFileName()).getParentFile().listFiles()).firstElem;

			if (ptaPreGenerated != null && ptaPreGenerated.exists()) {
				// We already have a recorded PTA for this reference graph and row ID hence load it.
				// The intention is to cut the time needed to generate walks because a lot of experiments will
				// start with the same PTA. Generation of such PTA that achieves coverage is time-consuming: sometimes around 10 min for 40 states
				// for a single trace. Possibly needs biasing but since 10 min is broadly ok, we can go with this.
				pta = new LearnerGraph(learnerInitConfiguration.config);
                try {
                    AbstractPersistence.loadGraph(ptaPreGenerated, pta, learnerInitConfiguration.getLabelConverter());
                } catch (IOException e) {
					pta = null;// failed to load, need to generate
                }

				if (pta != null) {
					// Loaded ok, now report which file was loaded and give a warning if this was a PTA with incomplete coverage of transitions.
					// At this point, we need to construct a name that reflects the loaded PTA which is not necessarily the one we intended to load.
					// The good news is that it is different only in the last component.
					assert ptaPreGenerated.getAbsolutePath().startsWith(new File(filenameForPTA.dirToUse).getAbsolutePath() + File.separator): "The path "+ptaPreGenerated.getAbsolutePath()+" should start with "+(new File(filenameForPTA.dirToUse).getAbsolutePath()) + File.separator;
					SGE_ExperimentRunner.FileNameToUse fileLoaded = new SGE_ExperimentRunner.FileNameToUse(
							filenameForPTA.dirToUse, ptaPreGenerated.getAbsolutePath().substring(filenameForPTA.dirToUse.length()+1));
					SGE_ExperimentRunner.handleDataPointBeingOpened(fileLoaded);// report using the PTA that was stored for this set of learners.
					if (!ptaPreGenerated.equals(new File(filenameForPTA.toFileName())))
						System.out.println("Choosing pre-generated imperfect PTA "+ptaPreGenerated.getName());
					return pta;
				}
            }

			long ptaGenerationStartTime = LearningSupportRoutines.getThreadTime();
			boolean generationReported = false;
			int bestCoverage = 0;
			do {
				pta = new LearnerGraph(learnerInitConfiguration.config);
				RandomPathGenerator generator = new RandomPathGenerator(referenceGraph, new Random(par.trainingSample + attemptCounter), 5, null);
				if (par.walkType != null) {
					generator.setWalkType(par.walkType);
					generator.setExplorationPreferenceAndPenalty(par.explorationPreference, par.selectionPenalty);
				}
				// Using 2*par.traceQuantity reflects the original goal to generate an equal number of positive and
				// negative traces hence an input to generateRandomPosNeg was expected to be even.
				// We are not doing this now, instead only generating positive traces in quantity par.traceQuantity.
				generator.generateRandomPosNeg(2 * par.traceQuantity, 1, false, new RandomLengthGenerator() {

					@Override
					public int getLength() {
						return (int) (par.traceLengthMultiplier * par.states);
					}

					@Override
					public int getPrefixLength(int len) {
						return len;
					}
				}, true, false, null, null);

				pta.paths.augmentPTA(generator.getAllSequences(0));

				LearnerGraph trimmedGraph = LearningSupportRoutines.trimUncoveredTransitions(pta, referenceGraph);
				if (trimmedGraph.pathroutines.countEdges() == referenceGraph.pathroutines.countEdges())
					break;// achieved coverage

				int currentCoverage =  100 * trimmedGraph.pathroutines.countEdges()/referenceGraph.pathroutines.countEdges();
				if (currentCoverage > bestCoverage) {
					bestCoverage = currentCoverage;
					if (saveGeneratedPTA && how_long_it_has_to_take_to_warrant_saving*6 < LearningSupportRoutines.getThreadTime() - ptaGenerationStartTime) {
						try {
							System.out.println(filenameForPTA.fileName + " best coverage: "+bestCoverage);
							statechum.analysis.learning.experiments.UASExperiment.mkDir(graphFileNameDir.dirToUse + File.separator + ptaPathName);
							pta.storage.writeGraphML(filenameForPTA.toFileName()+nameComponentSeparator+attemptCounter+nameComponentSeparator+bestCoverage);
						} catch (IOException e) {
							throw new RuntimeException("Failed to write generated PTA to " + filenameForPTA, e);
						}
					}
				}

				attemptCounter+=1000;
//				if (how_long_it_has_to_take_to_warrant_saving *2 < LearningSupportRoutines.getThreadTime() - ptaGenerationStartTime && !generationReported) {
//					System.out.println("Generating " + filenameForPTA.fileName);generationReported = true;
//					par.walkType = WALKTYPE_AIMFORTRANSITIONCOVER_PREFERNONLOOP;
//					par.explorationPreference = 0.6;par.selectionPenalty = 10;
//					constructWalkParameters();
//				}
			}
			while (true);

			long ptaGenerationEndTime = LearningSupportRoutines.getThreadTime();

			if (saveGeneratedPTA && how_long_it_has_to_take_to_warrant_saving < ptaGenerationEndTime - ptaGenerationStartTime) {
				try {
					statechum.analysis.learning.experiments.UASExperiment.mkDir(graphFileNameDir.dirToUse + File.separator + ptaPathName);
					pta.storage.writeGraphML(filenameForPTA.toFileName());
				} catch (IOException e) {
					throw new RuntimeException("Failed to write generated PTA to " + filenameForPTA, e);
				}
			}
            return pta;
		}

		long startTime = 0;

		public void reportWSetSize() {
			int wsetInputs = 0;
			for(List<Label> seq:WMethod.computeWSet_reducedmemory(referenceGraph))
				wsetInputs+=seq.size();
			int testInputs = 0;
			for(List<Label> seq:referenceGraph.wmethod.computeNewTestSet(0))
				testInputs+=seq.size();
			System.out.println(filenameForAutomaton.toFileName()+","+wsetInputs+","+testInputs);
		}

		/** Checks that the saved automaton matches the generated one. If current automaton was not saved, saves it. */
		public void saveAndCheckGeneratedAutomaton() {
			if (referenceGraph == null)
				generateReferenceFSM();

			if (new File(filenameForAutomaton.toFileName()).exists()) {
				// We already have a recorded automata, check that the generated one matches
				LearnerGraph existingAutomaton = new LearnerGraph(learnerInitConfiguration.config);
				try {
					AbstractPersistence.loadGraph(filenameForAutomaton.toFileName(), existingAutomaton, learnerInitConfiguration.getLabelConverter());
				} catch (IOException e) {
					throw new RuntimeException("Failed to load automaton from "+filenameForAutomaton, e);
				}

				WMethod.DifferentFSMException diff = WMethod.checkM(referenceGraph, referenceGraph.getInit(),existingAutomaton,existingAutomaton.getInit(), WMethod.VERTEX_COMPARISON_KIND.NONE,false);
				if (diff != null)
					throw new RuntimeException("Loaded automaton is different from the generated one for "+filenameForAutomaton);
			}
			else
				try {
					statechum.analysis.learning.experiments.UASExperiment.mkDir(graphFileNameDir.dirToUse + File.separator + automataPathName);
					referenceGraph.storage.writeGraphML(filenameForAutomaton.toFileName());
				} catch (IOException e) {
					throw new RuntimeException("Failed to write generated Automaton to "+filenameForAutomaton.toFileName(), e);
				}
		}

		public void generateAndSavePTA(long how_long_it_has_to_take_to_warrant_saving) {
			if (referenceGraph == null)
				generateReferenceFSM();
			saveAndCheckGeneratedAutomaton();

			constructPTA(true, how_long_it_has_to_take_to_warrant_saving);
		}

		@Override
		public ExperimentResult<MarkovLearningParameters> runexperiment() throws Exception 
		{
			if (referenceGraph == null)
				generateReferenceFSM();
			saveGraph(nameReference,referenceGraph);

			ExperimentResult<MarkovLearningParameters> outcome = new ExperimentResult<>(par);
			learnerInitConfiguration.testSet = LearningAlgorithms.buildEvaluationSet(referenceGraph);
			
			LearnerGraph pta = constructPTA();
	
			final MarkovModel markovModel = new MarkovModel(par.markovParameters.chunkLen,true,true,true,false);
			markovModel.createMarkovFromPositiveDataAndGenerateInversePredictions(new ArrayList<>(),true);// use the new 'positive' version of fanout inconsistency computation.
			new MarkovClassifierLG(markovModel, pta,null).updateMarkov(false);

//			if (par.learnerToUse.isMarkov() &&
//					par.markovParameters.useCentreVertex == false && par.markovParameters.weightOfInconsistencies.weight == 2.0 && // we pick a very
//					(par instanceof E_MarkovCaseStudies.MarkovLearningCaseStudyParameters) && ((E_MarkovCaseStudies.MarkovLearningCaseStudyParameters)par).getReportMarkovStatistics()) {
//				MarkovModel.HistogramResult histogram = markovModel.computeHistogram();
//				System.out.println("case study,"+par.sample+",("+par.getColumnID()+"),Prefix len,"+(par.markovParameters.chunkLen-1)+",number of entries,"+histogram.numberOfValues+",average,"+histogram.average+",median,"+histogram.median+",top30percent,"+histogram.top30percent +",top10percent,"+histogram.top10percent);
//			}
			pta.clearColours();

			assert pta.getStateNumber() == pta.getAcceptStateNumber() : "graph with negatives but onlyUsePositives is set";
			
			final Configuration deepCopy = pta.config.copy();deepCopy.setLearnerCloneGraph(true);
			LearnerGraph ptaCopy = new LearnerGraph(deepCopy);LearnerGraph.copyGraphs(pta, ptaCopy);

//			LearnerGraph trimmedReference = LearningSupportRoutines.trimUncoveredTransitions(pta,referenceGraph);
			final ConsistencyChecker checker = par.markovParameters.penaliseMissingPaths?
					new MarkovClassifier.DifferentPredictionsInconsistencyNoBlacklistingIncludeMissingPrefixes() :
					new MarkovClassifier.DifferentPredictionsInconsistencyNoBlacklisting();
			long inconsistencyForTheReferenceGraph = MarkovClassifier.computeInconsistency(referenceGraph, null, markovModel, checker,false);

			PerformFirstMerge firstMerge = new PerformFirstMerge();firstMerge.ptaToUseForInference=pta;
			if (par.markovParameters.useCentreVertex)
			{
				saveGraph(namePTABEFORECENTRE,pta);
				// This replaces firstMerge.ptaToUseForInference with a graph built by merging around the most-connected vertex
				firstMerge.buildFirstGraph(pta, referenceGraph, par.markovParameters, markovModel, checker);
				if (par.usePrintf) {
					LearnerGraphND inverseOfPtaAfterInitialMerge = MarkovClassifier.computeInverseGraph(firstMerge.ptaToUseForInference);
					System.out.println("Centre vertex: " + firstMerge.vertexWithMostTransitions + " number of transitions: " +
							WaveBlueFringe.countTransitions(firstMerge.ptaToUseForInference,
									inverseOfPtaAfterInitialMerge, firstMerge.vertexWithMostTransitions)+
							" , reduction: "+pta.getStateNumber()+" -> "+firstMerge.ptaToUseForInference.getStateNumber());
				}
			}
	
			SampleData dataSample = new SampleData(referenceGraph,null);

			EDSM_MarkovLearner markovLearner = null;
			ComputeMergeStatisticsWhenTheCorrectSolutionIsKnown redReducer = null;
			saveGraph(namePTA, firstMerge.ptaToUseForInference);// although it may seem that pars.getExperimentID()
			// would be a better name than a full name, in cases where we use a middle vertex PTA to start from is
			// different to the one generated from a reference graph. Hence using full name and recording lots of graphs.

			// Ideally, we would like to record learnt graph and only rebuilt comparison results when asked. This is
			// not possible because without a learning process there is no record which mergers
			// were right or not and we will not have information how long it took for a learner to complete learning.
			LearnerGraph ptaBuilt = firstMerge.ptaToUseForInference;
			Learner learnerOfPairs;
			switch(par.learnerToUse)
			{
				case SCORING_MARKOV:
					redReducer = new ComputeMergeStatisticsWhenTheCorrectSolutionIsKnown(referenceGraph,false,par.markovParameters.chunkLen,par.reportMergeStatisticsWhenTheCorrectSolutionIsKnown);
					markovLearner = new EDSM_MarkovLearner(learnerInitConfiguration,ptaBuilt,0,
							par.markovParameters,ScoreMode.ONLYOVERRIDE, redReducer);
					markovLearner.setMarkov(markovModel);markovLearner.setChecker(checker);
					learnerOfPairs = markovLearner;
					break;
                case SCORING_ORACLE_STATISTICS:
                    redReducer = new ComputeMergeStatisticsWhenTheCorrectSolutionIsKnown(referenceGraph,false,par.markovParameters.chunkLen,par.reportMergeStatisticsWhenTheCorrectSolutionIsKnown);
                    markovLearner = new LearnerRelyingOnOracle(learnerInitConfiguration,ptaBuilt,0,
                            par.markovParameters,ScoreMode.GENERAL_NOFULLMERGE, redReducer,referenceGraph);
                    markovLearner.setMarkov(markovModel);markovLearner.setChecker(checker);
                    learnerOfPairs = markovLearner;
                    break;
				default:
					// ScoreMode.GENERAL_NOFULLMERGE is ok here because all states are accept-states,
					// otherwise GENERAL_PLUS_NOFULLMERGE might have been a better choice.
					redReducer = new ComputeMergeStatisticsWhenTheCorrectSolutionIsKnown(referenceGraph,false);
					learnerOfPairs = constructLearner(learnerInitConfiguration,ptaBuilt, par.learnerToUse,ScoreMode.GENERAL_NOFULLMERGE,redReducer);
					break;
			}

			startTime = LearningSupportRoutines.getThreadTime();
			LearnerGraph learntGraph = learnerOfPairs.learnMachine(new LinkedList<>(), new LinkedList<>());
			if (firstMerge.verticesToMergeBasedOnInitialPTA != null && par.markovParameters.mergeIdentifiedPathsAfterInference)
			{	// This accounts for learning from PTA where certain states are going to be eventually
			 	// merged (such as those with 'reset' transition leading from them) and accounting for such eventual
				// mergers them in the score computation, but keeping the inference process close to classical EDSM
				// where blue states are roots of trees. After learning is complete, we merge the remaining states
				// (an operation that by construction is expected to be possible).
				LinkedList<EquivalenceClass<CmpVertex,LearnerGraphCachedData>> verticesToMerge = new LinkedList<>();
				int genScore = learntGraph.pairscores.computePairCompatibilityScore_general(null,
						constructPairsToMergeBasedOnSetsToMerge(learntGraph.transitionMatrix.keySet(),firstMerge.verticesToMergeBasedOnInitialPTA), verticesToMerge, false);
				assert genScore >= 0;
				learntGraph = MergeStates.mergeCollectionOfVertices(learntGraph, null, verticesToMerge, null, false);
			}

			if (par.markovParameters.useCentreVertex)
			{// select the initial state
				CmpVertex newInit = LearningSupportRoutines.findBestMatchForInitialVertexInGraph(learntGraph,pta);// will only return null if the learner failed (and returned an single-state reject graph)
				if (newInit != null)
					learntGraph.setInit(newInit);
			}

			long runTime = LearningSupportRoutines.getThreadTime()-startTime;
			LearnerGraph actualAutomaton = LearningSupportRoutines.removeRejects(learntGraph);
			saveGraph(nameOUTCOME,actualAutomaton);

//			Visualiser.updateFrame(referenceGraph,learntGraph);
//			Visualiser.waitForKey();

			dataSample.actualLearner = WaveBlueFringe.estimateDifference(actualAutomaton,markovModel,checker,referenceGraph,learnerInitConfiguration.testSet);
			if (redReducer != null)
			{
				dataSample.actualLearner.invalidMergersFarFromRoot = redReducer.getInvalidMergersFarFromRoot();dataSample.actualLearner.missedMergersFarFromRoot = redReducer.getMissedMergersFarFromRoot();
				dataSample.actualLearner.invalidMergersNearRoot = redReducer.getInvalidMergersNearRoot();dataSample.actualLearner.missedMergersNearRoot = redReducer.getMissedMergersNearRoot();
				dataSample.actualLearner.validMergers = redReducer.getValidMergers();
			}
			dataSample.actualLearner.whetherLearningSuccessfulOrAborted = actualAutomaton.getLearningAbortedReason();
			dataSample.actualLearner.executionTime = runTime;

			if (markovLearner instanceof LearnerRelyingOnOracle)
				dataSample.actualLearner.mergeStatistics = ((LearnerRelyingOnOracle)markovLearner).getStatistics();
			dataSample.inconsistencyReference = MarkovClassifier.computeInconsistency(referenceGraph, null, markovModel, checker,false);
			dataSample.referenceLearner = zeroScore;
			dataSample.centreCorrect = firstMerge.correctCentre;
			dataSample.centrePathNumber = firstMerge.centrePathNumber;
			dataSample.fractionOfStatesIdentifiedBySingletons=Math.round(100*MarkovClassifier.calculateFractionOfStatesIdentifiedBySingletons(referenceGraph));
			dataSample.stateNumber = referenceGraph.getStateNumber();
			LearnerGraph trimmedGraph = LearningSupportRoutines.trimUncoveredTransitions(pta,referenceGraph);


//			LearnerGraphND grA=buildLearnerGraphND(graphA, "labellingDemo_A_"+counter,config,null),
//					grB=buildLearnerGraphND(graphB, "labellingDemo_B_"+counter,config,null);

//			if ((dataSample.actualLearner.differenceStructural.getValue() > 0.93 && dataSample.actualLearner.differenceBCR.getValue() < 0.74) &&
//			(dataSample.actualLearner.differenceStructural.getValue() < 0.5 && dataSample.actualLearner.differenceBCR.getValue() > 0.95)) &&
//					(par.learnerToUse == SCORING_HV || par.learnerToUse.isMarkov())
//			)
//			{
//				System.out.println(par.learnerToUse+" result: "+dataSample.actualLearner.differenceStructural.getValue()+ " BCR = "+ dataSample.actualLearner.differenceBCR.getValue());
//				DifferenceToReferenceLanguageBCR mat = (DifferenceToReferenceLanguageBCR) dataSample.actualLearner.differenceBCR;
//				System.out.println("confusion matrix: "+mat);
//				DirectedSparseGraph gr = DifferenceVisualiser.ChangesToGraph.computeVisualisationParameters(
//						Synapse.StatechumProcess.constructFSM(referenceGraph), DifferenceVisualiser.ChangesToGraph.computeGD(referenceGraph, actualAutomaton, referenceGraph.config));
//				Visualiser.updateFrame(gr, null);gr.setUserDatum(JUConstants.TITLE,referenceGraph.getName(), UserData.SHARED);
//				Visualiser.updateFrame(actualAutomaton,referenceGraph);
//				Visualiser.waitForKey();
//			}

			dataSample.transitionsSampled = Math.round(100*(double)trimmedGraph.pathroutines.countEdges()/referenceGraph.pathroutines.countEdges());
			statechum.Pair<Double,Double> correctnessOfTransitionPredictionsByMarkov = new MarkovClassifierLG(markovModel, referenceGraph,null).evaluateCorrectnessOfMarkov(true, false);
			dataSample.markovTransitionPrecision = Math.round(100*correctnessOfTransitionPredictionsByMarkov.firstElem);dataSample.markovTransitionRecall = Math.round(100*correctnessOfTransitionPredictionsByMarkov.secondElem);
			statechum.Pair<Double,Double> correctnessOfHolePredictionsByMarkov = new MarkovClassifierLG(markovModel, referenceGraph,null).evaluateCorrectnessOfHolePredictionByMarkov();
			dataSample.markovHolePrecision = Math.round(100*correctnessOfHolePredictionsByMarkov.firstElem);dataSample.markovHoleRecall = Math.round(100*correctnessOfHolePredictionsByMarkov.secondElem);
 			if (markovLearner != null) {
				dataSample.comparisonsPerformed = markovLearner.markovHelper.comparisonsPerformed;
				boolean inconsistencyAlwaysPositive = true;
				double average = 0;
				for(long value:redReducer.getInconsistencyValues()) {
					average += value;
					if (value < 0)
						inconsistencyAlwaysPositive = false;
				}
				dataSample.actualLearner.inconsistencyAlwaysPositive = inconsistencyAlwaysPositive;
				dataSample.actualLearner.inconsistencyAverage = 0;
				dataSample.actualLearner.inconsistencySD = 0;
				if (!redReducer.getInconsistencyValues().isEmpty()) {
					average /= redReducer.getInconsistencyValues().size();
					dataSample.actualLearner.inconsistencyAverage = average;

					double square_diff = 0;
					for (long value : redReducer.getInconsistencyValues())
						square_diff += (value - average) * (value - average);
					dataSample.actualLearner.inconsistencySD = Math.sqrt(square_diff/redReducer.getInconsistencyValues().size());

                }
                {// Evaluate inconsistency of reference.
                    final MarkovModel markovModelFromReference = new MarkovModel(par.markovParameters.chunkLen, true, true, true, false);
                    dataSample.predictionAccuracyForReferenceGraph = markovModelFromReference.computeSelfInconsistencyFromAutomaton(referenceGraph);
                }

				{// Now compute inconsistency of learnt graph using fixed chunklen
					final MarkovModel markovModelFixedChunkLen = new MarkovModel(constChunkLen,true,true,true,false);
					markovModelFixedChunkLen.createMarkovFromPositiveDataAndGenerateInversePredictions(new ArrayList<>(),true);// use the new 'positive' version of fanout inconsistency computation.
					new MarkovClassifierLG(markovModelFixedChunkLen, pta,null).updateMarkov(false);
					final ConsistencyChecker checkerFixed = par.markovParameters.penaliseMissingPaths?
							new MarkovClassifier.DifferentPredictionsInconsistencyNoBlacklistingIncludeMissingPrefixes() :
							new MarkovClassifier.DifferentPredictionsInconsistencyNoBlacklisting();
					dataSample.actualLearner.inconsistencyUsingConstChunklen = MarkovClassifier.computeInconsistency(learntGraph, null, markovModelFixedChunkLen, checkerFixed,false);
				}
                //MarkovClassifier.evaluateSignificanceOfObtainedInconsistency(actualAutomaton,learnerInitConfiguration.getLabelConverter(),markovModel,checker,20);
                dataSample.actualLearner.predictionAccuracy = -1;
                if (dataSample.actualLearner.whetherLearningSuccessfulOrAborted == AbstractLearnerGraph.LearningAbortedReason.LEARNING_OK)
                {
                    final MarkovModel markovModelFromLearnt = new MarkovModel(par.markovParameters.chunkLen,true,true,true,false);
                    dataSample.actualLearner.predictionAccuracy = markovModelFromLearnt.computeSelfInconsistencyFromAutomaton(actualAutomaton);
                }
				dataSample.actualLearner.density = (double)actualAutomaton.pathroutines.countEdges()/(actualAutomaton.getStateNumber() * actualAutomaton.getStateNumber());
			}
			if (par.usePrintf) {
				if (dataSample.actualLearner.differenceBCR.getValue() < 1.0 && dataSample.actualLearner.differenceStructural.getValue() == 1.0)
				{
					System.out.println("Graph with perfect DIFF but wrong initial state: "+SGE_ExperimentRunner.RunSubExperiment.constructFileName(graphFileNameDir,nameOUTCOME,par));
//					CmpVertex newInit = LearningSupportRoutines.findBestMatchForInitialVertexInGraph(actualAutomaton,pta);// this cannot return null since the outcome of learning will have at least one state
//					DifferenceToReferenceDiff.estimationOfDifferenceDiffMeasure(referenceGraph, actualAutomaton, learnerInitConfiguration.config, 1);
//					Visualiser.updateFrame(actualAutomaton, referenceGraph);
//					System.out.println();
				}
				Collection<List<Label>> wset = WMethod.computeWSet_reducedw(referenceGraph);
				int wSeqLen = 0;
				for (List<Label> seq : wset) {
					int len = seq.size();
					if (len > wSeqLen) wSeqLen = len;
				}
				System.out.println("actual: " + actualAutomaton.getStateNumber() +
						" difference actual is " + dataSample.actualLearner.differenceStructural
						+ " inconsistency learnt " + dataSample.actualLearner.inconsistency + " inconsistency reference: " + inconsistencyForTheReferenceGraph
						+ " transitions per state: " + (double) referenceGraph.pathroutines.countEdges() / referenceGraph.getStateNumber() +
						" W seq max len " + wSeqLen +
						" Uniquely identifiable by W " + Math.round(100 * MarkovClassifier.calculateFractionOfIdentifiedStates(referenceGraph, wset)) + " %"
						+ " and by singletons " + Math.round(100 * MarkovClassifier.calculateFractionOfStatesIdentifiedBySingletons(referenceGraph)) + " %"
				);
			}
			outcome.samples.add(dataSample);
			return outcome;
		}

	}

	public static Collection<StatePair> constructPairsToMergeBasedOnSetsToMerge(Set<CmpVertex> validStates, Collection<Set<CmpVertex>> verticesToMergeBasedOnInitialPTA)
	{
		List<StatePair> pairsList = new LinkedList<>();
		for(Set<CmpVertex> groupOfStates:verticesToMergeBasedOnInitialPTA)
		{
            Set<CmpVertex> validStatesInGroup = new TreeSet<>(groupOfStates);
            validStatesInGroup.retainAll(validStates);
			if (validStatesInGroup.size() > 1)
			{
				CmpVertex v0=validStatesInGroup.iterator().next();
				for(CmpVertex v:validStatesInGroup)
				{
					if (v != v0)
						pairsList.add(new StatePair(v0,v));
					v0=v;
				}
			}
		}
		return pairsList;
	}
			
	public static final ScoresForGraph zeroScore;
	static
	{
		zeroScore = new ScoresForGraph();zeroScore.differenceBCR=new DifferenceToReferenceLanguageBCR(0, 0, 0, 0);zeroScore.differenceStructural=new DifferenceToReferenceDiff(0, 0);
	}

	
	/** Uses the supplied classifier to rank pairs. */
	public static class EDSM_MarkovLearner extends ReferenceLearner implements statechum.analysis.learning.rpnicore.PairScoreComputation.RedNodeSelectionProcedure
	{
		@Override
		public CmpVertex selectRedNode(LearnerGraph gr,Collection<CmpVertex> reds, Collection<CmpVertex> tentativeRedNodes) 
		{
			CmpVertex redVertex = tentativeRedNodes.iterator().next();
			if (redReducer != null)
				redReducer.stateSelectedAsRed(gr,redVertex,reds);

			LearningAlgorithms.LearnerAbortedException.throwExceptionIfTooManyReds(coregraph, config.getOverride_maximalNumberOfStates(),redReducer);
			return redVertex;
		}
		
		@SuppressWarnings("unused")
		@Override
		public CmpVertex resolvePotentialDeadEnd(LearnerGraph gr, Collection<CmpVertex> reds, List<PairScore> pairs) 
		{
			return null;												
		}
		
		protected final MarkovHelper markovHelper;
		
		public MarkovHelper getHelper()
		{
			return markovHelper;
		}
		
		public void setMarkov(MarkovModel m) {
			markovHelper.setMarkov(m);
		}

		public void setChecker(ConsistencyChecker c) {
			markovHelper.setChecker(c);
		}

		protected LearnerGraph coregraph;
		
		@Override
		public void initComputation(LearnerGraph graph) 
		{
			coregraph = graph;
			markovHelper.initComputation(graph, MarkovClassifier.computeInverseGraph(coregraph));
		}

		long lastComputedCompatibilityScore;

		@Override // we only need this in order to supply a routine to find surrounding transitions and initComputation
		public long overrideScoreComputation(PairScore p) 
		{
			long score = markovHelper.computeScoreBasedOnInconsistencies(p);
			lastComputedCompatibilityScore = markovHelper.getLastComputedInconsistency();
			return score;
		}

		@Override
		public long getLastComputedCompatibilityScore() {
			return lastComputedCompatibilityScore;
		}

		/** This one returns a set of transitions in all directions. */
		@Override
		public Collection<CmpVertex> getSurroundingStates(CmpVertex currentRed)
		{
			return	markovHelper.getSurroundingStates(currentRed);
		}

		@Override
		public boolean useFirstFoundRed() {
			return true;
		}

		private static LearnerEvaluationConfiguration constructConfiguration(LearnerEvaluationConfiguration evalCnf,Configuration.ScoreMode scoreMode, int threshold)
		{
			Configuration config = evalCnf.config.copy();config.setRejectPositivePairsWithScoresLessThan(threshold);
			if (scoreMode != null)
				evalCnf.config.setLearnerScoreMode(scoreMode);
			LearnerEvaluationConfiguration copy = new LearnerEvaluationConfiguration(config);
			copy.graph = evalCnf.graph;copy.testSet = evalCnf.testSet;
			copy.setLabelConverter(evalCnf.getLabelConverter());
			copy.ifthenSequences = evalCnf.ifthenSequences;copy.labelDetails=evalCnf.labelDetails;
			return copy;
		}

		public EDSM_MarkovLearner(LearnerEvaluationConfiguration evalCnf, final LearnerGraph argInitialPTA, int threshold,
                                  MarkovParameters markovPars,Configuration.ScoreMode scoreMode,
                                  StateMergingStatistics redReducer)
		{
			super(constructConfiguration(evalCnf,scoreMode,threshold), argInitialPTA,null, redReducer);// null means that we expect our ChooseStatePairs to completely replace the one in the parent class.
			markovHelper = new MarkovHelper(markovPars);
		}
		
		@Override 
		public Stack<PairScore> ChooseStatePairs(LearnerGraph graph)
		{
			LearningAlgorithms.LearnerAbortedException.throwExceptionIfTooManyReds(graph, config.getOverride_maximalNumberOfStates(),redReducer);
			checkTimeout();
			return graph.pairscores.chooseStatePairs(this);
		}

		@Override
		public String toString()
		{
			return "EDSM_Markov";
		}
	}	

    public static class LearnerRelyingOnOracle extends EDSM_MarkovLearner {
        final LearnerGraph referenceGraph;
		final List<PairQualityLearner.PairScoreValue> statistics = new  ArrayList<>();

		public List<PairQualityLearner.PairScoreValue> getStatistics() {
			return statistics;
		}

        public LearnerRelyingOnOracle(LearnerEvaluationConfiguration evalCnf, LearnerGraph argInitialPTA, int threshold,
									  MarkovParameters markovPars, ScoreMode scoreMode, StateMergingStatistics redReducer,
									  LearnerGraph ref) {
            super(evalCnf, argInitialPTA, threshold, markovPars, scoreMode, redReducer);
            referenceGraph = ref;
        }

		@Override
		public void initComputation(LearnerGraph graph) {
			super.initComputation(graph);
		}

		/** The purpose of this method is to compute scores. For this very learner, scores are obtained by comparison of pairs against a
		 * reference graph. This is needed to go through a 'perfect' inference process, guided by knowing the correct answer, and
		 * recording scores and inconsistencies in order to evaluate the relation between the two. Using a 'real' learner for the purpose of
		 * collecting such statistics is hard without knowing how to 'offset' inconsistencies against scores
		 * (because it will either merge too much or too little, giving a heavily skewed distribution), but importantly it is vital to be able
		 * to tell whether a merge is correct or not: if we simply merge states that appear plausible, some mergers could be correct and some
		 * will not be. Therefore, we'll find ourselves dealing with cases where we merge two sets of states and some pairs between these sets
		 * are correct mergers and some are not and even figuring out which are which is hard since a short path from the root to any of these
		 * states might not match any path in a reference automaton.
		 *
		 * @param p pair which score is to be returned.
		 * @return the score for this pair.
		 */
        @Override
        public long overrideScoreComputation(PairScore p) {
            List<EquivalenceClass<CmpVertex,LearnerGraphCachedData>> verticesToMerge = new LinkedList<>();//coregraph.getStateNumber()+1);// to ensure arraylist does not reallocate when we fill in the last element
            int genScore = coregraph.pairscores.computePairCompatibilityScore_general(p, null, verticesToMerge, false);
            markovHelper.computeScoreBasedOnInconsistencies(p);
            lastComputedCompatibilityScore = markovHelper.getLastComputedInconsistency();

            Set<CmpVertex> statesOfInterest = new HashSet<>();
            statesOfInterest.add(p.getQ());statesOfInterest.add(p.getR());
            Map<CmpVertex,LinkedList<Label>> stateToPath = PairOfPaths.convertSetOfStatesToPaths(coregraph, statesOfInterest);
            CmpVertex blue = referenceGraph.getVertex(stateToPath.get(p.getQ()));
            assert blue != null;
            CmpVertex red = referenceGraph.getVertex(stateToPath.get(p.getR()));
            assert red != null;

			boolean correctMerge = blue == red;

			statistics.add(new PairQualityLearner.PairScoreValue(correctMerge,genScore,lastComputedCompatibilityScore));
            return correctMerge?1000:-1;
        }

        @Override
        public String toString()
        {
            return "OracleBasedLearner_Statistics";
        }
    }

	static class LearningReport {
		int attemptNumber = 0;
		double bcr = 0, structural = 0;
		String columnText = "NONE";
		long inconsistency = -1;
		boolean alwaysPositive = true;
		String Yvalues = null;
		MarkovLearningParameters.ColumnParseOutcome column;

		/** Will be set to true if any value has been seen, even if learning failed. */
		protected boolean valueObserved = false;

		public boolean valueSeen() {
			return valueObserved;
		}

		public LearningReport() {
		}

		public LearningReport(double bcr, double structural, long inconsistency, boolean alwaysPositive, String columnText, String Yvalues, MarkovLearningParameters.ColumnParseOutcome column) {
			this.bcr = bcr;
			this.structural = structural;
			this.inconsistency = inconsistency;
			this.columnText = columnText;
			this.alwaysPositive = alwaysPositive;
			this.Yvalues = Yvalues;
			this.column = column;
			this.attemptNumber = 0;
		}

		@Override
		public boolean equals(Object o) {
			if (!(o instanceof LearningReport)) return false;
			LearningReport that = (LearningReport) o;
			return Double.compare(bcr, that.bcr) == 0 && Double.compare(structural, that.structural) == 0 && inconsistency == that.inconsistency && alwaysPositive == that.alwaysPositive && Objects.equals(columnText, that.columnText) && Objects.equals(Yvalues, that.Yvalues) && Objects.equals(column, that.column);
		}

		@Override
		public int hashCode() {
			return Objects.hash(bcr, structural, columnText, inconsistency, alwaysPositive, Yvalues, column);
		}

		/** Updates value to the better one using inconsistencies if the outcome of learning is successful. Regardless of the outcome,
		 * updates that a value has been seen (that is, not filtered out) and records a column out of any learning report (even if failed).
		 * @param learntOK whether learning succeeded or not
		 * @param report learning report
		 */
		public void updateIfValueBetterIfSuccessfulAndRecordSeen(boolean learntOK, LearningReport report) {
			++attemptNumber;
			valueObserved = true;
			if (learntOK)
				updateIfValueBetter(report);
			else
				if (column == null)
					column = report.column;
		}
		public void updateIfValueBetter(LearningReport report) {
			++attemptNumber;

			if ((inconsistency < 0 && report.inconsistency >= 0) || inconsistency > report.inconsistency) {
				valueObserved = true;
				bcr = report.bcr;
				structural = report.structural;
				inconsistency = report.inconsistency;
				columnText = report.columnText;
				Yvalues = report.Yvalues;
				column = report.column;
			}
		}

        @Override
        public String toString() {
            return "LearningReport{" +
                    "bcr=" + bcr +
                    ", structural=" + structural +
                    ", inconsistency=" + inconsistency +
                    ", alwaysPositive=" + alwaysPositive +
                    ", descr='" + columnText + '\'' +
                    ", Y='" + Yvalues + '\'' +
                    '}';
        }
    }

	public enum RESULT_SECTION {
		SECTION_MAIN, SECTION_MARKOV, SECTION_CENTRE, SECTION_END;
	};

	public enum RESULT_VALUES {
		E_SUCCESS(SECTION_MAIN, 0),
		E_BCR(SECTION_MAIN, 1),
		E_DIFF(SECTION_MAIN, 2),
		E_ERR_INVALID_NEARROOT(SECTION_MAIN, 3),
		E_ERR_MISSED_NEARROOT(SECTION_MAIN, 4),
		E_ERR_INVALID_FARFROMROOT(SECTION_MAIN, 5),
		E_ERR_MISSED_FARFROMROOT(SECTION_MAIN, 6),
		E_VALIDMERGERS(SECTION_MAIN, 7),
		E_EXTRASTATES(SECTION_MAIN, 8),
		E_INCONSISTENCY_REFERENCE(SECTION_MAIN, 9),
		E_INCONSISTENCY_LEARNT(SECTION_MAIN, 10),
		E_SECTION_MAIN_END(SECTION_MAIN, 11),

		E_INCONSISTENCY_AVERAGE(SECTION_MARKOV, 0),
		E_INCONSISTENCY_SD(SECTION_MARKOV, 1),
		E_INCONSISTENCY_ALWAYSPOSITIVE(SECTION_MARKOV, 2),
		E_FRACTION_SINGLETONS(SECTION_MARKOV, 3),
		E_MARKOV_TRANSITION_PRECISION(SECTION_MARKOV, 4),
		E_MARKOV_TRANSITION_RECALL(SECTION_MARKOV, 5),
		E_MARKOV_HOLE_PRECISION(SECTION_MARKOV, 6),
		E_MARKOV_HOLE_RECALL(SECTION_MARKOV, 7),
		E_MARKOV_PREDICTIONACCURACY_REFERENCE(SECTION_MARKOV, 8),
		E_INCONSISTENCY_CONSTCHUNKLEN(SECTION_MARKOV, 9),
		E_MARKOV_PREDICTIONACCURACY_LEARNT(SECTION_MARKOV, 10),
		E_MARKOV_COMPARISONSPERFORMED(SECTION_MARKOV, 11),
		E_SECTION_MARKOV_END(SECTION_MARKOV, 12),

		E_CENTRE_CORRECT(SECTION_CENTRE, 0),
		E_CENTRE_PATH_NUMBER(SECTION_CENTRE, 1),
		E_SECTION_CENTRE_END(SECTION_MARKOV, 2),

		E_ALPHABET_SIZE(SECTION_END, 0),
		E_DENSITY_REFERENCE(SECTION_END, 1),
		E_DENSITY_LEARNT(SECTION_END, 2),
		E_TRANSITIONS_SAMPLED(SECTION_END, 3),
		E_RUNTIME(SECTION_END, 4);

		public final int value;
		public final RESULT_SECTION section;

		RESULT_VALUES(RESULT_SECTION s, int v)
		{
			value = v;section = s;
		}

		public static int getOffset(RESULT_VALUES v, MarkovLearningParameters.ColumnParseOutcome column) {
			int offset = 0;

			if (v.section == RESULT_SECTION.SECTION_MAIN)
				return offset + v.value;

			offset += E_SECTION_MAIN_END.value;

			if (column.learner.isMarkov()) {
				if (v.section == RESULT_SECTION.SECTION_MARKOV)
					return offset + v.value;

				offset+= E_SECTION_MARKOV_END.value;
			}
			else
				if (v.section == RESULT_SECTION.SECTION_MARKOV)
					throw new IllegalArgumentException("Requested markov value "+v+" but column does not correspond to Markov learner");

			if (column.parameters.useCentreVertex) {
				if (v.section == SECTION_CENTRE)
					return offset + v.value;

				offset+= E_SECTION_CENTRE_END.value;
			}
			else
				if (v.section == SECTION_CENTRE)
					throw new IllegalArgumentException("Requested centre value "+v+" but column does not correspond to a centre-based learner");

			if (v.section == RESULT_SECTION.SECTION_END)
				return offset + v.value;
			else
				throw new IllegalArgumentException("Unknown section "+v.section);
		}
	}

	public interface ExperimentBlockForColumn {
		void processBlock(MarkovLearningParameters.ColumnParseOutcome column,String columnText, String block);
	}

	public interface ColumnSelector {
		boolean check(MarkovLearningParameters.ColumnParseOutcome column);
	}

	public static class ColLearner implements ColumnSelector {
		public final LearningAlgorithms.ScoringToApply scorer;
		public ColLearner(LearningAlgorithms.ScoringToApply s) {
			scorer = s;
		}

		@Override
		public boolean check(MarkovLearningParameters.ColumnParseOutcome column) {
			return column.learner == scorer;
		}

		@Override
		public boolean equals(Object o) {
			if (!(o instanceof ColLearner)) return false;
			ColLearner that = (ColLearner) o;
			return scorer == that.scorer;
		}

		@Override
		public int hashCode() {
			return Objects.hashCode(scorer);
		}
	}

	public static class ColOtherLearner implements ColumnSelector {
		public final LearningAlgorithms.ScoringToApply scorer;
		public ColOtherLearner(LearningAlgorithms.ScoringToApply s) {
			scorer = s;
		}

		@Override
		public boolean check(MarkovLearningParameters.ColumnParseOutcome column) {
			return column.learner != scorer;
		}

		@Override
		public boolean equals(Object o) {
			if (!(o instanceof ColLearner)) return false;
			ColLearner that = (ColLearner) o;
			return scorer == that.scorer;
		}

		@Override
		public int hashCode() {
			return Objects.hashCode(scorer);
		}
	}

	public class ColLearnerAndPreset implements ColumnSelector {
		public final LearningAlgorithms.ScoringToApply scorer;
		public final int preset;
		public ColLearnerAndPreset(LearningAlgorithms.ScoringToApply s, int p) {
			scorer = s;preset = p;
		}

		@Override
		public boolean check(MarkovLearningParameters.ColumnParseOutcome column) {
			return column.learner.equals(scorer) && column.parameters.preset == preset;
		}

		@Override
		public boolean equals(Object o) {
			if (!(o instanceof ColLearnerAndPreset)) return false;
			ColLearnerAndPreset that = (ColLearnerAndPreset) o;
			return preset == that.preset && scorer == that.scorer;
		}

		@Override
		public int hashCode() {
			return Objects.hash(scorer, preset);
		}
	}

	public static class ColLearnerPresetAvemaxDivisorWlen implements ColumnSelector {
		public final LearningAlgorithms.ScoringToApply scorer;
		public final int preset, divisor, wlen;
		public final boolean averageOrMax;
		public final double weightOfInconsistencies;

		public ColLearnerPresetAvemaxDivisorWlen(LearningAlgorithms.ScoringToApply scorer, int preset, boolean averageOrMax, int divisor, int wlen, double weightOfInconsistencies) {
			this.scorer = scorer;
			this.preset = preset;
			this.averageOrMax = averageOrMax;
			this.divisor = divisor;
			this.wlen = wlen;
			this.weightOfInconsistencies = weightOfInconsistencies;
		}

		@Override
		public boolean check(MarkovLearningParameters.ColumnParseOutcome column) {
			return column.learner.equals(scorer) && column.parameters.preset == preset &&
					column.parameters.useAverageOrMax == averageOrMax &&
					column.parameters.divisorForPathCount == divisor && column.parameters.expectedWLen == wlen &&
					column.parameters.weightOfInconsistencies.weight == weightOfInconsistencies;
		}

		@Override
		public boolean equals(Object o) {
			if (!(o instanceof ColLearnerPresetAvemaxDivisorWlen)) return false;
			ColLearnerPresetAvemaxDivisorWlen that = (ColLearnerPresetAvemaxDivisorWlen) o;
			return preset == that.preset && divisor == that.divisor && wlen == that.wlen &&
					averageOrMax == that.averageOrMax && scorer == that.scorer &&
					weightOfInconsistencies == that.weightOfInconsistencies;
		}

		@Override
		public int hashCode() {
			return Objects.hash(scorer, preset, divisor, wlen, averageOrMax,  weightOfInconsistencies);
		}
	}

	public static void getAllValuesFromMapGivenRegexp(Map<String,String> map, ColumnSelector columnSelector, Set<MarkovExperiment.RESULT_VALUES> invalidCellValues, ExperimentBlockForColumn lambda)
	{
		for(Map.Entry<String,String> entry:map.entrySet()) {
			String columnText = entry.getKey();
			MarkovLearningParameters.ColumnParseOutcome column = parseMarkovParametersColumnFromCSV(columnText,invalidCellValues);
			if (columnSelector.check(column))
				lambda.processBlock(column, columnText, entry.getValue());
		}
	}

	public static String obtainStringValueFromCell(String columnValue, RESULT_VALUES cellID, MarkovLearningParameters.ColumnParseOutcome column) {
		int cellNumber = RESULT_VALUES.getOffset(cellID,column);
		String [] elements = columnValue.split(",");
		if (elements.length <= cellNumber || cellNumber < 0)
			throw new IllegalArgumentException("invalid cell number "+cellNumber+", should be 0.."+elements.length);
        if (column.invalidCellValues != null && column.invalidCellValues.contains(cellID))
            throw new IllegalArgumentException("Value in cell "+cellID+" was not computed by this experiment");
		return elements[cellNumber];
	}

	public static double obtainDoubleValueFromCell(String columnValue, RESULT_VALUES cellID, MarkovLearningParameters.ColumnParseOutcome column) {
		return Double.parseDouble(obtainStringValueFromCell(columnValue, cellID, column));
	}

	public static int obtainIntValueFromCell(String columnValue, RESULT_VALUES cellID, MarkovLearningParameters.ColumnParseOutcome column) {
		return Integer.parseInt(obtainStringValueFromCell(columnValue, cellID, column));
	}

	public static long obtainLongValueFromCell(String columnValue, RESULT_VALUES cellID, MarkovLearningParameters.ColumnParseOutcome column) {
		return Long.parseLong(obtainStringValueFromCell(columnValue, cellID, column));
	}

	public static boolean obtainBooleanValueFromCell(String columnValue, RESULT_VALUES cellID, MarkovLearningParameters.ColumnParseOutcome column) {
		return Boolean.parseBoolean(obtainStringValueFromCell(columnValue, cellID, column));
	}
//
//	public static boolean matchRegExpToColumn(String columnText, String regexp) {
//		return columnText.equals(regexp) || columnText.matches(regexp) || columnText.matches(regexp+".*");
//	}

	public static class ColumnAndValue {
		public final String columnText;
		public final MarkovLearningParameters.ColumnParseOutcome column;
		public final String value;

		public ColumnAndValue(String columnText, MarkovLearningParameters.ColumnParseOutcome column, String value) {
			this.columnText = columnText;
			this.column = column;
			this.value = value;
		}
	}

    public static Set<RESULT_VALUES> obtainValidityOfCellValues(String experimentName, DrawGraphs.CSVExperimentResult resultCSV) {
        Set<RESULT_VALUES> invalidCellValues = new TreeSet<>();
        for (Map.Entry<String, Map<String, String>> rowEntry : resultCSV.rowColumnText.entrySet()) {
            getAllValuesFromMapGivenRegexp(rowEntry.getValue(), new ColLearner(LearningAlgorithms.ScoringToApply.SCORING_MARKOV), null, (column, columnText, Y) -> {
                boolean learntOK = obtainStringValueFromCell(Y, E_SUCCESS,column).equals(LEARNING_OK.name);

				// obtainDoubleValueFromCell(Y, E_INCONSISTENCY_CONSTCHUNKLEN,column) < 0.0 ||
                if (!experimentName.equals("prefixlen"))
                    invalidCellValues.add(E_INCONSISTENCY_CONSTCHUNKLEN);// negative value of inconsistency for const chunklen means we chose not to compute it.
                if (learntOK && (obtainDoubleValueFromCell(Y, E_DIFF, column) < 1.0 || obtainDoubleValueFromCell(Y, E_BCR, column) < 1.0)) {
                    // This is the case where we did not learn an exact automaton.
                    // If in this case values of mistakes near or far from root are all zeroes, it means
                    // we chose not to compute those values.
                    if (obtainIntValueFromCell(Y, E_ERR_INVALID_NEARROOT, column) == 0 &&
                            obtainIntValueFromCell(Y, E_ERR_INVALID_FARFROMROOT, column) == 0 &&
                            obtainIntValueFromCell(Y, E_ERR_MISSED_NEARROOT, column) == 0 &&
                            obtainIntValueFromCell(Y, E_ERR_MISSED_FARFROMROOT, column) == 0)
                    {
                        invalidCellValues.add(E_ERR_INVALID_NEARROOT);
                        invalidCellValues.add(E_ERR_INVALID_FARFROMROOT);
                        invalidCellValues.add(E_ERR_MISSED_NEARROOT);
                        invalidCellValues.add(E_ERR_MISSED_FARFROMROOT);
                        invalidCellValues.add(E_VALIDMERGERS);
                    }
                }
            });
        }

        return invalidCellValues;
    }


	public static class DatapointsCollection extends DrawGraphs.CSVExperimentResult {
		protected final String outPathPrefix, copyToPrefix, moveToPrefix, description;
		protected final boolean validateTransitionCover;

		public DatapointsCollection(String outPathPrefix, String copyToPathPrefix, String moveToPathPrefix, String description,boolean validateTransitionCover) {
			super(new File(outPathPrefix + File.separator + description+"-results.csv"), "results.csv");
			this.outPathPrefix = outPathPrefix;
			this.copyToPrefix = copyToPathPrefix;
			this.moveToPrefix = moveToPathPrefix;
			this.description = description;
			this.validateTransitionCover = validateTransitionCover;

			SGE_ExperimentRunner.setDataPointHandler(fileNameForDataPoint -> {
//                SGE_ExperimentRunner.FileNameToUse target = new SGE_ExperimentRunner.FileNameToUse(copyToPathPrefix,fileNameForDataPoint.fileName);
//                System.out.println(FileSystems.getDefault().getPath(fileNameForDataPoint.toFileName())+" - copy -> "+FileSystems.getDefault().getPath(target.toFileName()));
//                new File(target.toFileName()).getParentFile().mkdirs();
//				if (!new File(target.toFileName()).canRead())
//					try {
//						Files.copy(FileSystems.getDefault().getPath(fileNameForDataPoint.toFileName()),FileSystems.getDefault().getPath(target.toFileName()));
//					} catch (IOException e) {
//						throw new RuntimeException("Failed to move "+fileNameForDataPoint.toFileName()+
//								" to "+target.toFileName(),e);
//					}
            });
		}

		public static boolean permitMove = true;

		protected List<SGE_ExperimentRunner.FileNameToUse> whatToMove = new ArrayList<>();

		@Override
		protected void addInternal(PairQualityLearner.ThreadResultID id, String text, SGE_ExperimentRunner.FileNameToUse fileNameForDataPoint) {
			super.addInternal(id, text, fileNameForDataPoint);
			String Y = rowColumnText.get(id.getRowID()).get(id.getColumnID());
			// We do not yet have knowledge which cells may be invalid when results are being populated. The only cell we want is coverage and it is definitely valid.
			MarkovLearningParameters rowValues = parseMarkovParametersRowFromCSV(id.getRowID());
			MarkovLearningParameters.ColumnParseOutcome column = parseMarkovParametersColumnFromCSV(id.getColumnID(),null);
		//	if (obtainIntValueFromCell(Y, E_TRANSITIONS_SAMPLED,column) != 100)
			if (rowValues.states == 20 && rowValues.perStateSquaredDensityMultipliedBy100 == 20 && rowValues.alphabetMultiplier == 2.0 &&
					rowValues.sample == 29 && rowValues.traceQuantity == 4 && rowValues.trainingSample == 1 && obtainIntValueFromCell(Y, E_TRANSITIONS_SAMPLED,column) != 100) {
				whatToMove.add(fileNameForDataPoint);
				System.out.println("File to move: "+fileNameForDataPoint);
			}
		}

		public void moveFiles() {
			if (permitMove && !whatToMove.isEmpty()) {
				ProgressIndicator progressIndicator = new ProgressIndicator("Moving files", whatToMove.size());
				for(SGE_ExperimentRunner.FileNameToUse fileNameForDataPoint : whatToMove) {
					SGE_ExperimentRunner.FileNameToUse target = new SGE_ExperimentRunner.FileNameToUse(moveToPrefix, fileNameForDataPoint.fileName);
//				System.out.println(FileSystems.getDefault().getPath(fileNameForDataPoint.toFileName())+" - move -> "+FileSystems.getDefault().getPath(target.toFileName()));
					new File(target.toFileName()).getParentFile().mkdirs();
					try {
						Files.move(FileSystems.getDefault().getPath(fileNameForDataPoint.toFileName()), FileSystems.getDefault().getPath(target.toFileName()));
					} catch (IOException e) {
						throw new RuntimeException("Failed to move " + fileNameForDataPoint.toFileName() +
								" to " + target.toFileName(), e);
					}
					progressIndicator.next();
				}
			}
		}

	}


	public static void checkFullTransitionCoverageAttained(String experimentName, DrawGraphs.CSVExperimentResult resultCSV, Set<RESULT_VALUES>  validityOfCells) {
		Map<String,String> experimentToWarning = new TreeMap<>();
		for (Map.Entry<String, Map<String, String>> rowEntry : resultCSV.rowColumnText.entrySet()) {
				getAllValuesFromMapGivenRegexp(rowEntry.getValue(), new ColLearner(LearningAlgorithms.ScoringToApply.SCORING_MARKOV), validityOfCells,
						(column, columnText, Y) -> {
							if (obtainIntValueFromCell(Y, E_TRANSITIONS_SAMPLED,column) != 100) {
								String warningMessage = "["+experimentName+"] Experiment " + rowEntry.getKey() + " transition coverage is " + obtainIntValueFromCell(Y, E_TRANSITIONS_SAMPLED, column) + ", it preferrably should be 100.";
								if (experimentToWarning.containsKey(rowEntry.getKey())) {
									if (!experimentToWarning.get(rowEntry.getKey()).equals(warningMessage))
										throw new IllegalArgumentException("["+experimentName+"] Experiment " + rowEntry.getKey() + " has different error message values recorded,\n" + experimentToWarning.get(rowEntry.getKey()) + "\nand\n" + warningMessage);
								}
								else
									experimentToWarning.put(rowEntry.getKey(), warningMessage);
							}
						});
		}

		for(String values:experimentToWarning.values())
			System.out.println(values);
	}

	public static ColumnAndValue getValueFromMapGivenSelector(Map<String,String> map, ColumnSelector regexp, Set<RESULT_VALUES> invalidCellValues)
	{
		for(Map.Entry<String,String> entry:map.entrySet()) {
			MarkovLearningParameters.ColumnParseOutcome column = parseMarkovParametersColumnFromCSV(entry.getKey(),invalidCellValues);
			if (regexp.check(column))
				return new ColumnAndValue(entry.getKey(), column, entry.getValue());
		}
		return null;
	}


	public static void spreadsheetAsDouble(DrawGraphs.AggregateValues agg, DrawGraphs.CSVExperimentResult whereFrom,Set<RESULT_VALUES> invalidCellValues,
										   ColumnSelector columnX, RESULT_VALUES cellWithinX,
										   ColumnSelector columnY, RESULT_VALUES cellWithinY)
	{
		for(Map.Entry<String,Map<String,String>> rowEntry:whereFrom.rowColumnText.entrySet())
		{
			ColumnAndValue X = getValueFromMapGivenSelector(rowEntry.getValue(),columnX,invalidCellValues);
			ColumnAndValue Y = getValueFromMapGivenSelector(rowEntry.getValue(),columnY,invalidCellValues);
			if (X != null && Y != null)
				agg.merge(obtainDoubleValueFromCell(X.value,cellWithinX,X.column), obtainDoubleValueFromCell(Y.value,cellWithinY,Y.column));
		}
	}


	public static void spreadsheetAsDouble(DrawGraphs.RStatisticalAnalysis analysis, DrawGraphs.CSVExperimentResult whereFrom,Set<RESULT_VALUES> invalidCellValues,
										   ColumnSelector columnX, RESULT_VALUES cellWithinX,
										   ColumnSelector columnY, RESULT_VALUES cellWithinY)
	{
		for(Map.Entry<String,Map<String,String>> rowEntry:whereFrom.rowColumnText.entrySet())
		{
			ColumnAndValue X = getValueFromMapGivenSelector(rowEntry.getValue(),columnX,invalidCellValues);
			ColumnAndValue Y = getValueFromMapGivenSelector(rowEntry.getValue(),columnY,invalidCellValues);
			if (X != null && Y != null)
				analysis.add(obtainDoubleValueFromCell(X.value,cellWithinX,X.column), obtainDoubleValueFromCell(Y.value,cellWithinY,Y.column));
		}
	}

	public static void spreadsheetAsString(DrawGraphs.AggregateStringValues agg, DrawGraphs.CSVExperimentResult whereFrom,Set<RESULT_VALUES> invalidCellValues,
										   ColumnSelector columnX, RESULT_VALUES cellWithinX,
										   ColumnSelector columnY, RESULT_VALUES cellWithinY)
	{
		for(Map.Entry<String,Map<String,String>> rowEntry:whereFrom.rowColumnText.entrySet())
		{
			ColumnAndValue X = getValueFromMapGivenSelector(rowEntry.getValue(),columnX,invalidCellValues);
			ColumnAndValue Y = getValueFromMapGivenSelector(rowEntry.getValue(),columnY,invalidCellValues);
			agg.merge(X == null?null:obtainStringValueFromCell(X.value,cellWithinX,X.column),Y == null?null:obtainStringValueFromCell(Y.value,cellWithinY,Y.column));
		}
	}


	/** Constructs a graph from a spreadsheet, using the supplied columns as data for the graph.
	 *
	 * @param plot R graph to update
	 * @param whereFrom spreadsheet to get data from
	 * @param columnX column for the horizontal values.
	 * @param columnY column for the vertical values.
	 * @param colour the colour to use. Calling this method multiple times permits construction of coloured graphs.
	 * @param label label to add with each value.
	 */
	public static void spreadsheetToBagPlot(DrawGraphs.RBagPlot plot, DrawGraphs.CSVExperimentResult whereFrom,Set<RESULT_VALUES> invalidCellValues,
											ColumnSelector columnX, RESULT_VALUES cellWithinX,
											ColumnSelector columnY, RESULT_VALUES cellWithinY,
											String colour, String label)
	{
		for(Map.Entry<String,Map<String,String>> rowEntry:whereFrom.rowColumnText.entrySet())
		{
			ColumnAndValue X = getValueFromMapGivenSelector(rowEntry.getValue(),columnX, invalidCellValues);
			ColumnAndValue Y = getValueFromMapGivenSelector(rowEntry.getValue(),columnY, invalidCellValues);
			if (X != null && Y != null)
				plot.add(obtainDoubleValueFromCell(X.value,cellWithinX,X.column), obtainDoubleValueFromCell(Y.value,cellWithinY,Y.column), colour, label);
		}
	}

	/** Constructs a graph from a spreadsheet, using the supplied columns as data for the graph.
	 *
	 * @param plot R graph to update
	 * @param whereFrom spreadsheet to get data from
	 * @param columnX column for the horizontal values.
	 * @param columnY column for the vertical values.
	 * @param colour the colour to use. Calling this method multiple times permits construction of coloured graphs.
	 * @param label label to add with each value.
	 */
	public static void spreadsheetToBagPlotNoZeroYValues(DrawGraphs.RBagPlot plot,
														 DrawGraphs.CSVExperimentResult whereFrom,Set<RESULT_VALUES> invalidCellValues,
														 ColumnSelector columnX, RESULT_VALUES cellWithinX,
														 ColumnSelector columnY, RESULT_VALUES cellWithinY,
														 String colour, String label)
	{
		for(Map.Entry<String,Map<String,String>> rowEntry:whereFrom.rowColumnText.entrySet())
		{
			ColumnAndValue X = getValueFromMapGivenSelector(rowEntry.getValue(),columnX, invalidCellValues);
			ColumnAndValue Y = getValueFromMapGivenSelector(rowEntry.getValue(),columnY, invalidCellValues);
			if (X != null && Y != null) {
				double value = obtainDoubleValueFromCell(Y.value,cellWithinY,Y.column);
				if (value > 0.)
					plot.add(obtainDoubleValueFromCell(X.value,cellWithinX,X.column), value, colour, label);
			}
		}
	}


	public static class DataSelection {
		final DrawGraphs.CSVExperimentResult whereFrom;
		final int states;
		final int perStateSquaredDensity100;
        final Set<RESULT_VALUES> invalidCellValues;

        /** Creates an instance of data source containing a spreadsheet and selection criteria for automata.
		 * @param whereFrom spreadsheet to get data from
		 * @param states automata with that number of states to select
		 * @param perStateSquaredDensity100 density to select
		 */
		public DataSelection(DrawGraphs.CSVExperimentResult whereFrom, int states, int perStateSquaredDensity100, Set<RESULT_VALUES> invalidCellValues) {
			this.whereFrom = whereFrom;
			this.states = states;
			this.perStateSquaredDensity100 = perStateSquaredDensity100;
            if (invalidCellValues == null)
                throw new IllegalArgumentException("invalidCellValues cannot be null, its value needs to be obtained via obtainValidityOfCellValues(resultCSV)");
            this.invalidCellValues = invalidCellValues;
		}

		public interface ProcessExperimentEntry {
			void processPair(MarkovLearningParameters.ColumnParseOutcome columnX, String X, MarkovLearningParameters.ColumnParseOutcome columnY, String Y);
		}

		/** Goes through all pairs matching regexp for columns X and Y.
		 * The idea is that a spreadsheet with results has a lot of rows (for specific experiments). We are provided with selectors of those
		 * experiments as regexp and we go through experiments, matching selectors (such as Markov v.s. HV). For numerous Markov experiments
		 * using different parameter values we are therefore expected to pick a number of values.
		 *
		 * Everything is different where columnX and columnY are the same: it means we contrast values associated with each of the experiments.
		 *
		 * Where columnX and columnY are different but intended to refer to the same experiment is not supported and will produce a cross-
		 * product across all the matching experiments (aka a mess).
		 */
		public void iterateThroughData(ColumnSelector columnXselector,ColumnSelector columnYselector, ProcessExperimentEntry lambda) {
			for (Map.Entry<String, Map<String, String>> rowEntry : whereFrom.rowColumnText.entrySet()) {
				MarkovLearningParameters rowValues = parseMarkovParametersRowFromCSV(rowEntry.getKey());
				if (rowValues.perStateSquaredDensityMultipliedBy100 == perStateSquaredDensity100 && rowValues.states == states) {
					for(Map.Entry<String,String> entryX:rowEntry.getValue().entrySet()) {
						MarkovLearningParameters.ColumnParseOutcome columnX = parseMarkovParametersColumnFromCSV(entryX.getKey(),invalidCellValues);
						if (obtainStringValueFromCell(entryX.getValue(), RESULT_VALUES.E_SUCCESS,columnX).equals(LEARNING_OK.name) && columnXselector.check(columnX)) {
							String X = entryX.getValue();
							if (!columnXselector.equals(columnYselector)) {
								for (Map.Entry<String, String> entryY : rowEntry.getValue().entrySet()) {
									MarkovLearningParameters.ColumnParseOutcome columnY = parseMarkovParametersColumnFromCSV(entryY.getKey(),invalidCellValues);
									if (obtainStringValueFromCell(entryY.getValue(), RESULT_VALUES.E_SUCCESS,columnY).equals(LEARNING_OK.name) && columnYselector.check(columnY)) {
										String Y = entryY.getValue();
										if (X != null && Y != null)
											lambda.processPair(columnX,X,columnY,Y);
									}
								}
							} else
								// This is the special case where two values of the same experiment result are compared,
								// as opposed to two different experiments (columns) for the same set of traces and reference graph.
								lambda.processPair(columnX,X, columnX,X);
						}
					}
				}
			}
		}
	}


	/** Constructs a graph from a spreadsheet, using the supplied columns as data for the graph.
	 *
	 * @param plot R graph to update
	 * @param columnXselector column for the horizontal values.
	 * @param columnYselector column for the vertical values.
	 * @param colour the colour to use. Calling this method multiple times permits construction of coloured graphs.
	 * @param label label to add with each value.
	 */
	public static void spreadsheetToBagPlot(DrawGraphs.RBagPlot plot, DataSelection source,
											ColumnSelector columnXselector, RESULT_VALUES cellWithinX,
											ColumnSelector columnYselector, RESULT_VALUES cellWithinY,
											String colour, String label)
	{
		source.iterateThroughData(columnXselector,columnYselector,(columnX, X, columnY, Y) ->
				plot.add(obtainDoubleValueFromCell(X, cellWithinX, columnX), obtainDoubleValueFromCell(Y, cellWithinY, columnY), colour, label)
		);
	}

	/** Constructs a graph from a spreadsheet, using the supplied columns as data for the graph.
	 *
	 * @param plot R graph to update
	 * @param source data to process
	 * @param columnXselector column for the horizontal values.
	 * @param columnYselector column for the vertical values.
	 * @param colour the colour to use. Calling this method multiple times permits construction of coloured graphs.
	 * @param label label to add with each value.
	 */
	public static void spreadsheetToBagPlotNoZeroYValues(DrawGraphs.RBagPlot plot, DataSelection source,
														 ColumnSelector columnXselector, RESULT_VALUES cellWithinX,
														 ColumnSelector columnYselector, RESULT_VALUES cellWithinY,
														 String colour, String label)
	{
		source.iterateThroughData(columnXselector,columnYselector,(columnX, X, columnY, Y) -> {
			double value = obtainDoubleValueFromCell(Y, cellWithinY, columnY);
			if (value > 0.)
				plot.add(obtainDoubleValueFromCell(X, cellWithinX, columnX), value, colour, label);
		});
	}

	public static void spreadsheetAsDouble(DrawGraphs.RStatisticalAnalysis analysis, DataSelection source,
										   ColumnSelector columnXselector, RESULT_VALUES cellWithinX,
										   ColumnSelector columnYselector, RESULT_VALUES cellWithinY)
	{
		source.iterateThroughData(columnXselector,columnYselector,(columnX, X, columnY, Y) ->
				analysis.add(obtainDoubleValueFromCell(X,cellWithinX, columnX), obtainDoubleValueFromCell(Y,cellWithinY, columnY))
		);
	}

	public static void spreadsheetAsString(DrawGraphs.AggregateStringValues agg, DataSelection source,
										   ColumnSelector columnXselector, RESULT_VALUES cellWithinX,
										   ColumnSelector columnYselector, RESULT_VALUES cellWithinY)
	{
		source.iterateThroughData(columnXselector,columnYselector,(columnX, X, columnY, Y) ->
				agg.merge(X == null?null:obtainStringValueFromCell(X,cellWithinX,columnX),Y == null?null:obtainStringValueFromCell(Y,cellWithinY, columnY))
		);
	}


	public static SGE_ExperimentRunner.processSubExperimentResult<MarkovLearningParameters, ExperimentResult<MarkovLearningParameters>>
		constructResultsCollector(DrawGraphs.CSVExperimentResult resultCSV) {
		return new SGE_ExperimentRunner.processSubExperimentResult<MarkovLearningParameters, ExperimentResult<MarkovLearningParameters>>() {

			@Override
			public void processSubResult(ExperimentResult<MarkovLearningParameters> result, SGE_ExperimentRunner.RunSubExperiment<MarkovLearningParameters, ExperimentResult<MarkovLearningParameters>> experimentrunner) throws
					IOException {// in these experiments, samples are singleton sequences because we run each of them in a separate process, in order to increase the efficiency with which all tasks are split between CPUs in an iceberg grid.
//				if (result.samples.isEmpty())
//					return;
				PairQualityLearner.SampleData sm = result.samples.get(0);
				PairQualityLearner.ScoresForGraph data = sm.actualLearner;

				StringBuffer csvLine = new StringBuffer();
				csvLine.append(data.whetherLearningSuccessfulOrAborted);
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.differenceBCR.getValue());// 1
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.differenceStructural.getValue());// 2
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.invalidMergersNearRoot);// 3
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.missedMergersNearRoot); // 4
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.invalidMergersFarFromRoot);// 5
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.missedMergersFarFromRoot); // 6
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.validMergers); // 7
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.nrOfstates.getValue());// 8
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.inconsistencyReference);// 9
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.inconsistency);// 10

				if (result.parameters.learnerToUse.isMarkov()) {
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.inconsistencyAverage);// 11
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.inconsistencySD);// 12
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.inconsistencyAlwaysPositive);// 13
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.fractionOfStatesIdentifiedBySingletons);// 14
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.markovTransitionPrecision);// 15
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.markovTransitionRecall);// 16
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.markovHolePrecision);// 17
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.markovHoleRecall);// 18
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.predictionAccuracyForReferenceGraph);// 19
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.inconsistencyUsingConstChunklen);// 20
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(data.predictionAccuracy);// 21
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.comparisonsPerformed);// 22
				}

				if (result.parameters.markovParameters.useCentreVertex) {
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.centreCorrect);
					DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.centrePathNumber);
				}
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.referenceGraph.pathroutines.computeAlphabet().size());// 23
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append( (double)sm.referenceGraph.pathroutines.countEdges()/(sm.referenceGraph.getStateNumber() * sm.referenceGraph.getStateNumber()));// 24
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append( data.density );// 25
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(sm.transitionsSampled);
				DrawGraphs.CSVExperimentResult.addSeparator(csvLine);csvLine.append(Math.round(data.executionTime / 1000000000.));// execution time is in nanoseconds, we only need seconds.

				experimentrunner.RecordCSV(resultCSV, result.parameters, csvLine.toString());
			}

			@Override
			public DrawGraphs.SGEExperimentResult[] getGraphs() {

				return new DrawGraphs.SGEExperimentResult[]{resultCSV};
			}

		};
	}

	public static class LearningExperimentGroupParameters {
		DrawGraphs gr = new DrawGraphs();

		final int fsmSamplesPerStateNumber = 40;
		final int trainingSamplesPerFSM = 2;
		final double traceLengthMultiplierMax = 16;

		final int[] statesToUse = new int[]{20,40};

		public static final int datasetSize = 256;

		public static List<Integer> getTraceLenMultValues() {
			List<Integer> traceLenMultValues = new LinkedList<>();
			for (int i = 4; i <= MarkovExperiment.LearningExperimentGroupParameters.datasetSize; i <<= 1)
				traceLenMultValues.add(i);

			return traceLenMultValues;
		}

		public static final int baseNumberOfTracesMult = 8;

		Pair<Integer,Integer> getTracesLengthmultBaseline(int states) {
			return new Pair(baseNumberOfTracesMult * getScalingFactor(states), 2*baseNumberOfTracesMult * getScalingFactor(states));//datasetSize/baseNumberOfTracesMult );
		}
//		Pair<Integer,Integer> getTracesLengthmultSingleTrace(int states) {
//			return new Pair(1, datasetSize * getScalingFactor(states) );
//		}

		/** Scales the number of traces to account for larger automata
		 *
		 * @param states number of states
		 * @return scaling factor to increase the number of traces or length of traces
		 */
		public int getScalingFactor(int states) {
			return  states / 10;
		}

		RunSubExperiment<MarkovLearningParameters,ExperimentResult<MarkovLearningParameters>> experimentRunner;

		LearnerEvaluationConfiguration eval;

		/** Directory where output (data points) will be stored. */
		String outPathPrefix;
		/** Directory where a copy of the data points used in experiments will be copied on request.
		 * The idea is to only keep the data points used and avoid 'stale' ones that could have
		 * been computed by a different version of the codebase.
		 */
		String copyToPrefix;
		/** Data points that are deemed worth recomputing are moved to the directory specified here. */
		String moveToPrefix;

		statechum.analysis.learning.experiments.SGE_ExperimentRunner.PhaseEnum phase;
	}

    public static int [] densityFromStateNumberPrefixLen(int stateNumber) {
        if (stateNumber < 40)
            return new int[]{0,20, 30};

        return new int[]{0};
    }

	public static int [] densityFromStateNumber(int stateNumber) {
		if (stateNumber < 40)
			return new int[]{0,20};

		return new int[]{0};
	}

	public static class PreGeneratePTA {
		protected final SGE_ExperimentRunner.PhaseEnum phase;
		protected final RunSubExperiment<MarkovLearningParameters,ExperimentResult<MarkovLearningParameters>> experimentRunner;

		public PreGeneratePTA(SGE_ExperimentRunner.PhaseEnum phase, RunSubExperiment<MarkovLearningParameters,ExperimentResult<MarkovLearningParameters>> experimentRunner) {
			this.phase = phase;this.experimentRunner = experimentRunner;
		}

		protected Map<SGE_ExperimentRunner.FileNameToUse,MarkovExperiment.MarkovLearnerRunner> ptaToExperiment = new HashMap<>();
		protected Map<SGE_ExperimentRunner.FileNameToUse,MarkovExperiment.MarkovLearnerRunner> automatonToExperiment = new HashMap<>();

		protected List<MarkovExperiment.MarkovLearnerRunner> allExperiments = new ArrayList<>();

		Set<String> automataNames = new HashSet<>();

		public void submitTask(MarkovExperiment.MarkovLearnerRunner experiment) {
			allExperiments.add(experiment);
//			if (!automataNames.contains(experiment.getFilenameForAutomaton().toFileName())) {
//				automataNames.add(experiment.getFilenameForAutomaton().toFileName());
//				experiment.generateReferenceFSM();
//				experiment.reportWSetSize();
//			}

			if (!new File(experiment.getFilenameForAutomaton().toFileName()).canRead())
				automatonToExperiment.computeIfAbsent(experiment.getFilenameForAutomaton(), p -> experiment);
			if (!new File(experiment.getFilenameForPTA().toFileName()).canRead())
				ptaToExperiment.computeIfAbsent(experiment.getFilenameForPTA(), p -> experiment);
		}

		public void generatePTAAndSubmitTasks() {
			if (phase == COUNT_TASKS_PARALLELPTA || phase == SGE_ExperimentRunner.PhaseEnum.COUNT_TASKS_PTA)
			{// pre-generate PTA, in parallel if needed

				// We are in the counting tasks phase, create a pool of threads and run a thread. The idea is to only one since thread on an HPC
				// but we can run as many as we like locally provided COUNT_TASKS_PARALLEL is active.
				ExecutorService executorService = Executors.newFixedThreadPool(phase == SGE_ExperimentRunner.PhaseEnum.COUNT_TASKS ? 1 : ExperimentRunner.getCpuNumber());// only create one thread if running on Iceberg on in uni-processor mode.
				ExecutorCompletionService runner = new ExecutorCompletionService<>(executorService);
				for (final MarkovExperiment.MarkovLearnerRunner ptaGenerator : automatonToExperiment.values())
					runner.submit(() -> {
						ptaGenerator.saveAndCheckGeneratedAutomaton();
						return null;
					});

				drainAllQueuedTasks(runner,automatonToExperiment.values());

				for (final MarkovExperiment.MarkovLearnerRunner ptaGenerator : ptaToExperiment.values())
					runner.submit(() -> {
						ptaGenerator.generateAndSavePTA(20 * 1000000000L);// if takes more than 20 seconds, generate PTA
						return null;
					});

				drainAllQueuedTasks(runner,ptaToExperiment.values());
				executorService.shutdownNow();
			}

			// now submit all the tasks to the runner
			for(MarkovExperiment.MarkovLearnerRunner task: allExperiments)
				experimentRunner.submitTask(task);
		}

		private void drainAllQueuedTasks(ExecutorCompletionService runner,Collection<MarkovExperiment.MarkovLearnerRunner> tasks) {
			for (final MarkovLearnerRunner generator : tasks) {
				try {
					runner.take().get();// this will throw an exception if any of the tasks failed.
				} catch (InterruptedException e) {
					throw new RuntimeException(e);
				} catch (ExecutionException e) {
					throw new RuntimeException(e);
				}
			}
		}
	}



	public static void main(String []args)
	{
		String outDir = GlobalConfiguration.getConfiguration().getProperty(G_PROPERTIES.PATH_EXPERIMENTRESULTS)+File.separator+directoryNamePrefix;//new Date().toString().replace(':', '-').replace('/', '-').replace(' ', '_');
		UASExperiment.mkDir(outDir);

		LearningExperimentGroupParameters learningGroup = new LearningExperimentGroupParameters();

		learningGroup.outPathPrefix = outDir;
		learningGroup.copyToPrefix = GlobalConfiguration.getConfiguration().getProperty(G_PROPERTIES.PATH_EXPERIMENTRESULTS)+File.separator+"copy_of_markov";
		learningGroup.moveToPrefix = GlobalConfiguration.getConfiguration().getProperty(G_PROPERTIES.PATH_EXPERIMENTRESULTS)+File.separator+"possibly_recompute_markov";

		learningGroup.eval = UASExperiment.constructLearnerInitConfiguration();
		learningGroup.eval.config.setTransitionMatrixImplType(STATETREE.STATETREE_LINKEDHASH);// small automata hence no need for array STATETREE.STATETREE_ARRAY);
		//STATETREE_ARRAY);
		learningGroup.eval.config.setLearnerScoreMode(ScoreMode.GENERAL_NOFULLMERGE);
		learningGroup.eval.config.setTimeOut(3600000L*6L);// timeout for tasks, in milliseconds, equivalent to 6hrs runtime.
		learningGroup.eval.config.setOverride_usePTAMerging(false);

		SGE_ExperimentRunner.configureCPUFreqNormalisation();

		learningGroup.experimentRunner = new RunSubExperiment<>(ExperimentRunner.getCpuNumber(),
				new SGE_ExperimentRunner.FileNameToUse(learningGroup.outPathPrefix,directoryExperimentResult), args);
		learningGroup.phase = learningGroup.experimentRunner.getPhase();

		//final double alphabetMultiplier=2;

		DrawGraphs.setDefaultCol("skyblue");

		try
		{
			E_MarkovCaseStudies.runExperiment(learningGroup);
			E_MarkovFanTempMonitor676.runExperiment(learningGroup);
			E_MarkovBaselineLearn.runExperiment(learningGroup);
			E_MarkovBaselineMergeStatistics.runExperiment(learningGroup);
			E_MarkovScoreVsInconsistency.runExperiment(learningGroup);
			E_MarkovAlphabet.runExperiment(learningGroup);
			E_MarkovTraceLenMult.runExperiment(learningGroup);
			E_MarkovTraceConstSize.runExperiment(learningGroup);
			E_MarkovPrefixLen.runExperiment(learningGroup);
			E_MarkovTraceNum.runExperiment(learningGroup);
			E_MarkovCentre.runExperiment(learningGroup);
			E_MarkovLearnWithCentre.runExperiment(learningGroup);
		}
		catch(Exception ex)
		{
			ex.printStackTrace();
		}
		finally
		{
			learningGroup.experimentRunner.successfulTermination();
			DrawGraphs.end();// this is necessary to ensure termination of the JVM runtime at the end of experiments.
		}
	}
}
