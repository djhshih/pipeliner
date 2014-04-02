## Methods for optline class

# return the optimized pipeline
# which.opt may only select one stage
# TODO  to allow which.opt select more than one stage, the optline build function needs to replicate each level
#       of added stages for a pre-specified number of times
setMethod("run",
	signature("optline", "list"),
	valueClass = "optline",
	function(obj, x, objective, which.opt=NULL, plapply=lapply, propagate=TRUE) {
		# x stores the current set of global parameter values

		if (is.null(which.opt)) {
			which.opt <- function(x) which.max(unlist(x));
		}

		optStages <- list();

		# number of nodes at each level
		nNodesAtLevel <- unlist(lapply(obj@levels, function(idx) length(idx)));
		# total number of nodes before each level
		cumTotalNodes <- cumsum(c(0, nNodesAtLevel[1:(length(nNodesAtLevel)-1)]));

		if (length(obj@stages) > 0) {

			# first level has no parent
			optIdx <- 0;

			for (levelIdx in 1:length(obj@levels)) {

				idxAtLevel <- obj@levels[[levelIdx]];

				# execute all stages at same level in parallel
				# no side-effects permitted
				stages <- plapply(idxAtLevel,
					function(i) {
						# i is the index of the current stage
						stage <- obj@stages[[i]];

						input <- stage@input;

						# add parents' output variables to input (no overwriting)
						for (p in optIdx) {
							if (p > 0) {
								input <- .addParams(obj@stages[[p]]@output, input);
							}
						}

						# add global variables to input (no overwriting)
						# NB  do this after the parent variables,
						# because the parent variables override the global variables
						stage@input <- .addParams(x, input);

						run(stage)
					}
				);

				# replace old stages
				obj@stages[idxAtLevel] <- stages;

				# choose the optimal stage at the current level to serve as the parent of the next level
				# extract the objective variable and select the optimal
				optIdxWithin <- which.opt(lapply(stages, function(s) s@output[[objective]]));
				# convert from within-level index to global stage index
				# add the number of stages prior to current level
				optIdx <- optIdxWithin + cumTotalNodes[levelIdx];

				# assume only one parent stage is chosen (otherwise, downstream stages will need to be duplicated)
				stopifnot(length(optIdx) == 1);

				# record optimal stage(s)
				optStages <- c(optStages, optIdx);

				# propagate outputs to global variables
				# s.t. each stage does not have to receive all its inputs from its parent
				if (propagate) {
					for (y in lapply(stages, function(s) s@output)) {
						x <- .addParams(x, y);
					}
				}

			}

			obj@output <- .getFinalOutputs(obj)[[optIdxWithin]];
			names(optStages) <- unlist(lapply(obj@stages, function(s) s@call))[unlist(optStages)];
			obj@optStages <- optStages;

			# create edges for paths travelled during optimization
			# assume only one optStage exists for each level

			optIdxAll <- unlist(optStages);
			obj@srcNodes <- unlist(mapply(function(x, n) rep(x, n),
				c(0, optIdxAll[1:(length(optIdxAll)-1)]), nNodesAtLevel));
			obj@destNodes <- 1:length(obj@stages);

			# add edges to graph based on optimized pipeline
			obj@graph <- .addEdges(obj@graph, obj@srcNodes, obj@destNodes);

			# colour selected stages
			V(obj@graph)$color = ifelse(1:length(obj@stages) %in% optIdxAll, 2, 1);
			
		}

		obj
	}
);

# append a stage to an optline
setMethod("+",
	signature("optline", "stage"),
	valueClass = "optline",
	function(e1, e2) {
		new("optline",
			stages = c(e1@stages, e2),
			levels = c(e1@levels, list(length(e1@stages))),
			# add vertex, but add edges later (after optimization)
			graph = e1@graph + vertex(e2@call)
		)
	}
);

# TODO add parameter validation
setMethod("+",
	signature("optline", "stageset"),
	valueClass = "optline",
	function(e1, e2) {
		if (length(e2@set) == 0) return(e1);

		# add new stages as a vertex to the graph
		# edges will be added after optimization
		calls <- unlist(lapply(e2@set, function(s) s@call));
		g <- e1@graph;
		startIdx <- length(V(g)) + 1;
		g <- g + vertex(calls);
		endIdx <- length(V(g));
		# assume index is assigned in order
		idx <- startIdx:endIdx;

		new("optline",
			stages = c(e1@stages, e2@set),
			levels = c(e1@levels, list(idx)),
			graph = g
		)
	}
);

setMethod("show",
	"optline",
	function(object) {
		if (length(object@stages) > 0) {
			cat("optimal stages:\n");
			cat(paste(unlist(lapply(object@stages[unlist(object@optStages)], function(s) s@call)), collapse=", "), "\n\n");
			cat("optimal output:\n");
			print(object@output);		
		} else {
			cat(sprintf("%s is empty\n", deparse(substitute(object))));
		}
	}
);

