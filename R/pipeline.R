## Methods for pipeline class

# return the executed pipeline
setMethod("run",
	signature("pipeline", "list"),
	valueClass = "pipeline",
	function(obj, x, objective, which.opt=NULL, plapply=lapply, propagate=TRUE) {
		# x stores the current set of global parameter values

		if (is.null(which.opt)) {
			which.opt <- function(x) which.max(unlist(x));
		}


		if (length(obj@stages) > 0) {

			# since the dependency graph is a tree,
			# stages with same distance from root (at same level) can be completed in parallel

			# build list of vectors of parent nodes/indices (one vector for each node)
			parents <- split(obj@srcNodes, obj@destNodes);
			parents <- parents[order(as.numeric(names(parents)))];

			for (idxAtLevel in obj@levels) {

				# execute all stages at same level in parallel
				# no side-effects permitted
				stages <- plapply(idxAtLevel,
					function(i) {
						# i is the index of the current stage
						stage <- obj@stages[[i]];

						input <- stage@input;

						# add parents' output variables to input (no overwriting)
						for (p in parents[[i]]) {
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

				# propagate outputs to global variables
				# s.t. each stage does not have to receive all its inputs from its parent
				if (propagate) {
					for (y in lapply(stages, function(s) s@output)) {
						x <- .addParams(x, y);
					}
				}

			}

			obj@output <- .getFinalOutputs(obj);

			# determine the path that led to the optimal output
			if (!missing(objective)) {

				# number of nodes at each level
				nNodesAtLevel <- unlist(lapply(obj@levels, function(idx) length(idx)));
				# total number of ancesters at final level
				nAncestors <- sum(nNodesAtLevel[1:(length(nNodesAtLevel)-1)]);

				# from the outputs of the final level, select the optimal
				optIdxWithin <- which.opt(lapply(obj@output, function(o) o[[objective]]));
				# convert within-level index to global index
				optIdx <- optIdxWithin + nAncestors;

				# trace path backward from final node
				optStages <- list();
				p <- optIdx;
				# traverse backward until the root
				while (p > 0) {
					optStages <- c(p, optStages);
					p <- obj@srcNodes[match(p, obj@destNodes)];
				}
				optIdxAll <- unlist(optStages);
				names(optStages) <- unlist(lapply(obj@stages, function(s) s@call))[optIdxAll];
				obj@optStages <- optStages;

				# colour selected stages
				V(obj@graph)$color = ifelse(1:length(obj@stages) %in% optIdxAll, 2, 1);
			}
		}

		obj
	}
);


# append a stage to a pipeline
# new pipeline has no output
# TODO add paramter validation (difficult without requiring user to specify names of output variable and perhaps times) in the construction of stages...
setMethod("+",
	signature("pipeline", "stage"),
	valueClass = "pipeline",
	function(e1, e2) {

		g <- e1@graph;

		# add new stage as a vertex (or vertices) to the graph
		if (length(e1@levels) == 0) {
			# no preceding level: just add one vertex
			g <- g + vertex(e2@call);
			stages <- e2;
			prevLevelIdx <- 0L;
			newIdx <- length(V(g));
		} else {
			# duplicate vertex for new stage for each stage in the preceding level
			prevLevelIdx <- e1@levels[[length(e1@levels)]];
			startIdx <- length(V(g)) + 1;
			g <- g + vertex(rep(e2@call, length(prevLevelIdx)));
			newIdx <- startIdx:length(V(g));
			# replicate new stage once for each stage in previous level
			stages <- lapply(prevLevelIdx, function(i) e2);
			# add edge from each stage in previous tree level to to new stage
			g <- .addEdges(g, prevLevelIdx, newIdx);
		}

		new("pipeline",
			stages = c(e1@stages, stages),
			levels = c(e1@levels, list(newIdx)),
			srcNodes = c(e1@srcNodes, prevLevelIdx),
			destNodes = c(e1@destNodes, newIdx),
			graph = g
		)
	}
);

# TODO add parameter validation... (only meaningful if 'propagate' is disabled in 'run')
setMethod("+",
	signature("pipeline", "stageset"),
	valueClass = "pipeline",
	function(e1, e2) {
		if (length(e2@set) == 0) return(e1);

		# In order to maintain tree structure, added stages need to be duplicated!
		# duplicated stages are needed to store input and ouputs

		g <- e1@graph;
		startIdx <- length(V(g)) + 1;
		calls <- unlist(lapply(e2@set, function(s) s@call));

		# add new stages as vertices to the graph
		if (length(e1@levels) == 0) {
			# no preceding level: just add the vertices once
			g <- g + vertex(calls);
			# assume index is assigned in order
			newIdx <- startIdx:length(V(g));
			srcNodes <- rep(0L, length(newIdx));
			stages <- e2@set;
		} else {
			# duplicate vertices of new stages for each stage in the preceding level
			prevLevelIdx <- e1@levels[[length(e1@levels)]];
			# replicate new stages in tandem
			g <- g + vertex(rep(calls, times=length(prevLevelIdx)));
			newIdx <- startIdx:length(V(g));
			# replicate new stage once for each stage in previous level
			stages <- unlist(lapply(prevLevelIdx, function(i) e2@set), recursive=FALSE);
			# add edge from each stage in previous tree level to to each new stage
			# in the connectivity pair table, last index varies fastest
			srcNodes <- rep(prevLevelIdx, each=length(calls));
			g <- .addEdges(g, srcNodes, newIdx);
		}

		new("pipeline",
			stages = c(e1@stages, stages),
			levels = c(e1@levels, list(newIdx)),
			srcNodes = c(e1@srcNodes, srcNodes),
			destNodes = c(e1@destNodes, newIdx),
			graph = g
		)
	}
);

# FIXME
# join two pipelines
# new pipeline has no output
setMethod("+",
	signature("pipeline", e2="pipeline"),
	valueClass = "pipeline",
	function(e1, e2) {
		# FIXME finish implementation
		stop("unimplemented");
		# join stages
		stages <- c(e1@stages, e2@stages);
		# FIXME make this function work even when stages are duplicated, which is the case during parameter branching
		# no stage can be duplicated 
		#stopifnot(!any(duplicated(lapply(stages, function(s) s@call))));
		# join levels and update e2's indexing
		levels <- c(
			e1@levels,
			lapply(e2@levels, function(x) x + length(e1@levels))
		);
		new("pipeline",
			stages = stages,
			levels = levels,
			# FIXME join graph properly: re-label vertices in e2@graph
			# and add edge from last stage in e1 to root of e2
			graph = e1@graph %du% e2@graph
		)
	}
);

setMethod("show",
	"pipeline",
	function(object) {
		if (length(object@stages) > 0) {
			cat("stages:\n");
			cat(paste(unlist(lapply(object@stages, function(s) s@call)), collapse=", "), "\n\n");
			cat("output:\n");
			print(object@output);		
		} else {
			cat(sprintf("%s is empty\n", deparse(substitute(object))));
		}
	}
);

# TODO allow for staggering the vertices within each level (dist.level is currently superfluous)
# rotate:  counter-clockwise rotation angle
# reflect: [x,y] where x < 0 reflects x-axis and y < 0 reflects y-axis
layout.tree <- function(graph, rotate=0, reflect=c(1,1), dist.level=1) {
	walk <- graph.bfs(graph, 1, father=TRUE, dist=TRUE);

	lvls <- sort(unique(walk$dist));
	levelNodes <- lapply(lvls,
		function(lvl) {
			which(walk$dist == lvl)
		}
	);
	# number of nodes within each level
	nLevelNodes <- unlist(lapply(levelNodes, length));

	# number of siblings within same level for each node
	nsiblings <- nLevelNodes[walk$dist+1];
	# number of ancestors for each node
	nancestors <- c(0, cumsum(nLevelNodes))[walk$dist+1];

	# index within level
	# assume vertices are arranged in order within each level
	idxWithin <- unlist(lapply(nLevelNodes, function(n) 1:n));

	# place nodes in a top-to-bottom tree

	# y-coordinate is proportional to tree level
	y <- -walk$dist * dist.level;

	# x-coordinate is proportional to index within level
	x <- idxWithin/nsiblings;
	# center x within each level
	x <- x - ifelse(nsiblings %% 2 == 0,
		(x[nancestors + nsiblings/2] + x[nancestors + nsiblings/2 + 1])/2, x[nancestors + ceiling(nsiblings/2)]);

	# apply rotation, then reflection
	A <- matrix(c(x, y), ncol=2);
	R <- matrix(c(cos(rotate), sin(rotate), -sin(rotate), cos(rotate)), nrow=2);
	R[abs(R) < 1e-16] <- 0;	
	B <- t(R %*% t(A));
	matrix(c(B[,1] * reflect[1], B[,2] * reflect[2]), ncol=2)
}

layout.htree <- function(graph, rotate=pi/2, reflect=c(1, -1), ...) {
	layout.tree(graph, rotate=rotate, reflect=reflect, ...)
}

setMethod("plot",
	"pipeline",
	function(x, y, layout=NULL, ...) {
		if (is.null(layout)) {
			layout <- layout.htree(x@graph, ...);
		}
		plot(x@graph, layout=layout, ...)
	}
);

