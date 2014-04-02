library(igraph);

# TODO implement dependency graph as DAG and replace BFS with appropriate search algorithm
# TODO allow saving to file for resuming
# TODO heritance pattern for pipeline and optline

.addParams <- function(x, y, replace=TRUE) {
	stopifnot(is.list(x) && is.list(y));
	if (length(x) == 0) {
		y
	} else {
		if (replace) {
			# if any params already exist in x, replace them with params from y
			c(x[setdiff(names(x), names(y))], y)
		} else {
			# always use the old param values if a conflict exists
			c(x, y[setdiff(names(y), names(x))])
		}
	}
}

.addEdges <- function(g, srcNodes, destNodes) {
	# ignore all invalid edges
	idx <- srcNodes > 0;
	g + edge(
		unlist(mapply(
			function(src, dest) c(src, dest),
			srcNodes[idx],
			destNodes[idx],
			SIMPLIFY=FALSE
		))
	)
}

.getFinalOutputs <- function(obj) {
	# extract output from stages at the final level
	outputIdx <- obj@levels[[length(obj@levels)]];
	output <- lapply(outputIdx,
		function(i) {
			obj@stages[[i]]@output
		}
	);
	names(output) <- unlist(lapply(outputIdx, function(i) obj@stages[[i]]@call));
	
	output
}

# compute all permutations of given set of levels
# x[[i]][[j]] = jth level of ith variable
.permutations <- function(x, simplify=TRUE) {

	# number of nested for-loops
	n <- length(x);
	
	# counters for traversing the level of each variable
	# starting at 1
	counters <- rep(1, times=n);

	# maximum levels of each variable
	maxes <- unlist(lapply(x, function(xx) length(xx)));

	# permutations
	perm <- list();
	# index for permutations
	perm.i <- 1;

	# propagate increment to outer loop, if upper bounds are exceeded
	while (1) {

		# emit current combination
		perm[[perm.i]] <- mapply( function(j, i) x[[i]][[j]], counters, 1:n, SIMPLIFY=simplify );
		perm.i <- perm.i + 1;

		# start by incrementing the inner-most for-loop counter
		j <- n;
		counters[j] <- counters[j] + 1;

		# propagate the increment to outer loops
		while (counters[j] > maxes[j]) {
			# current for-loop has exceeded bound: increment the outer loop

			# reset counter for current for-loop
			counters[j] <- 1;

			# proceed to outer loop
			j <- j - 1;
			# check exit condition
			# if j < 1, then all the counters have been reset
			if (j < 1) break;
			counters[j] <- counters[j] + 1;

			# now restart loop and check the outer loop
		}
		# check if all counters have been reset: back to starting point
		if (j < 1) break;

	}
	
	perm
}

setClass("stage",
	slots = c(
		f = "function",
		input = "list",
		output = "list",
		call = "character",
		time = "POSIXct"
	),
	prototype = prototype(
		time = Sys.time()
	)
);

setClass("stageset",
	slots = c(
		set = "list"
	),
	validity = function(object) {
		# all elements must be a stage
		all(unlist(lapply(object@set, is, class2="stage")))
	}
);

# declare that igraph is a class s.t. it can be used in pipeline's class definition
setOldClass("igraph");

# pipeline stores the stages as a tree graph (i.e. not a directed cyclic graph)
# each stage only has one parent (dependency), so a breath-first search from the root
# satisfies the dependency requirements of the stages
# stage branching occurs by iterating through a specified set of parameters
setClass("pipeline",
	slots = c(
		stages = "list",        # list of stages (in arbitrary order)
		levels = "list",        # list of index at each level of the tree
		srcNodes = "numeric",   # index of source nodes in graph
		destNodes = "numeric",  # index of destination nodes in graph
		graph = "igraph",       # stage dependency graph of pipeline
		optStages = "list",     # list of index of optmized stages (in order of level)
		output = "list"         # final output from pipline (grouped by final stages)
	),
	prototype = prototype(
		graph = graph.empty()
	)
);

setClass("optline",
	contains = "pipeline"
);

stage <- function(f, input=list(), output=list()) {
	new("stage", f=f, call=deparse(substitute(f)), input=input, output=output)
}

pipeline <- function(stages=list()) {
	if (length(stages) > 0) {
		# add all stages as a chain
		calls <- unlist(lapply(stages, function(s) s@call));
		g <- vertices(calls);
		g <- g + path(1:length(g));
		levels <- as.list(1:length(g));
		new("pipeline", stages=stages, graph=g, levels=levels)
	} else {
		new("pipeline", stages=stages, graph=graph.empty())
	}
}

optline <- function(stages=list()) {
	if (length(stages) > 0) {
		# add all stages as a chain
		calls <- unlist(lapply(stages, function(s) s@call));
		g <- vertices(calls);
		levels <- as.list(1:length(g));
		# edges are added during optimization
		new("optline", stages=stages, graph=g, levels=levels)
	} else {
		new("optline", stages=stages, graph=graph.empty())
	}
}

setGeneric("run", function(obj, x, ...) standardGeneric("run"));

# execute stage with pre-supplied input
setMethod("run",
	"stage",
	valueClass = "stage",
	function(obj) {
		# extract parameters stored specifically for this function
		i <- match(obj@call, names(obj@input));
		if (!is.na(i)) {
			extracted <- obj@input[[i]];
			input <- obj@input[-i];
			if (is.list(extracted)) {
				# add extracted parameters, replacing any existing values
				obj@input <- .addParams(input, extracted);
			}
			# remove extracted parameters
		}

		# pass subset of parameters used by function
		# call function and stamp time
		obj@output <- do.call(obj@f,
			obj@input[intersect(names(obj@input), names(formals(obj@f)))]
		);
		obj@time <- Sys.time();

		obj
	}
);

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


# create branching at a stage by iterating through specified parameter values in list
# argument list should be a named list of possible values list
# given an argument list x, names(x) are the argument names
# for i in 1:length(x), x[[i]] is a list containing possible values for the ith argument
setMethod("*",
	signature("stage", "list"),
	valueClass = "stageset",
	function(e1, e2) {
		argNames <- names(e2);

		# all arguments in list must be a parameter to e1@f
		paramNames <- names(formals(e1@f));
		stopifnot(all(argNames %in% paramNames));

		new("stageset",
			set = lapply(.permutations(e2, simplify=FALSE),
				function(args) {
					names(args) <- argNames;
					new("stage",
						f=e1@f,
						call=sprintf("%s(%s)", e1@call,
							paste(paste(argNames, args, sep="="), collapse=", ")),
						input=.addParams(e1@input, args)
					)
				}
			)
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


# TODO plot as trees, in levels

setMethod("plot",
	"pipeline",
	function(x, y, layout=NULL, ...) {
		if (is.null(layout)) {
			layout <- layout.htree(x@graph, ...);
		}
		plot(x@graph, layout=layout, ...)
	}
);


increment <- function(x, b) {
	list(x = x + b)
}

decrement <- function(x, b) {
	list(x = x - b)
}

multiply <- function(x, b) {
	list(x = x * b)
}

divide <- function(x, b) {
	list(x = x / b)
}

exponenitate <- function(x, b) {
	list(x = x * b)
}

zero <- function(x) {
	list(x=0)
}



library(parallel);


input <- list(x=10, b=2, decrement=list(b=5));
o <- pipeline();

p <- o + stage(increment);
q <- o + stage(decrement);
r <- p + stage(multiply) + stage(zero);
s <- o + stage(multiply) * list(b=1:3) + stage(increment) * list(b=10:15);
u <- o + stage(increment) * list(b=5) + stage(multiply) * list(b=1:3);
v <- o + stage(decrement) + stage(divide) * list(b=2:4);
w <- o + stage(multiply) * list(x=1:3, b=3:7);

pp <- pipeline() + stage(increment) * list(b=10:15) + stage(multiply) * list(b=1:3) + stage(decrement) * list(b=4:8);
pp <- run(pp, list(x=10), objective="x");

po <- optline() + stage(increment) * list(b=10:15) + stage(multiply) * list(b=1:3) + stage(decrement) * list(b=4:8);
po <- run(po, list(x=10), objective="x");


o <- run(o, input);
p <- run(p, input);
q <- run(q, input);
r <- run(r, input);
#s <- run(s, list(x=10));
s <- run(s, list(x=10), plapply=mclapply);
u <- run(u, input);
v <- run(v, input);
w <- run(w, input);

