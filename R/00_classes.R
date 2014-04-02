## Declaration of classes

require(igraph);

# TODO implement dependency graph as DAG and replace BFS with appropriate search algorithm
# TODO allow saving to file for resuming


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


setClass("optline",
	contains = "pipeline"
);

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

stage <- function(f, input=list(), output=list()) {
	new("stage", f=f, call=deparse(substitute(f)), input=input, output=output)
}


