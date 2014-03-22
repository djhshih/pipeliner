library(igraph);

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

setClass("pipeline",
	slots = c(
		stages = "list",
		output = "list"
	)
);

stage <- function(f, input=list(), output=list()) {
	new("stage", f=f, call=deparse(substitute(f)), input=input, output=output)
}

pipeline <- function(stages=list()) {
	new("pipeline", stages=stages)
}

setGeneric("run", function(obj, x) standardGeneric("run"));

# execute stage with pre-supplied input
setMethod("run",
	"stage",
	valueClass = "stage",
	function(obj) {
		# extract parameters stored specifically for this function
		if (obj@call %in% names(obj@input)) {
			extracted <- obj@input[[obj@call]];
			if (is.list(extracted)) {
				# add extracted parameters, replacing any existing values
				obj@input <- c(extracted, obj@input[setdiff(names(obj@input), names(extracted))]);o
			}
		}

		# subset for parameters used by function
		obj@input <- obj@input[intersect(names(obj@input), names(formals(obj@f)))];

		# call function and stamp time
		obj@output <- do.call(obj@f, obj@input);
		obj@time <- Sys.time();
		obj
	}
);

# return the executed pipeline
setMethod("run",
	signature("pipeline", "list"),
	valueClass = "pipeline",
	function(obj, x) {
		if (length(obj@stages) > 0) {
			for (i in 1:length(obj@stages)) {

				# use the currently available data in x
				obj@stages[[i]]@input <- x;
				obj@stages[[i]] <- run(obj@stages[[i]]);
				y <- obj@stages[[i]]@output;

				# add variables and replace existing variables
				vars.old <- setdiff(names(x), names(y));
				x <- c(x[vars.old], y);
			}
			obj@output <- x;
		}
		obj
	}
);

# append a stage to a pipeline
# new pipeline has no output
setMethod("+",
	signature("pipeline", "stage"),
	valueClass = "pipeline",
	function(e1, e2) {
		new("pipeline", stages=c(e1@stages, e2))
	}
);

# join two pipelines
# new pipeline has no output
setMethod("+",
	signature("pipeline", e2="pipeline"),
	valueClass = "pipeline",
	function(e1, e2) {
		new("pipeline", stages=c(e1@stages, e2@stages))
	}
);

setMethod("show",
	"pipeline",
	function(object) {
		if (length(object@stages) > 0) {
			cat("pipeline:\n");
			cat(paste(unlist(lapply(object@stages, function(s) s@call)), collapse=" -> "), "\n");
			cat("output:\n");
			print(object@output);		
		} else {
			cat(sprintf("%s is empty\n", deparse(substitute(object))));
		}
	}
);

increment <- function(x, y) {
	list(x = x + y)
}

decrement <- function(x, y) {
	list(x = x - y)
}

multiply <- function(x, y) {
	list(x = x * y)
}

divide <- function(x, y) {
	list(x = x / y)
}

exponenitate <- function(x, y) {
	list(x = x * y)
}

zero <- function(x) {
	list(x=0)
}

input <- list(x=10, y=2, decrement=list(y=10));
o <- new("pipeline");
p <- o + stage(increment);
q <- o + stage(decrement);
r <- p + stage(multiply) + stage(zero);
s <- p + stage(divide);

o <- run(o, input)
p <- run(p, input)
q <- run(q, input)
r <- run(r, input)
s <- run(s, input)

