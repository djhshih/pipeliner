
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
		input = "list",
		stages = "list"
	)
);

stage <- function(f, input=list(), output=list()) {
	new("stage", f=f, call=deparse(substitute(f)), input=input, output=output)
}

setGeneric("run", function(obj) standardGeneric("run"));

# execute stage with pre-supplied input
setMethod("run",
	"stage",
	valueClass = "stage",
	function(obj) {
		# subset for parameters used by function
		obj@input <- obj@input[intersect(names(obj@input), names(formals(obj@f)))];
		obj@output <- do.call(obj@f, obj@input);
		obj@time <- Sys.time();
		obj
	}
);

# return the executed pipeline
setMethod("run",
	"pipeline",
	valueClass = "pipeline",
	function(obj) {
		if (length(obj@stages) > 0) {
			# initialize data with input to pipeline
			x <- obj@input;
			for (i in 1:length(obj@stages)) {

				# use the currently available data in x
				obj@stages[[i]]@input <- x;
				obj@stages[[i]] <- run(obj@stages[[i]]);
				y <- obj@stages[[i]]@output;

				# add variables and replace existing variables
				vars.old <- setdiff(names(x), names(y));
				x <- c(x[vars.old], y);
			}
		}
		obj
	}
);

# append a stage to a pipeline
setMethod("+",
	signature("pipeline", "stage"),
	valueClass = "pipeline",
	function(e1, e2) {
		new("pipeline", input=e1@input, stages=c(e1@stages, e2))
	}
);


# join two pipelines
# when joining inputs, data from the second pipeline will replace any existing data in the first pipeline
setMethod("+",
	signature("pipeline", e2="pipeline"),
	valueClass = "pipeline",
	function(e1, e2) {
		new("pipeline",
			input=c(e1@input[setdiff(names(e1@input), names(e2@input))], e2@input),
			stages=c(e1@stages, e2@stages)
		)
	}
);

setMethod("print",
	"pipeline",
	function(x, ...) {
		if (length(x@stages) > 0) {
			print(x@stages[[length(x@stages)]]@output);		
		} else {
			cat(sprintf("%s is empty\n", deparse(substitute(x))));
		}
	}
);

add <- function(x, y) {
	list(x = x + y)
}

minus <- function(x, y) {
	list(x = x - y)
}

zero <- function(x) {
	list(x=0)
}

o <- new("pipeline", input=list(x=10, y=2));
p <- o + stage(add);
q <- o + stage(minus);
r <- p + stage(add) + stage(zero);
s <- r + stage(minus);

o <- run(o)
p <- run(p)
q <- run(q)
r <- run(r)
s <- run(s)

