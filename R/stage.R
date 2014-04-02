## Methods for stage and stageset classes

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

