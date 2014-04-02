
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

