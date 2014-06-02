## Tests for the piper package

library(parallel);
library(pipeliner);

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

