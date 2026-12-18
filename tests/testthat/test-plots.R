# test-plots.R - DESC
# mse/tests/testthat/test-plots.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


load('inputs.rda')

# -- TEST plot() {{{ ----

plot(flom)

plot(flom) + geom_worms()
plot(flom) + geom_worms(iter=c(1,10,11,21,50))
plot(flom) + geom_worms(n=8)


plot(flom, flmse)

plot(flmse)
plot(flmse) + geom_worms()
plot(flmse) + geom_worms(n=10)
plot(flmse) + geom_worms(iter=c(1,5,10,20))

plot(flmses)
plot(flmses)
plot(flmses) + geom_worms(alpha=0.5)

plot(flom, flmses)
