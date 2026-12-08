# CRAN policy: no more than two threads. data.table would otherwise use half
# of the cores of the machine for tiny tables.
data.table::setDTthreads(2L)
