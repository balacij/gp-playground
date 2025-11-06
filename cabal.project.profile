jobs: $ncpus
semaphore: True

packages: .
profiling: True
profiling-detail: late-toplevel

package *
    ghc-options: -finfo-table-map -fdistinct-constructor-tables
