# How to reproduce this repository

1. Clone this repository.
2. Open in RStudio (or open terminal in project folder).
3. In the R console, run:

   renv::restore()

4. Then run the scripts normally.


# For further development maintaining reproductibility 

1. Initialize renv

install.packages("renv")
renv::init()

2. After adding a new package, run:
renv::snapshot()

