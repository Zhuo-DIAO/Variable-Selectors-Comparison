Note: The original development and submissions were conducted within a private GitHub Classroom environment. This repository serves as a public portfolio of the final code and methodologies.

**README**

**Authors: Nikita Gupta, Zhuo Diao**

Hastie et al (2020) examined using lasso, best subset, forward selection, and relaxed lasso for variable selection; their results showed that:
(1) best subset performed similarly to forward selection, although forward selection was significantly computationally faster
(2) lasso gives better accuracy than best subset in low SNR (Signal-to-Noise ratio) ranges and worse in higher SNR ranges
(3) relaxed lasso provides overall the top accuracy results. 

In our project, we examined how adaptive lasso, elastic net, and adaptive elastic net compare to the lasso, forward selection, and relaxed lasso examined by Hastie et al. (2020) (we did not include best subset due to its high computation time and similarity to forward selection, as discussed in Hastie et al). Adaptive lasso provides a way to reduce the lasso’s tendency to overshrink important coefficients by assigning smaller penalties to variables that appear important and larger penalties to those that appear unimportant, based on an initial estimate. The elastic net method adds a way to handle highly correlated variables that the other methods do not, which may result in more stable models. We will compare the methods under the settings Hastie et al used, examining the effectiveness based on explainability, predictability, sparsity, or number of correct covariates.

This project contains 

- The report ("report.pdf") and supplementary appendices are available in the main folder above. 
- The folder "sims" contains the code to run the four simulations (low, medium, high-5, high-10) and to create plots. 
- The folder "rds" contains the data from the simulation output, which can be used to create different plots without rerunning the simulations. 
- The "R" folder contains the underlying code to create wrapper functions to run various methods (ex elastic net), as well as to create zoomed in plots. 
- The "fig" folders contain PDFs of various plots, many of which feed into the main report or the supplementary slides. Note that much of this structure pulls from Tibshirani's [best-subset ]([url](https://github.com/ryantibs/best-subset/tree/master)) github.

To recreate this, refer to the "sims" folder and first run the four simulations "sim.lo.nobs" (etc). Then run the supplementary files in the "sims" folder to create additional plots. Make sure to have the "R" folder, as that contains the wrappers to run various methods. Then recreate the report by running the "report.qmd" file in the main folder, which will produce the pdf file.
