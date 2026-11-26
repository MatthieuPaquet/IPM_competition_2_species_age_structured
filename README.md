# coexistence IPM
This folder contains R code of a two-species integrated competition model in Nimble used to simulate data and fit the models to the simulated data

### coexistence_model.R

Simulate data using 4 sets of parameters and fit the data with IPM and 3 sets of priors
Change "parameterset" from 1 to 4 and "PRIOR"" ("EXP","LOGLOW", or "LOGHIGH")
One can also change sample sizes, which we did not do here.

Posterior samples are saved and used by the next script:

### output_coexistence.R
(change "parameterset" and "PRIOR" to get samples from the desired model)

Assess model convergence

Compute invasion criteria

Save summary results to be used by the next script:

### cross_scenarios_coexistence.R

Pool summary results from all parameter sets and prior sets.

Plot and save manuscript figures and tables

## Additional scripts to evaluate model fit regarding the estimation of age specific abundances:

### output_coexistence_Nestimates.R

Extract summary data of year specific abundance estimates

### plots_coverages_Nestimates.R

Plot estimated and true abundances for the first simulated time series of each parameter set, then compute mean coverages of year specific abundances.

### Additional scripts to evaluate the effect of having only count data and the number of years of data have the same structure and the suffix "countonly" or "60years" respectively

Note that files with "countonly" data were also used to simulate and fit 60 years of data by changing nyears=30 to nyears=60.


