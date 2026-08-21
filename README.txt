Code and data for Sanderlin et al. (in review). Pipeline of many uses: science co-production of a reproducible bird monitoring pipeline supporting ecosystem-scale adaptive management.

Programs needed to run code:

R

Files needed to run code:

00-read.covariate.files.climate.R
00-read.covariate.files.R
00-covariate.correlation.R
00-covariate.distributions.R
01-data wrangle.spOc.master.R
01-data wrangle.spOc.anthro.R
01-data wrangle.spOc.bird.R
01-data wrangle.spOc.climate.R
01-data wrangle.spOc.fire.R
01-data wrangle.spOc.load.packages.R
01-data wrangle.spOc.location.R
01-data wrangle.spOc.management.R
01-data wrangle.spOc.veg.R
01-data wrangle.spOc.vegtype.R
02-model wrapper.spOc.R
02-model.load.packages.spOc.R
03-assess-convergence.R
03-assess-convergence.spOc_reduced.R
03-model.out.summary.spOc.R
03-model.out.summary.plot.cov.manuscript.R
03-model.out.summary.plot.alpha.manuscript.R
03-model.out.summary.plot.manuscript.R
03-modelsummary.load.packages.R
04-model.out.analysis.R
04-model.out.wrangle.R
04-modeloutanalysis.load.packages.R
01_coniferseedeaters_fungroups.R
02a_computingcluster_fun_richness_chain1.R
02b_computingcluster_fun_rich_summary.R
03_coniferseedeaters_fnrich.R

R code for pipeline. See diagram for visual roadmap of steps (Pipelineofmanyuses.code.map.jpeg).
Complete the following steps in this order:

1) Covariate reduction code. Run code in the following order:

00-read.covariate.files.climate.R
00-read.covariate.files.R
00-covariate.correlation.R
00-covariate.distributions.R

2) Data wrangling and format for analysis code. Run single code script:

01-data wrangle.spOc.master.R

3) Statistical model code. Run single code script:

02-model wrapper.spOc.R

4) Output wrangling and data viz code. Run these scripts in the following order:

03-assess-convergence.R
03-assess-convergence.spOc_reduced.R
03-model.out.summary.spOc.R

5) Output wrangling and analysis code. Run these scripts in the following order:

04-model.out.analysis.R
01_coniferseedeaters_fungroups.R
02a_computingcluster_fun_richness_chain1.R
02b_computingcluster_fun_rich_summary.R
03_coniferseedeaters_fnrich.R


