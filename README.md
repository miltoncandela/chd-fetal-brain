# chd-fetal-brain

Leveraging fetal brain MRI data, extracted age-adjusted volumetric (inner part, cortical plate) and morphological (area, depth, curvature, gyrification index)
features to classify fetal brains into Typically Developed (TD) or Congenital Heart Disease (CHD) groups. Fetal brain were
processed through `Freesurfer` and `python` scripts that called `tensorflow` models for automatic segmentation, features
were extracted through `matlab` scripts, features were processed and models were fitted through `python`'s `scikit-learn`
for machine learning and `R`'s `[GA](https://cran.r-project.org/web/packages/GA/index.html)` for genetic algorithms.

## Results

Pipeline for data processing and generating age-adjusted qMRI features. 
<div align="center"><img src="figs/fig1.png" width="50%"></div>

Pipeline for feature engineering and selection for ML model fitting.
<div align="center"><img src="figs/fig2.png" width="90%"></div>

Recursive random forest for high-dimensionality feature importance.
<div align="center"><img src="figs/fig3.png" width="90%"></div>

Age-adjusted features allows linear separability across TD and CHD classes.
<div align="center"><img src="figs/fig4.png" width="50%"></div>

-----------------

Oral presentation at <em>FNNDSC Research Symposium</em> (Boston, MA, 2024) as
[<em>CHD Fetal Brain Analysis using Combined Quantitative MRI Features and Custom-build Loss Functions</em>](https://miltoncandela.com/pres_2024fnndsc_chd.pdf) [[slides]](https://miltoncandela.com/pres_2024fnndsc_chd_slides.pdf).