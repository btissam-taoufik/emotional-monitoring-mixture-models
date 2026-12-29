# Emotional Monitoring with Mixture Models

**Do biosensor signals form natural groups that match a student's emotional state, and which signals actually matter?**
A computational statistics project on Gaussian mixture models in R: PCA, model-based clustering, discriminant analysis with mixtures, and a mixture-of-experts regression.

Authors: Btissam Taoufik and Ahlam Taoufik · Course: Statistica Computazionale, University of Milano-Bicocca, 2025/2026

![Decision regions of four discriminant models](images/emotion-decision-surfaces.webp)

## Data

1,000 readings, 14 variables, from the Kaggle dataset *Emotional Monitoring and Feedback Systems* (simulated data):

- **Physiological:** heart rate, skin conductance, EEG, temperature, pupil diameter, cortisol level
- **Behavioural:** smile intensity, frown intensity, activity level
- **Environmental:** ambient noise, lighting
- **Labels:** emotional state (engaged, partially engaged, disengaged), cognitive state, engagement level

## What we did

1. **Exploration.** A Pearson correlation matrix shows a strong stress block (heart rate, cortisol, frown) opposed to an engagement block (smile, EEG, skin conductance). Noise and lighting correlate with nothing.
2. **PCA.** Two components keep 74.9% of the variance. PC1 is a stress-versus-engagement axis; the environmental variables sit on an orthogonal direction.
3. **Model-based clustering (mclust).** On the five variables with the highest PC1 loadings, BIC and ICL both select a 3-component VVI model. ICL equals BIC, so the entropy of the cluster assignments is about zero. Cross-checked with single, average and complete linkage and k-means.
4. **Separation measures.** Hand-written functions for the symmetrized Kullback-Leibler divergence between clusters and for classification entropy.
5. **Supervised classification (EDDA, Rmixmod).** Using heart rate, skin conductance and smile intensity, 14 covariance structures were compared. BIC prefers `Gaussian_pk_Lk_Bk`; cross-validation prefers the simpler spherical `Gaussian_pk_Lk_I`. The spherical model won 9,998 of 10,000 random train/test splits.
6. **Mixture discriminant analysis (MclustDA).** Each emotional state is itself a mixture of 3 or 4 Gaussian sub-groups.
7. **Mixture of experts (flexmix).** Cortisol regressed on heart rate, activity and EEG, with emotional state as a concomitant variable.

## What I would do differently

In the course report we treated the clustering step too much like a classification exercise: we mapped each cluster number to an emotional-state label and judged the clusters mainly with a confusion matrix and an error rate against the known labels. We lost marks for it, and rightly so.

In a proper clustering analysis the labels stay hidden until the very end:

- the number of groups and the covariance structure are chosen with internal criteria only (BIC, ICL);
- cluster quality is described with unsupervised measures, such as the entropy of the assignments and the KL divergence between components;
- the known labels are used once, at the end, as an external check, with a label-free index such as the Adjusted Rand Index rather than a confusion matrix built by renaming clusters.

The supervised part of the project (EDDA and MDA) is where the labels belong, and that is where the error rate and the train/test validation are the right tools.

## A note on the perfect scores

Every clustering method on the selected signals reached an Adjusted Rand Index of 1. Real biosensor data, with individual variability and measurement noise, would not separate this cleanly. The dataset is simulated, so these results describe the structure of the data rather than a model that would perform the same way in practice.

## Repository structure

```
emotional_monitoring_analysis.R   full analysis script
data/                             dataset (CSV)
images/                           figures used in this README
```

## How to run

Open `emotional_monitoring_analysis.R` in RStudio, set the working directory to the repository folder and run it section by section. Required packages:

```r
install.packages(c("tidyverse","ggcorrplot","ggfortify","mclust","caret","Rmixmod","flexmix"))
```

Note: the robustness check in step 3 of the classification section runs 10,000 iterations and takes a while. Lower `n_iterazioni` for a quick run.
