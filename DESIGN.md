# Spider Function

## Purpose
The SPIDER algorithm is an automated way of selecting the best combinations of factors  in a data set to predict an outcome variable. This function essentially takes every combination of every variable in a matrix X and scores the error of each model. Then, a percentage of each model is removed by the algorithm and used for the next combination of models.

## AIC And Screening
AIC is a measure of the error of a particular model. Because of that, a lower AIC is preferred for any model type and this metric can be used to assess the accuracy of a model’s predicted outcomes. This will be the determining factor in the hierarchy of which combinations are best and will which ones need to be excluded.

The Screening procedure is simply an exclusion of a certain number of models. A percentage of models is set by the argument q and that is multiplied by the total number of models (with rounding) which tells the algorithm how many models should be retained.

## Growth
It’s important to note that a list of singleton models (models that use single input variables) is generated first and used for model selection of higher dimensions. This means that a particular variable used to create a new dimension’s models (let’s say in dimension 3, for example) does not need necessarily need to exist in the selected models in a lower dimension (dimension 2 in this case). However, they do have to exist in the retained set of singleton models. This selection allows for growth in the number of models that is produced by the combination of new variables with previous models.

## Higher Dimensions
Higher dimensions are result of a the variables used in a lower dimension’s models combined with each singleton model. This means that a part of the new model is a parent model from a previous dimension.

## Duplicate Models
Models with two of the same variables are prevented from being created. After the creation of the a model set, models with the same variables in different permutations ( c(var1, var3) vs c(ar3, var1)) are removed before other parts of model selection. Subsampling is also used if more models are created than what the user specified and that does not use replacement, eliminating potential duplicates.

## Seed Use and Reproducibility
There is random sampling is used in the case that there are more possible models to create than what is allowed to be retained. Particularly, this is used for cases where the user a has specified a cap to the amount of models that can be created. This is necessary to not have model retention be defined by model order. A seed is used so that random sampling is reproducible in this case. With the default seed:123, the default use of this function is reproducible for any users that have the same data set. 

## Stopping Reasons
Here are the reasons the function may end it’s run: All models fail to be fit, All models that can possibly be evaluated have been, and the amount of models created has reached the cap.

## Output Data Structures
`[group]` is a list that contains one matrix of indices for every combination. Each row contains the indices of one model. `[selected_group]` is a list containing vectors with the row indices of retained models after selection. This specifically lines up to the rows of `[group]`. `[id_screening]` is an integer vector showing selected singleton model indices. `[criteria]` is a list containing an numeric vector with the AIC associated with each row in `[group]`. `[thresholds]` is a vector containing the AIC used to exclude other models in model selection. Models with an AIC larger than this are not selected. `[meta]` contains more information about the current run of the spider function. It contains: inputs, family, criterion label, quantile type, seed, completed depth, warnings, and stopping reason.

## Failed Models and Ties
Failed models are dropped but this will not stop the function from continuing. As for ties, they will be retained if they meet the model criteria and modes that are the exact same (in terms of variables) are dropped.

## Other Model Invariants
A few  other things hold true for any use of this function. For every dimension there are that many columns in the object `[group]`, each value in criteria corresponds to one row in `[group]`, and the indices in `[group]` are arranged in increasing order.

## Limitations
The most major limitation of this approach is that scores only work for values where decreasing is better (AIC or BIC). If R^2 were to be used, the function would find the worst models not the best. Also this implementation can cause a loss in sample size if the sample contains values of NA since they are removed in other stages of selection. Another limitation is that predictors that are not part of the selected singleton models can never be considered.


# Diversity Spider Function
This function uses the same elimination process as the previous function with one change: The similarity of each model is assessed and a percentage of similarity called `[in_jaccard]` can be set by the user, allowing them to choose how diverse the model is using Jacccard similarity. Jaccard similarity selection happens before the model selection using AIC or BIC.