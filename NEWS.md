---
output: md_document
---

# dr4pl 2.0.0

* dr4pl's internals have changed to help improve clarity and consistency of the code. with this change, the API associated with the `dr4pl` call and its arguments have changed slightly.
* The dr4pl object has replaced 'parameters' with a new S3 object `dr4pl_param`. This class's main objective is to track of when the object is re-parameterized internally. There is now a constructor function `dr4pl_theta` that will allow users to specify if their parameters are in the linear space or the log10 space.
* Many dr4pl internal functions now dispatch on this new `dr4pl_param` class.
* You are no longer required to specify all 4 parameters when passing to arguments `init.parm`, `upperl` and `lowerl`. Specifying a named list/vector in the form on c(theta_2=.5, theta_3 = -1), will suffice.
* More informative error messages have been included if initial parameter estimates are outside the specified constraints.
* `confint.dr4pl` and `vcov.dr4pl`'s parm argument now works as intended.


# dr4pl 1.1.6

dr4pl function now allows 'data' argument when using 'dose' and 'response' arguments. See dr4pl examples.

# dr4pl 1.1.7

print.summary.dr4pl function no long provides t-statistics and p-values but now prints 95% confidence intervals instead. Consolidated Vignettes.

# dr4pl 1.1.8

Following proper semantic versioning.

# dr4pl 1.1.9

Bug fix update.
  dr4pl.data.frame will no longer fail when using tibbles as an input.
  "L-BFGS-B" is now a usable argument to the parameter 'method.optim' as originally intended.

General changes and updates 
  default value of method.robust is now set to "squared" to be more conistent with other values given.
  Added upperl and lowerl arguments to dr4pl call. User can now constrain optimization of theta parameters.
    This may require user to set init.parm as the estimated theta parameters will not always be within
    the fesiable region specified by upperl and lowerl.
