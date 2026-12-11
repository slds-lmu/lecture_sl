# C16-Regularization: solutions

<!-- Generated from regularization.yml by quiz.R. Do not edit; edit the YAML source instead. -->

## Question 1: Which statements are true?

### 1.1: false ❌

The best $\lambda$ is the one that minimizes the regularized empirical risk on the training data, so $\lambda$ can simply be optimized together with $\boldsymbol{\theta}$.

**Why:** Since $\lambda J(\boldsymbol{\theta}) \geq 0$, minimizing the training objective over $\lambda$ always yields $\lambda = 0$, i.e., plain ERM. $\lambda$ is a hyperparameter and is usually selected via (cross-)validation.

**Slides:** [05-regularization/01-intro](../../slides-pdf/05-regularization/05-regularization-01-intro.pdf), frame “Regularized Empirical Risk Minimization”: “…is hard to set manually and is usually selected via CV…”

### 1.2: false ❌

The lasso objective is not convex, which is why there is no closed-form solution in general.

**Why:** The lasso risk is a sum of two convex functions and hence convex. There is no closed form in general because the $L1$ penalty is not differentiable at 0, not because of non-convexity.

**Slides:** [05-regularization/03-l1](../../slides-pdf/05-regularization/05-regularization-03-l1.pdf), frame “Lasso Regression”: “…still convex, but in general there is no analytical solution…”

### 1.3: true ✅

Under orthonormal design ($\boldsymbol{X}^T \boldsymbol{X} = \boldsymbol{I}$), ridge divides all OLS coefficients by $1 + \lambda$, whereas lasso soft-thresholds them: small coefficients become exactly 0, larger ones are shrunk towards 0 by a constant amount.

**Why:** With $\boldsymbol{X}^T \boldsymbol{X} = \boldsymbol{I}$, $\hat{\boldsymbol{\theta}}_{\text{ridge}} = \hat{\boldsymbol{\theta}}_{\text{OLS}} / (1 + \lambda)$: proportional shrinkage, no sparsity. Lasso applies soft thresholding $\text{sign}(\hat\theta_j)(|\hat\theta_j| - c)_+$ with a constant $c$ proportional to $\lambda$: exact zeros for $|\hat\theta_j| \leq c$.

**Slides:** [05-regularization/02-l2](../../slides-pdf/05-regularization/05-regularization-02-l2.pdf), frame “Ridge Regression / L2 Penalty”: “…Can still analytically solve this…”; [05-regularization/03-l1](../../slides-pdf/05-regularization/05-regularization-03-l1.pdf), frame “Orthonormal Design”

### 1.4: true ✅

Lasso produces sparse solutions because the contour lines of the empirical risk are likely to first touch the $L1$ constraint region at a corner, where some coefficients are exactly 0.

**Why:** In the constrained formulation $\min \mathcal{R}_{\text{emp}}(\boldsymbol{\theta})$ s.t. $||\boldsymbol{\theta}||_1 \leq t$, the feasible region is a diamond (cross-polytope) whose corners lie on the coordinate axes. The $L2$ ball has no corners, so ridge solutions are dense.

**Slides:** [05-regularization/03-l1](../../slides-pdf/05-regularization/05-regularization-03-l1.pdf), frame “Lasso Regression”: “…enforce sparse solutions…”; [05-regularization/04-l1vsl2](../../slides-pdf/05-regularization/05-regularization-04-l1vsl2.pdf), frame “Lasso vs. ridge Geometry”: “…solution likely touches a vertex of constraint region…”

## Question 2: Which statements are true?

### 2.1: true ✅

If the intercept $\theta_0$ is not penalized, letting $\lambda \to \infty$ in ridge regression yields the constant model.

**Why:** All penalized coefficients are pushed to 0, only the unpenalized intercept remains, so the "infinitely" regularized model is constant (for squared loss: the mean of $y$). This is why $\theta_0$ is typically excluded from $J(\boldsymbol{\theta})$.

**Slides:** [05-regularization/04-l1vsl2](../../slides-pdf/05-regularization/05-regularization-04-l1vsl2.pdf), frame “Regularization and Feature Scaling”: “…regularized model is the constant model…”

### 2.2: true ✅

Unlike OLS, ridge and lasso are not equivariant to rescaling of features (e.g., changing a unit from m to cm), so features are usually standardized before regularizing.

**Why:** In OLS, rescaling a feature by $c$ just rescales its coefficient by $1/c$. With a penalty, the rescaled coefficient is penalized differently, so all estimates change. For lasso, a unit change can even push a feature out of the model.

**Slides:** [05-regularization/04-l1vsl2](../../slides-pdf/05-regularization/05-regularization-04-l1vsl2.pdf), frame “Regularization and Feature Scaling”: “…usually standardize features in regularized models…”

### 2.3: false ❌

If two features are highly correlated, lasso tends to give them similar coefficients, whereas ridge tends to select one of them and set the other to 0.

**Why:** It is the other way round. Ridge has the grouping property: highly correlated features get similar coefficients (equal ones for identical features, as the $L2$ penalty is strictly convex). Lasso tends to pick one feature somewhat arbitrarily and zero out the others.

**Slides:** [05-regularization/04-l1vsl2](../../slides-pdf/05-regularization/05-regularization-04-l1vsl2.pdf), frame “Correlated Features”: “…for ridge highly corr. features tend to have equal effects…”

### 2.4: true ✅

For $p > n$, lasso selects at most $n$ features, whereas elastic net, which combines an $L1$ and an $L2$ penalty, can select more than $n$ features.

**Why:** Elastic net minimizes $\mathcal{R}_{\text{emp}}(\boldsymbol{\theta}) + \lambda_1 ||\boldsymbol{\theta}||_1 + \lambda_2 ||\boldsymbol{\theta}||_2^2$. The $L2$ part removes the limit of $n$ selected features and makes correlated features enter or leave the model together.

**Slides:** [05-regularization/04-l1vsl2](../../slides-pdf/05-regularization/05-regularization-04-l1vsl2.pdf), frame “Lasso vs. ridge Geometry”: “…lasso selects at most…”; [05-regularization/05-enetlogreg](../../slides-pdf/05-regularization/05-regularization-05-enetlogreg.pdf), frame “Elastic Net as L1/L2 combo”: “…Selection of more than…”

## Question 3: Which statements are true?

### 3.1: false ❌

Ridge and lasso estimators are biased, but the bias vanishes as $n \to \infty$, so alternatives like SCAD or MCP are only relevant for small samples.

**Why:** The bias of ridge and lasso does not (necessarily) vanish as $n \to \infty$; e.g., under orthonormal design, lasso shrinks large coefficients by a constant amount. SCAD and MCP were proposed to reduce this bias for large coefficients.

**Slides:** [05-regularization/06-others](../../slides-pdf/05-regularization/05-regularization-06-others.pdf), frame “Ridge and lasso are biased estimators”: “…the bias does not (necessarily) vanish…”

### 3.2: true ✅

$L0$ regularization counts the non-zero parameters; unlike $L1$, it does not shrink the non-zero parameters, but the regularized risk is neither continuous nor convex.

**Why:** $||\boldsymbol{\theta}||_0 = \sum_j |\theta_j|^0$ is a count, so it induces sparsity without shrinkage. The price: a discontinuous, non-convex risk that is NP-hard to optimize.

**Slides:** [05-regularization/06-others](../../slides-pdf/05-regularization/05-regularization-06-others.pdf), frame “L0 regularization”: “…simply counts the nr of non-zero params…”

### 3.3: false ❌

In nonlinear models such as neural networks, an $L2$ penalty only shrinks the weights; it has no effect on the smoothness of the decision boundary.

**Why:** Shrinking the weights is exactly what makes the prediction surface smoother: in the spirals example (NN with $L2$ penalty), larger $\lambda$ gives smaller weights and smoother decision boundaries, and CV shows the reduced overfitting. Without penalty, weights can become extremely large.

**Slides:** [05-regularization/07-nonlin](../../slides-pdf/05-regularization/05-regularization-07-nonlin.pdf), frame “Regularization in Nonlinear Models”: “…affects smoothness of decision boundary…”

### 3.4: true ✅

From a Bayesian perspective, ridge regression yields the MAP estimate under a zero-mean Gaussian prior on $\boldsymbol{\theta}$, lasso under a zero-mean Laplace prior.

**Why:** The MAP estimate minimizes $-\log p(y | \boldsymbol{\theta}, \boldsymbol{x}) - \log q(\boldsymbol{\theta})$: the negative log-prior is the regularizer. A Gaussian prior gives an $L2$, a Laplace prior an $L1$ penalty; a smaller prior variance means stronger regularization.

**Slides:** [05-regularization/08-bayes](../../slides-pdf/05-regularization/05-regularization-08-bayes.pdf), frame “RRM vs. Bayes”: “…corresponds to a zero-mean Laplace prior…”

## Question 4: Which statements are true?

### 4.1: false ❌

When the $L2$-regularized risk is minimized by gradient descent, each update multiplies the current $\boldsymbol{\theta}$ by $\lambda$ before the gradient step; this is called weight decay.

**Why:** The update is $\boldsymbol{\theta}^{[\text{new}]} = (1 - \alpha \lambda) \boldsymbol{\theta}^{[\text{old}]} - \alpha \nabla \mathcal{R}_{\text{emp}}(\boldsymbol{\theta}^{[\text{old}]})$, with step size $\alpha$: the parameters decay by the factor $1 - \alpha \lambda$, not $\lambda$.

**Slides:** [05-regularization/09-wd-vs-l2](../../slides-pdf/05-regularization/05-regularization-09-wd-vs-l2.pdf), frame “Weight decay vs. L2 Regularization”: “…decays in magnitude…”

### 4.2: false ❌

Early stopping aims to find the number of iterations at which the training error is minimal.

**Why:** Training error typically keeps decreasing. Early stopping monitors the error on a held-out validation set and stops when it stops decreasing (after some patience steps).

**Slides:** [05-regularization/12-early-stopping](../../slides-pdf/05-regularization/05-regularization-12-early-stopping.pdf), frame “Early Stopping”: “…Stop when validation error stops decreasing…”

### 4.3: true ✅

Early stopping is simple, can be applied to almost any iteratively trained model without changing the objective, and can be combined with other regularization methods.

**Why:** These are the listed strengths. Weaknesses: periodic evaluation of the validation error, storing parameter copies, and less data for training (include $\mathcal{D}_{\text{val}}$ afterwards).

**Slides:** [05-regularization/12-early-stopping](../../slides-pdf/05-regularization/05-regularization-12-early-stopping.pdf), frame “Early Stopping and $L2$”: “…Combinable with other regularization methods…”

### 4.4: true ✅

For a linear model trained by gradient descent starting at $\boldsymbol{\theta} = \boldsymbol{0}$, early stopping approximately corresponds to $L2$ regularization: the earlier we stop, the larger the corresponding $\lambda$.

**Why:** For the LM with squared loss, $T_{\text{stop}} \approx 1 / (\alpha \lambda)$. Few iterations keep $\boldsymbol{\theta}$ close to the origin, like a strong $L2$ penalty; many iterations correspond to a small $\lambda$. The correspondence is approximate: in the eigenbasis of the Hessian, GD after $t$ steps scales the $j$-th component of $\hat{\boldsymbol{\theta}}$ by $1 - (1 - \alpha \sigma_j)^t$, ridge by $\sigma_j / (\sigma_j + \lambda)$; these match for directions with small curvature ($\alpha \sigma_j \ll 1$, $\sigma_j \ll \lambda$). See Goodfellow et al. (2016), Sec. 7.8.

**Slides:** [05-regularization/12-early-stopping](../../slides-pdf/05-regularization/05-regularization-12-early-stopping.pdf), frame “Early Stopping and $L2$”: “…inversely proportional to…”

## Reserve (not used in Particify)

### R1: false ❌

Like OLS, ridge regression has a closed-form solution only if $\boldsymbol{X}^T \boldsymbol{X}$ has full rank.

**Why:** $\hat{\boldsymbol{\theta}}_{\text{ridge}} = (\boldsymbol{X}^T \boldsymbol{X} + \lambda \boldsymbol{I})^{-1} \boldsymbol{X}^T \boldsymbol{y}$. For $\lambda > 0$, $\boldsymbol{X}^T \boldsymbol{X} + \lambda \boldsymbol{I}$ is positive definite and hence always invertible, also for $p > n$ or perfectly collinear features; adding positive values along the diagonal gives ridge regression its name.

**Slides:** [05-regularization/02-l2](../../slides-pdf/05-regularization/05-regularization-02-l2.pdf), frame “Regularization in LM”: “…OLS estimator requires full-rank design matrix…”; [05-regularization/02-l2](../../slides-pdf/05-regularization/05-regularization-02-l2.pdf), frame “Ridge Regression / L2 Penalty”: “…We add pos. entries along the diagonal…”

### R2: false ❌

Ridge regression usually performs better than lasso if the true coefficient vector is sparse.

**Why:** Neither method is better overall. Lasso is likely better if the true structure is sparse; ridge works well if there are many (weakly) influential features and with highly correlated features.

**Slides:** [05-regularization/04-l1vsl2](../../slides-pdf/05-regularization/05-regularization-04-l1vsl2.pdf), frame “Summary”: “…Lasso likely better if true underlying structure is sparse…”

### R3: true ✅

Ridge shrinks $\hat{\boldsymbol{\theta}}$ most strongly along directions in which the empirical risk is flat (small eigenvalues of the Hessian); directions of high curvature are barely affected.

**Why:** In the eigenbasis of the Hessian $\boldsymbol{H}$, the $j$-th component of $\hat{\boldsymbol{\theta}}$ is rescaled by $\sigma_j / (\sigma_j + \lambda)$: close to 1 for $\sigma_j \gg \lambda$, close to 0 for $\sigma_j \ll \lambda$. Directions that hardly reduce the risk are decayed away; important ones are preserved.

**Slides:** [05-regularization/10-geom-l2](../../slides-pdf/05-regularization/05-regularization-10-geom-l2.pdf), frame “Geometric Analysis of $L2$ Regularization”: “…are strongly shrunken…”

### R4: true ✅

The approximated $L1$-regularized risk is the sum of the $L1$ penalty and a second-order Taylor approximation of the empirical risk around its minimizer.

**Why:** $\tilde{\mathcal{R}}_{\text{reg}}(\boldsymbol{\theta}) = \mathcal{R}_{\text{emp}}(\hat{\boldsymbol{\theta}}) + \frac{1}{2} (\boldsymbol{\theta} - \hat{\boldsymbol{\theta}})^T \boldsymbol{H} (\boldsymbol{\theta} - \hat{\boldsymbol{\theta}}) + \lambda \sum_j |\theta_j|$. For diagonal $\boldsymbol{H}$, this separates over the $\theta_j$ and yields soft thresholding.

**Slides:** [05-regularization/11-geom-l1](../../slides-pdf/05-regularization/05-regularization-11-geom-l1.pdf), frame “L1-Regularization”: “…quadratic Taylor approximation of…”
