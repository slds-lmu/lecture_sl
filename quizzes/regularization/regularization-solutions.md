# C16-Regularization: solutions

<!-- Generated from regularization.yml by quiz.R. Do not edit; edit the YAML source instead. -->

## Question 1: Which statements are true?

### 1.1: true ✅

Elastic net combines lasso and ridge regression by adding an L1 and an L2 penalty - weighted with two different control parameters - to the empirical risk minimization problem.

**Why:** The elastic net risk is $\mathcal{R}_{\text{emp}}(\boldsymbol{\theta}) + \lambda_1 ||\boldsymbol{\theta}||_1 + \lambda_2 ||\boldsymbol{\theta}||_2^2$. It is often reparametrized as $\lambda((1 - \alpha) ||\boldsymbol{\theta}||_1 + \alpha ||\boldsymbol{\theta}||_2^2)$, where $\lambda$ sets the overall strength and $\alpha$ the L2 portion; these are still two hyperparameters.

**Slides:** [slides-regu-enetlogreg](../../slides-pdf/slides-regu-enetlogreg.pdf), frame “Elastic Net as L1/L2 combo”

### 1.2: false ❌

The closer the control parameter $\lambda$ is to 1, the more the regularized model tends to overfit.

**Why:** $\lambda \geq 0$ has no special value at 1. The higher $\lambda$, the more complexity is penalized: $\lambda = 0$ is plain ERM (most prone to overfitting), $\lambda \to \infty$ gives the simplest possible model (underfitting).

**Slides:** [slides-regu-intro](../../slides-pdf/slides-regu-intro.pdf), frame “Regularized Empirical Risk Minimization”

### 1.3: false ❌

An “underdetermined” regression problem is a problem where $n > p$.

**Why:** Underdetermined means more unknowns than equations, i.e., $p > n$: $\boldsymbol{X}$ has more columns than rows, so $\boldsymbol{X}^T \boldsymbol{X}$ is singular and least squares has infinitely many solutions. Regularization (e.g., ridge) makes the problem well-posed again.

**Slides:** [slides-regu-l1vsl2](../../slides-pdf/slides-regu-l1vsl2.pdf), frame “Summary”; [slides-regu-enetlogreg](../../slides-pdf/slides-regu-enetlogreg.pdf), frame “Elastic Net as L1/L2 combo”

### 1.4: true ✅

Tikhonov regularization used in numerical analysis is the same as ridge regression.

**Why:** Minimizing $||\boldsymbol{y} - \boldsymbol{X}\boldsymbol{\theta}||_2^2 + \lambda ||\boldsymbol{\theta}||_2^2$ is known as Tikhonov regularization in numerical analysis and as ridge regression in statistics. (Tikhonov's general form penalizes $||\boldsymbol{\Gamma} \boldsymbol{\theta}||_2^2$; ridge is the special case $\boldsymbol{\Gamma} = \boldsymbol{I}$.)

**Slides:** [slides-regu-l2](../../slides-pdf/slides-regu-l2.pdf), frame “Ridge Regression / L2 Penalty”

## Question 2: Which statements are true?

### 2.1: true ✅

The L0 regularization uses a discrete measurement by counting how many entries in the parameter vector $\boldsymbol{\theta}$ are non-zero.

**Why:** $||\boldsymbol{\theta}||_0 = \sum_j |\theta_j|^0$ counts the non-zero parameters. It induces sparsity but does not shrink; the regularized risk is neither continuous nor convex.

**Slides:** [slides-regu-others](../../slides-pdf/slides-regu-others.pdf), frame “L0 regularization”

### 2.2: true ✅

Using regularization in nonlinear models leads to smoother, simpler prediction surfaces and hence prevents overfitting.

**Why:** With an L2 penalty, e.g., in a neural network, larger $\lambda$ keeps weights small and makes decision boundaries smoother. The spirals example and the CV curves show the reduction of overfitting.

**Slides:** [slides-regu-nonlin](../../slides-pdf/slides-regu-nonlin.pdf), frame “Regularization in Nonlinear Models”

### 2.3: false ❌

In Bayesian regularization the log-posteriori corresponds to the regularizer.

**Why:** The MAP estimator minimizes $-\log p(y | \boldsymbol{\theta}, \boldsymbol{x}) - \log q(\boldsymbol{\theta})$. The negative log-likelihood corresponds to the loss and the negative log-prior to the regularizer, $J(\boldsymbol{\theta}) \propto -\log q(\boldsymbol{\theta})$. The log-posterior corresponds to the whole (negative) regularized risk.

**Slides:** [slides-regu-bayes](../../slides-pdf/slides-regu-bayes.pdf), frame “RRM vs. Bayes”

### 2.4: false ❌

When L2 regularized risk is optimized by gradient descent then the updated parameter vector $\boldsymbol{\theta}$ is multiplied with the regularization parameter $\lambda$ which causes the so-called weight decay.

**Why:** The GD update is $\boldsymbol{\theta}^{[\text{new}]} = \boldsymbol{\theta}^{[\text{old}]} (1 - \alpha \lambda) - \alpha \nabla \mathcal{R}_{\text{emp}}(\boldsymbol{\theta}^{[\text{old}]})$: the old parameter vector is multiplied by $(1 - \alpha \lambda)$, with step size $\alpha$, not by $\lambda$.

**Slides:** [slides-regu-wd-vs-l2](../../slides-pdf/slides-regu-wd-vs-l2.pdf), frame “Weight decay vs. L2 Regularization”

## Question 3: Which statements are true?

### 3.1: true ✅

L2 regularization results in overall shrinkage of all parameters.

**Why:** The ridge solution shrinks $\hat{\boldsymbol{\theta}}$ towards 0: along the $j$-th eigenvector of the Hessian $\boldsymbol{H}$, the component is rescaled by $\sigma_j / (\sigma_j + \lambda) < 1$. No coefficient becomes exactly 0 (unlike lasso), but directions with small eigenvalues are shrunk much more strongly.

**Slides:** [slides-regu-l2](../../slides-pdf/slides-regu-l2.pdf), frame “Ridge Regression / L2 Penalty”; [slides-regu-geom-l2](../../slides-pdf/slides-regu-geom-l2.pdf), frame “Geometric Analysis of $L2$ Regularization”

### 3.2: true ✅

The approximated L1 regularized risk can be decomposed into the sum of the L1 penalty term plus the second order Taylor approximation of the empirical risk.

**Why:** Using a quadratic Taylor approximation of $\mathcal{R}_{\text{emp}}$ around its minimizer $\hat{\boldsymbol{\theta}}$ gives $\tilde{\mathcal{R}}_{\text{reg}}(\boldsymbol{\theta}) = \mathcal{R}_{\text{emp}}(\hat{\boldsymbol{\theta}}) + \frac{1}{2} (\boldsymbol{\theta} - \hat{\boldsymbol{\theta}})^T \boldsymbol{H} (\boldsymbol{\theta} - \hat{\boldsymbol{\theta}}) + \lambda \sum_j |\theta_j|$. For diagonal $\boldsymbol{H}$, this further separates over the $\theta_j$.

**Slides:** [slides-regu-geom-l1](../../slides-pdf/slides-regu-geom-l1.pdf), frame “L1-Regularization”

### 3.3: false ❌

Early stopping aims to find the number of iterations where the minimum of the training error is reached.

**Why:** Training error typically keeps decreasing. Early stopping monitors the error on a held-out validation set and stops when it stops decreasing (after some patience steps).

**Slides:** [slides-regu-early-stopping](../../slides-pdf/slides-regu-early-stopping.pdf), frame “Early Stopping”

### 3.4: true ✅

The main advantages of early stopping are the simplicity, effectivity and flexibility as it can practically be applied to any model class and can be combined with other regularization techniques.

**Why:** Listed strengths: effective and simple, applicable to almost any (iteratively trained) model without adjustment, combinable with other regularization methods. Weaknesses: periodic validation, storing parameter copies, less data for training.

**Slides:** [slides-regu-early-stopping](../../slides-pdf/slides-regu-early-stopping.pdf), frame “Early Stopping and $L2$”
