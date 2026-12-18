# C17-LinearSVM: solutions

<!-- Generated from linear-svm.yml by quiz.R. Do not edit; edit the YAML source instead. -->

## Question 1: Which statements are true?

### 1.1: false ❌

The safety margin $\gamma$ of a separating hyperplane is the average signed distance of all training observations to the hyperplane.

**Why:** $\gamma = \min_i d(f, \boldsymbol{x}^{(i)})$ is the distance of the closest observation, not the average. It is positive iff $f$ separates the data, and the hard-margin SVM maximizes it.

**Slides:** [06-linear-svm/01-hard-margin](../../slides-pdf/06-linear-svm/06-linear-svm-01-hard-margin.pdf), frame “Support Vector Machines: Geometry”: “…is the smallest distance…”

### 1.2: false ❌

An observation that lies inside the margin of a separating hyperplane, i.e., closer to the hyperplane than $\gamma$, has a negative signed distance.

**Why:** The sign of $d(f, \boldsymbol{x}^{(i)}) = y^{(i)} f(\boldsymbol{x}^{(i)}) / ||\boldsymbol{\theta}||$ only indicates the side of the hyperplane. A correctly classified observation inside the margin has $0 < d < \gamma$; $d$ is negative only for misclassified observations. Margin violation and misclassification are different things (relevant for the soft-margin SVM).

**Slides:** [06-linear-svm/01-hard-margin](../../slides-pdf/06-linear-svm/06-linear-svm-01-hard-margin.pdf), frame “Support Vector Machines: Geometry”: “…computes the (signed) distance to the separating hyperplane…”; [06-linear-svm/01-hard-margin](../../slides-pdf/06-linear-svm/06-linear-svm-01-hard-margin.pdf), frame “Support Vector Machines: Geometry”: “…is the smallest distance…”

### 1.3: true ✅

Since a hyperplane has no unique representation ($\boldsymbol{\theta}$ and $c \cdot \boldsymbol{\theta}$ describe the same one), we may fix $||\boldsymbol{\theta}|| = 1 / \gamma$; maximizing the margin then amounts to minimizing $\frac{1}{2} ||\boldsymbol{\theta}||^2$ s.t. $y^{(i)} f(\boldsymbol{x}^{(i)}) \geq 1$.

**Why:** With $||\boldsymbol{\theta}|| = 1 / \gamma$, the constraints $y^{(i)} f(\boldsymbol{x}^{(i)}) \geq ||\boldsymbol{\theta}|| \gamma$ become $y^{(i)} f(\boldsymbol{x}^{(i)}) \geq 1$. Substituting $\gamma = 1 / ||\boldsymbol{\theta}||$, maximizing $\gamma$ is equivalent to minimizing $||\boldsymbol{\theta}||$, and hence $\frac{1}{2} ||\boldsymbol{\theta}||^2$.

**Slides:** [06-linear-svm/01-hard-margin](../../slides-pdf/06-linear-svm/06-linear-svm-01-hard-margin.pdf), frame “Maximum margin separation”: “…To ensure uniqueness of the solution…”; [06-linear-svm/01-hard-margin](../../slides-pdf/06-linear-svm/06-linear-svm-01-hard-margin.pdf), frame “Maximum margin separation”: “…in the objective yields…”

### 1.4: false ❌

The optimization problem of the linear hard-margin SVM is convex, with a linear objective and quadratic constraints.

**Why:** Roles swapped: the objective $\frac{1}{2} ||\boldsymbol{\theta}||^2$ is quadratic, the constraints $y^{(i)} (\boldsymbol{\theta}^T \boldsymbol{x}^{(i)} + \theta_0) \geq 1$ are linear in $(\boldsymbol{\theta}, \theta_0)$. Hence it is a convex quadratic program.

**Slides:** [06-linear-svm/01-hard-margin](../../slides-pdf/06-linear-svm/06-linear-svm-01-hard-margin.pdf), frame “Quadratic Program”

## Question 2: Which statements are true?

### 2.1: true ✅

In the hard-margin SVM, $\hat{\boldsymbol{\theta}} = \sum_{i=1}^n \hat\alpha_i y^{(i)} \boldsymbol{x}^{(i)}$; hence, removing all non-support vectors from the training data does not change the solution.

**Why:** Support vectors are defined as the observations with $\hat\alpha_i > 0$, so non-support vectors have $\hat\alpha_i = 0$ and do not contribute to $\hat{\boldsymbol{\theta}} = \sum_{i=1}^n \hat\alpha_i y^{(i)} \boldsymbol{x}^{(i)}$ (stationarity of the Lagrangian). $\theta_0$ can be reconstructed from any support vector, so the solution depends only on the support vectors.

**Slides:** [06-linear-svm/02-hard-margin-dual](../../slides-pdf/06-linear-svm/06-linear-svm-02-hard-margin-dual.pdf), frame “Hard Margin SVM Dual”: “…directly extract the support vectors…”; [06-linear-svm/02-hard-margin-dual](../../slides-pdf/06-linear-svm/06-linear-svm-02-hard-margin-dual.pdf), frame “Dual Variable and Support Vectors”

### 2.2: false ❌

In the hard-margin SVM, every observation exactly on the margin, i.e., with $y^{(i)} f(\boldsymbol{x}^{(i)}) = 1$, is a support vector.

**Why:** Support vectors are defined by $\hat\alpha_i > 0$. Complementary slackness only gives $\hat\alpha_i > 0 \Rightarrow y^{(i)} f(\boldsymbol{x}^{(i)}) = 1$, not the converse: an observation on the margin can have $\hat\alpha_i = 0$.

**Slides:** [06-linear-svm/02-hard-margin-dual](../../slides-pdf/06-linear-svm/06-linear-svm-02-hard-margin-dual.pdf), frame “Dual Variable and Support Vectors”

### 2.3: false ❌

In the soft-margin SVM, a smaller cost parameter $C$ penalizes margin violations more strongly; for sufficiently small $C$, the hard-margin SVM is obtained if the data are separable.

**Why:** Direction reversed. The objective is $\frac{1}{2} ||\boldsymbol{\theta}||^2 + C \sum_{i=1}^n \zeta^{(i)}$, so a larger $C$ makes violations more costly. For sufficiently large $C$ and separable data, the solution has no margin violations, which gives the hard-margin SVM as a special case.

**Slides:** [06-linear-svm/03-soft-margin](../../slides-pdf/06-linear-svm/06-linear-svm-03-soft-margin.pdf), frame “Margin violations”: “…controls the relative importance of the two parts…”; [06-linear-svm/03-soft-margin](../../slides-pdf/06-linear-svm/06-linear-svm-03-soft-margin.pdf), frame “Cost parameter C”

### 2.4: false ❌

In the soft-margin SVM, observations with $\hat\alpha_i = C$ are always misclassified.

**Why:** $\hat\alpha_i = C$ only implies $\zeta^{(i)} \geq 0$: the observation can lie on the margin, inside the margin (margin violator, $0 < \zeta^{(i)} < 1$, still correctly classified), or be misclassified ($\zeta^{(i)} > 1$). As in the hard-margin case, margin violation and misclassification are different things.

**Slides:** [06-linear-svm/03-soft-margin](../../slides-pdf/06-linear-svm/06-linear-svm-03-soft-margin.pdf), frame “Support Vectors”

## Question 3: Which statements are true?

### 3.1: true ✅

The soft-margin SVM can be written as L2-regularized empirical risk minimization with the hinge loss.

**Why:** At the optimum, the slacks are minimized, so the smallest feasible value is taken: $\zeta^{(i)} = 1 - y^{(i)} f(\boldsymbol{x}^{(i)})$ for margin violators, and $\zeta^{(i)} = 0$ otherwise. Substituting gives $\frac{1}{2} ||\boldsymbol{\theta}||^2 + C \sum_{i=1}^n L(y^{(i)}, f(\boldsymbol{x}^{(i)}))$ with $L(y, f) = \max(1 - yf, 0)$.

**Slides:** [06-linear-svm/04-erm](../../slides-pdf/06-linear-svm/06-linear-svm-04-erm.pdf), frame “Soft-Margin SVM With ERM and Hinge Loss”: “…We can also write…”; [06-linear-svm/04-erm](../../slides-pdf/06-linear-svm/06-linear-svm-04-erm.pdf), frame “Soft-Margin SVM With ERM and Hinge Loss”: “…This now obviously L2-regularized empirical risk minimization…”

### 3.2: false ❌

In the soft-margin SVM, misclassified observations far on the wrong side of the hyperplane have $\hat\alpha_i = 0$, like observations far on the correct side.

**Why:** Misclassified means $y^{(i)} f(\boldsymbol{x}^{(i)}) < 0$, so $\zeta^{(i)} \geq 1 - y^{(i)} f(\boldsymbol{x}^{(i)}) > 1$, hence $\mu_i = 0$ and $\hat\alpha_i = C$, however far away the observation is. Only observations beyond the margin on the correct side ($y^{(i)} f(\boldsymbol{x}^{(i)}) > 1$) have $\hat\alpha_i = 0$. In terms of the hinge loss $\max(1 - yf, 0)$: it is flat (0) only for $yf > 1$; for $yf < 1$ it grows linearly, so every violator enters with the full weight $C$.

**Slides:** [06-linear-svm/03-soft-margin](../../slides-pdf/06-linear-svm/06-linear-svm-03-soft-margin.pdf), frame “Support Vectors”; [06-linear-svm/04-erm](../../slides-pdf/06-linear-svm/06-linear-svm-04-erm.pdf), frame “Soft-Margin SVM With ERM and Hinge Loss”: “…We can also write…”

### 3.3: false ❌

Replacing the hinge loss by the Bernoulli loss yields L2-regularized logistic regression, which, like the SVM, usually has a sparse solution in terms of data weights.

**Why:** The first part is true, but the Bernoulli loss is positive for every observation, so every observation receives a nonzero weight. The hinge loss is exactly 0 for $y f(\boldsymbol{x}) > 1$, which is why observations beyond the margin are not support vectors.

**Slides:** [06-linear-svm/04-erm](../../slides-pdf/06-linear-svm/06-linear-svm-04-erm.pdf), frame “Other losses”

### 3.4: false ❌

In Pegasos (stochastic subgradient descent in the primal), an update with an observation that satisfies $y^{(i)} f(\boldsymbol{x}^{(i)}) \geq 1$ leaves $\boldsymbol{\theta}$ unchanged.

**Why:** The hinge loss is not differentiable at $yf = 1$, hence subgradients. For $y^{(i)} f(\boldsymbol{x}^{(i)}) \geq 1$ the hinge part of the subgradient is 0, but the L2 penalty still contributes: $\boldsymbol{\theta}^{[t+1]} = (1 - \lambda \alpha) \boldsymbol{\theta}^{[t]}$ with step size $\alpha$, i.e., weight decay.

**Slides:** [06-linear-svm/05-optimization](../../slides-pdf/06-linear-svm/06-linear-svm-05-optimization.pdf), frame “Training SVM in the primal”; [06-linear-svm/05-optimization](../../slides-pdf/06-linear-svm/06-linear-svm-05-optimization.pdf), frame “Pegasos: SSGD in the Primal”: “…Note the weight decay…”

## Reserve (not used in Particify)

### R1: false ❌

For data that are not linearly separable, the hard-margin SVM returns the hyperplane with the fewest margin violations.

**Why:** For non-separable data, the constraints $y^{(i)} f(\boldsymbol{x}^{(i)}) \geq 1$ contradict each other, so the feasible region is empty and there is no solution. Margin violations are only possible in the soft-margin SVM via slack variables $\zeta^{(i)} \geq 0$.

**Slides:** [06-linear-svm/03-soft-margin](../../slides-pdf/06-linear-svm/06-linear-svm-03-soft-margin.pdf), frame “Non-Separable Data”

### R2: true ✅

Even for linearly separable data, a soft-margin SVM can be preferable to the hard-margin SVM, since allowing a few margin violations can yield a much larger margin for most observations.

**Why:** A hyperplane with a few violations and a large margin for most observations may generalize better than one without violations but a small margin. This trade-off is controlled by $C$.

**Slides:** [06-linear-svm/03-soft-margin](../../slides-pdf/06-linear-svm/06-linear-svm-03-soft-margin.pdf), frame “Margin violations”: “…Even for separable data…”

### R3: true ✅

The ERM formulation of the soft-margin SVM is a convex optimization problem without constraints.

**Why:** $\frac{1}{2} ||\boldsymbol{\theta}||^2 + C \sum_{i=1}^n \max(1 - y^{(i)} f(\boldsymbol{x}^{(i)}), 0)$ is convex and unconstrained. In contrast to the QP, the slack variables and their constraints are gone, but the objective is not differentiable.

**Slides:** [06-linear-svm/04-erm](../../slides-pdf/06-linear-svm/06-linear-svm-04-erm.pdf), frame “Soft-Margin SVM With ERM and Hinge Loss”: “…The above is convex, without constraints…”

### R4: true ✅

The hinge loss is a convex upper bound on the 0-1 loss.

**Why:** $\max(1 - yf, 0) \geq 1$ for $yf \leq 0$ (misclassification) and $\geq 0$ otherwise, so it lies above the 0-1 loss everywhere, and as a maximum of two linear functions it is convex.

**Slides:** [06-linear-svm/04-erm](../../slides-pdf/06-linear-svm/06-linear-svm-04-erm.pdf), frame “Soft-Margin SVM With ERM and Hinge Loss”: “…upper bound on the zero-one loss…”

### R5: true ✅

In the dual, coordinate ascent over a single $\alpha_i$ cannot make progress, because $\sum_{i=1}^n \alpha_i y^{(i)} = 0$ determines $\alpha_i$ once all other $\alpha_j$ are fixed; SMO therefore updates pairs $(\alpha_i, \alpha_j)$.

**Why:** The equality constraint fixes any single $\alpha_i$ given the others. Updating a pair while keeping $y^{(i)} \alpha_i + y^{(j)} \alpha_j$ constant leaves one degree of freedom: a one-dimensional quadratic problem over an interval (box $0 \leq \alpha \leq C$), which SMO solves analytically.

**Slides:** [06-linear-svm/05-optimization](../../slides-pdf/06-linear-svm/06-linear-svm-05-optimization.pdf), frame “Training SVM in the dual”: “…We cannot make any progress…”; [06-linear-svm/05-optimization](../../slides-pdf/06-linear-svm/06-linear-svm-05-optimization.pdf), frame “Training SVM in the dual”: “…Sequential Minimal Optimization (SMO) exploits…”
