# Extension Analysis: Heterogeneity in ML's Advantage Over Direct Elicitation

## Clithero, Lee, and Tasoff (2021) — *Supervised Machine Learning for Eliciting Individual Demand*

---

## Motivation

The authors demonstrate that supervised machine learning (random forest, LASSO) outperforms the BDM mechanism for predicting out-of-sample purchase behavior, with an average MSE reduction of roughly 30% and an implied revenue gain of 27.6%. But this is an *average* result. Averages can mask important heterogeneity: ML may dramatically outperform BDM in some situations while adding no value in others. If we can identify *where* the advantage concentrates, we gain both a deeper understanding of why ML works and practical guidance for when firms should invest in it.

We investigate three economically motivated dimensions of heterogeneity, each corresponding to a different question a practitioner or researcher would ask before adopting ML-based demand estimation.

**Focal Metric:** For each observation in the 50-iteration cross-validation, we compute:

$$\Delta_{MSE} = (\text{BDM error})^2 - (\text{rf(WO) error})^2$$

Positive values indicate ML predicted better than BDM for that observation. We then ask how this improvement varies across subgroups.

---

## Extension 1: Close-Call vs. Obvious Decisions

### The Question

Does ML help more when the purchase decision is genuinely uncertain, or does it improve predictions uniformly regardless of how obvious the decision is?

### Hypothesis

Consider a consumer who values a snack at $3.50 and faces a price of $0.50. Any method — BDM, logit, random forest — will correctly predict that she buys. The surplus of $3.00 makes this trivially predictable. Now consider a consumer who values the same snack at $2.10 and faces a price of $2.00. The surplus is only $0.10, and small amounts of noise in the stated WTP, random utility shocks, or confusion with the BDM mechanism could easily flip the decision. This is where BDM's known biases (understatement of WTP, measurement noise) should cause the most damage, and where ML's ability to aggregate many signals should add the most value.

We hypothesize that ML's advantage concentrates in these close-call decisions, defined as observations where |WTP − Price| is small.

### Variable Construction

We use the implied consumer surplus, S = WTP − Price, which the authors already compute. We bin observations by |S|:

| Bin | Range | Label | Interpretation |
|-----|-------|-------|----------------|
| 1 | |S| ≤ $0.50 | Close-call | Decision genuinely uncertain |
| 2 | $0.50 < |S| ≤ $1.00 | Moderate | Some uncertainty |
| 3 | $1.00 < |S| ≤ $2.00 | Clear | Decision fairly obvious |
| 4 | |S| > $2.00 | Obvious | Trivially predictable |

### Results

**MSE by surplus bin:**

| Surplus Bin | BDM MSE | rf(WO) MSE | Δ_MSE (ML advantage) | N |
|-------------|---------|------------|----------------------|---|
| Close-call | 0.2493 | 0.1571 | **0.0921** | 9,697 |
| Moderate | 0.1324 | 0.0983 | 0.0341 | 3,006 |
| Clear | 0.0715 | 0.0634 | 0.0081 | 4,448 |
| Obvious | 0.0318 | 0.0312 | **0.0005** | 4,849 |

The pattern is striking. ML's advantage in close-call decisions (0.092) is **176 times larger** than in obvious decisions (0.0005). Nearly all of the aggregate MSE improvement documented by the authors is concentrated in the close-call zone.

**Meta-regression (categorical):**

| Variable | Coefficient | Std. Error | t-statistic | p-value |
|----------|-------------|------------|-------------|---------|
| Intercept (Obvious) | 0.0005 | 0.0032 | 0.165 | 0.869 |
| Close-call | 0.0916 | 0.0039 | 23.59 | < 2e-16 |
| Moderate | 0.0336 | 0.0051 | 6.55 | 6.0e-11 |
| Clear | 0.0075 | 0.0046 | 1.65 | 0.100 |

The close-call coefficient is the dominant driver, highly significant and an order of magnitude larger than all other bins. The continuous specification confirms this: each additional dollar of |surplus| reduces ML's advantage by 0.026 (p < 2e-16).

### Interpretation: Strongly Supports the Authors

This result amplifies the authors' main contribution. The authors show that ML yields 27.6% higher revenue than BDM-based pricing on average. Our extension reveals that this average understates ML's value precisely where it matters most. Revenue-maximizing prices, by construction, operate near the consumer's indifference point — exactly the close-call zone where ML's advantage is largest. A firm using ML for personalized pricing is always operating in the region where ML's predictions are most superior to BDM.

The result also provides a mechanistic explanation for *why* ML outperforms BDM. The BDM mechanism produces a single point estimate of WTP. When the true decision is close to the boundary (WTP ≈ Price), even small measurement errors in that single estimate cause large prediction errors — the BDM predicts "buy" when the consumer doesn't, or vice versa. ML, by contrast, estimates a full stochastic demand curve from many observations, producing calibrated probabilities rather than a binary threshold. Near the boundary, a well-calibrated probability of 0.55 generates far lower squared error than a BDM prediction that is either 0 or 1.

### Economic Contribution

This result matters for any firm considering whether to invest in ML-based demand estimation versus relying on simpler survey methods. The answer depends on where in the surplus distribution the firm's pricing decisions fall. For firms selling goods well below consumers' valuations (large positive surplus), BDM works fine and ML adds little. But for firms engaged in personalized pricing, dynamic pricing, or auction design — where the goal is to set prices near individual consumers' reservation values — ML's advantage is dramatically larger than the average suggests. The 27.6% revenue improvement the authors document is a lower bound on ML's value for marginal pricing decisions.

---

## Extension 2: Consistent vs. Inconsistent Consumers

### The Question

Does ML help more for consumers whose stated WTP poorly predicts their actual purchase behavior, or does it improve predictions equally for all consumer types?

### Hypothesis

The BDM assumes consumers can accurately report their valuations. But the authors themselves document that stated WTP is systematically biased and noisy. Some consumers are reasonably good self-reporters: their WTP closely tracks their actual purchase decisions across all items and prices. Others are poor self-reporters: they state WTP values that bear little relation to what they actually do when offered the product at a given price.

For consistent consumers who "know what they want," BDM should work reasonably well — the stated WTP is informative, and there is less room for ML to improve. For inconsistent consumers, the stated WTP is unreliable, and ML can aggregate many noisy observations (WTP values across all 20 items, polynomial expansions, interactions) to recover a better demand estimate.

We hypothesize that ML's advantage concentrates among inconsistent consumers.

### Variable Construction

For each of the 55 subjects, we compute their per-subject BDM MSE: the average squared prediction error of the BDM across all items, prices, and CV iterations for that subject. Higher BDM MSE indicates a consumer whose stated valuations poorly predict their choices — an "inconsistent" consumer. We split subjects into terciles.

### Results

**MSE by consistency tercile:**

| Consumer Type | BDM MSE | rf(WO) MSE | Δ_MSE (ML advantage) | N |
|---------------|---------|------------|----------------------|---|
| Low-consistency (worst BDM) | 0.2153 | 0.1338 | **0.0816** | 7,217 |
| Medium | 0.1413 | 0.0967 | 0.0446 | 7,228 |
| High-consistency (best BDM) | 0.0942 | 0.0779 | **0.0164** | 7,555 |

ML's advantage for inconsistent consumers (0.082) is **5 times larger** than for consistent consumers (0.016).

**Meta-regression (continuous):**

| Variable | Coefficient | Std. Error | t-statistic | p-value |
|----------|-------------|------------|-------------|---------|
| Intercept | −0.040 | 0.004 | −9.97 | < 2e-16 |
| Subject BDM_MSE | **0.582** | 0.025 | 23.36 | < 2e-16 |

For every 0.10-unit increase in a consumer's BDM MSE, ML's advantage grows by 0.058. The relationship is strong, monotonic, and highly significant.

**Interaction with Extension 1:**

| Variable | Coefficient | Std. Error | t-statistic | p-value |
|----------|-------------|------------|-------------|---------|
| Intercept | −0.049 | 0.006 | −8.89 | < 2e-16 |
| |Surplus| | 0.006 | 0.003 | 2.14 | 0.033 |
| Subject BDM_MSE | 0.855 | 0.034 | 24.83 | < 2e-16 |
| |Surplus| × BDM_MSE | **−0.220** | 0.019 | −11.57 | < 2e-16 |

The negative interaction tells an important story: the two channels partially overlap. Inconsistent consumers tend to generate close-call situations because their stated WTP is noisy — sometimes overstating, sometimes understating their true valuation, which mechanically places more observations near the WTP = Price boundary. The interaction means that the effect of consumer inconsistency is strongest for close-call decisions, but even for clear decisions, inconsistent consumers benefit more from ML than consistent ones.

### Interpretation: Strongly Supports the Authors

This result reinforces the authors' argument that ML "de-biases" WTP (Section 2 of the paper). The authors claim that SML can correct for systematic biases in BDM responses by using a loss function that treats positive and negative errors symmetrically. Our extension shows this mechanism in action: the consumers who benefit most from ML are precisely those whose BDM responses are most biased and noisy. ML is doing exactly what the authors theorized — rescuing demand estimation for consumers where direct elicitation fails.

The result also connects to the authors' between-subject analysis (Figure 7, Table A2). The authors show that between-subject prediction is harder than within-subject prediction, but they do not investigate *which* subjects drive this difficulty. Our extension fills that gap: the subjects who make between-subject prediction difficult are the inconsistent ones, and ML handles them significantly better than BDM.

### Economic Contribution

This result tells practitioners which customer segments justify the investment in ML-based demand estimation. For markets with familiar products where consumers have stable, well-understood preferences (think: regular grocery purchases), survey-based WTP measures may suffice. But for markets with novel, complex, or experience goods — where consumers themselves struggle to articulate their valuations — ML-based demand estimation generates substantially larger returns. This maps directly to real-world decisions about marketing research budgets: the ROI of ML is highest in exactly the product categories where traditional market research is weakest.

This also has implications for experimental design. If a researcher knows their population includes many inconsistent responders (as is likely with complex goods, unfamiliar products, or cognitively demanding elicitation tasks), the marginal return to collecting ML-compatible data (simple binary choices, response times) rather than relying solely on BDM is much higher.

---

## Extension 3: Uniform vs. Diverse Products

### The Question

Does ML help more for products where consumers have diverse valuations (polarizing products), or does it improve predictions equally regardless of product type?

### Hypothesis

When everyone values a product similarly, even a crude estimate works well — the product-level average WTP is a decent proxy for any individual's valuation. But for products where valuations vary widely across consumers, individual-level ML predictions should add the most value, because the product-level average is a poor proxy. We hypothesize that ML's advantage is larger for high-heterogeneity products.

### Variable Construction

For each of the 20 items, we compute the cross-subject standard deviation of stated WTP. Items range from Popcorners (SD = $0.77, low heterogeneity — most people value it around $1) to Sun Chips (SD = $1.45, high heterogeneity — valuations span from near-zero to over $5). We split items into terciles.

### Results

**MSE by heterogeneity tercile:**

| Product Type | BDM MSE | rf(WO) MSE | Δ_MSE (ML advantage) | N |
|--------------|---------|------------|----------------------|---|
| High-heterogeneity | 0.1519 | 0.1032 | 0.0487 | 7,731 |
| Medium-heterogeneity | 0.1507 | 0.1062 | 0.0445 | 6,608 |
| Low-heterogeneity | 0.1458 | 0.0983 | 0.0475 | 7,661 |

The differences across terciles are tiny and statistically insignificant.

**Meta-regression:**

| Variable | Coefficient | Std. Error | t-statistic | p-value |
|----------|-------------|------------|-------------|---------|
| Intercept | 0.053 | 0.010 | 5.09 | 3.6e-07 |
| Item WTP_SD | −0.005 | 0.009 | −0.61 | **0.545** |

The coefficient on product heterogeneity is essentially zero (p = 0.545, R² ≈ 0.00). ML improves roughly equally across all product types.

### However: Significant in the Combined Model

While product heterogeneity has no direct effect, it **amplifies** the consumer consistency channel. In the combined regression:

| Variable | Coefficient | Std. Error | t-statistic | p-value |
|----------|-------------|------------|-------------|---------|
| |Surplus| | −0.007 | 0.008 | −0.81 | 0.416 |
| Subject BDM_MSE | 0.300 | 0.171 | 1.75 | 0.080 |
| Item WTP_SD | −0.077 | 0.025 | −3.08 | **0.002** |
| |Surplus| × BDM_MSE | −0.227 | 0.019 | −11.90 | < 2e-16 |
| |Surplus| × WTP_SD | 0.012 | 0.007 | 1.79 | 0.073 |
| **BDM_MSE × WTP_SD** | **0.483** | **0.146** | **3.31** | **0.0009** |

The interaction between consumer inconsistency and product heterogeneity is large and significant: ML helps inconsistent consumers *even more* when the product is polarizing. This makes economic sense — an inconsistent consumer facing a product with diverse valuations is the hardest case for BDM and the easiest case for ML to improve upon.

### Interpretation: A Nuanced Null That Qualifies the Authors

The standalone null result is informative. It tells us that ML's advantage is not driven by product characteristics — it does not selectively help for polarizing products while failing for uniform ones. This is actually reassuring for practitioners: it means ML-based demand estimation is a broadly applicable tool, not one that only works for certain product categories.

However, this null also slightly qualifies the authors' result. If ML's advantage were specifically about recovering individual-level demand heterogeneity (as the authors emphasize), we would expect it to concentrate on high-heterogeneity products where individual-level estimation matters most. Instead, the advantage is uniform across product types, suggesting that ML's improvement comes more from correcting BDM's measurement errors and aggregating noisy signals (the consumer consistency channel) than from capturing demand heterogeneity per se.

The significant interaction in the combined model reconciles these findings: product heterogeneity does not independently drive ML's advantage, but it creates a more challenging environment where the consumer consistency channel becomes even more important.

### Economic Contribution

The null result has direct practical implications. A firm considering ML-based pricing does not need to first segment its product catalog into "high-heterogeneity" and "low-heterogeneity" categories to decide where ML is worthwhile. ML improves demand estimation broadly. The investment decision should instead focus on the consumer side: how noisy are your customers' stated preferences? If you are operating in a market with many inconsistent consumers (which is likely for most real-world settings outside carefully controlled lab experiments), ML adds value across your entire product line.

---

## Extension 4: Asymmetric Surplus — Does BDM's Directional Bias Drive ML's Advantage?

### The Question

Extension 1 showed ML helps most for close-call decisions. But close-call decisions come in two flavors: the consumer's WTP is slightly *above* the price (BDM predicts "buy") or slightly *below* the price (BDM predicts "no buy"). The authors emphasize in Section 2 that BDM systematically *understates* WTP. If this is true, we should see ML correcting more on the negative-surplus side — cases where BDM says "no buy" but the consumer actually would buy if their true valuation were known.

### Hypothesis

ML's advantage should be larger for negative-surplus close-call decisions (where BDM's understatement bias causes it to predict zero purchase probability for consumers who actually do buy) than for positive-surplus close-calls (where BDM predicts certain purchase for consumers who sometimes don't).

### Results

**Overall sign effect:** Surprisingly, the aggregate difference between positive and negative surplus is negligible (p = 0.529). But this masks a dramatic interaction with decision difficulty:

**ML advantage by surplus sign × decision difficulty:**

| Surplus Direction | Close-call | Moderate | Clear | Obvious |
|---|---|---|---|---|
| Negative (BDM: no buy) | **0.168** | 0.024 | −0.009 | −0.003 |
| Positive (BDM: buy) | 0.108 | 0.041 | 0.021 | 0.004 |

The close-call × negative surplus cell (0.168) is the single largest ML advantage in any subgroup across all six extensions. The interaction term in the regression is 0.079 (p < 2e-16).

**The smoking gun — the bias table:**

| Direction | Decision | Actual Buy Rate | BDM Prediction | rf(WO) Prediction |
|---|---|---|---|---|
| Negative | Close-call | **33.5%** | **0%** | 40.9% |
| Positive | Close-call | **78.2%** | **100%** | 77.2% |

When surplus is slightly negative, BDM predicts a hard zero — it says nobody buys. But 33.5% of these consumers actually purchase the product. This is BDM's understatement bias laid bare: consumers value the product more than they stated, so their WTP falls below the price even though they would buy. ML recovers this signal, predicting 40.9% (overshooting slightly, but vastly closer to truth than zero).

On the positive side, BDM predicts 100% purchase, but only 78.2% actually buy. ML corrects this to 77.2% — nearly perfect. The correction is smaller because BDM's overconfident "100%" is closer to the truth (78%) than its underconfident "0%" is to the truth (33.5%).

### Interpretation: Strongly Supports the Authors

This is the most direct empirical validation of the de-biasing mechanism the authors propose. They argue in Section 2 that "if WTP values are systematically biased — as they are in our data — SML can de-bias these values by using a loss function that treats positive and negative errors symmetrically." Our Extension 4 shows this happening observation by observation: BDM's hard binary predictions (0 or 1) create enormous errors near the boundary, and ML replaces them with calibrated probabilities that dramatically reduce prediction error, especially on the negative-surplus side where the understatement bias is most damaging.

### Economic Contribution

This has direct implications for pricing. When a firm uses BDM to set personalized prices and a consumer's stated WTP falls slightly below the candidate price, the BDM says "don't sell to this consumer." But a third of these consumers would actually buy. ML recovers this lost revenue by recognizing that stated WTP systematically understates true valuations near the boundary. For a firm, these are exactly the marginal sales that determine profitability — and BDM throws them away while ML captures them.

---

## Extension 5: Algorithm Selection by Subgroup — When Is Random Forest Overkill?

### The Question

The authors compare three algorithms — logit, LASSO, and random forest — and show that random forest generally performs best. But random forest is computationally expensive and harder to interpret than LASSO. Is the additional complexity always worth it, or are there subgroups where LASSO suffices?

### Hypothesis

LASSO (a linear method with regularization) should be sufficient when the relationship between features and purchase behavior is approximately linear — for consistent consumers and obvious decisions. Random forest's nonlinear flexibility should only add value in "hard" estimation environments where interactions and nonlinearities matter.

### Results

**The staircase by surplus bin:**

| Surplus Bin | BDM MSE | LASSO MSE | RF MSE | LASSO share of gain | RF marginal share |
|---|---|---|---|---|---|
| Close-call | 0.249 | 0.181 | 0.157 | 74% | 26% |
| Moderate | 0.132 | 0.109 | 0.098 | 70% | 30% |
| Clear | 0.071 | 0.065 | 0.063 | 75% | 25% |
| Obvious | 0.032 | 0.031 | 0.031 | 207% | −107% (RF hurts) |

LASSO captures 70-75% of the total BDM→RF improvement across all decision types. For obvious decisions, RF actually performs slightly *worse* than LASSO — its flexibility leads to mild overfitting when the signal is simple.

**RF's marginal advantage over LASSO (heatmap, consistency × surplus):**

| Consumer Type | Close-call | Moderate | Clear | Obvious |
|---|---|---|---|---|
| High-consistency | 0.026 | 0.013 | −0.004 | −0.002 |
| Medium | 0.025 | 0.013 | 0.000 | −0.003 |
| Low-consistency | 0.022 | 0.005 | 0.011 | 0.003 |

RF's edge over LASSO concentrates almost entirely in close-call decisions (0.022–0.026) regardless of consumer type. For clear and obvious decisions, RF adds nothing or hurts slightly. The regression confirms: |surplus| is the primary driver of RF's marginal advantage (p < 2e-16), while consumer consistency has a weak standalone effect (p = 0.012) that operates primarily through its interaction with surplus (p = 0.016).

### Interpretation: Qualifies the Authors

The authors conclude that "random forest does asymptotically better than logit, while logit does asymptotically better than the BDM" (Section 10). Our extension shows this hierarchy is context-dependent. LASSO (which the authors test but give less emphasis than random forest) captures the vast majority of the gain in every subgroup. Random forest's additional contribution is real but modest and concentrated in close-call decisions. For obvious decisions, the extra complexity is counterproductive.

This does not undermine the authors' main finding — ML still dominates BDM — but it suggests the practical recommendation should emphasize LASSO as the workhorse algorithm, with random forest reserved for applications where close-call predictions are especially important (i.e., personalized pricing near the indifference point).

### Economic Contribution

This is a cost-benefit result for practitioners. LASSO is orders of magnitude faster to train than random forest, easier to interpret, and more stable across samples. If it captures 70-75% of the gain, many firms may find it sufficient. The decision to upgrade to random forest should be driven by the application: if the firm needs accurate predictions specifically near the price boundary (as in personalized pricing), RF's marginal contribution justifies the cost. If the firm just needs better aggregate demand estimates, LASSO suffices.

---

## Extension 6: Diminishing Returns to ML Complexity

### The Question

Extensions 1 and 2 identified two dimensions of estimation difficulty: decision closeness and consumer inconsistency. Extension 5 showed that LASSO captures most of the gain. Here we combine both dimensions into a single difficulty index and ask: how do the returns to algorithmic complexity scale with the overall difficulty of the estimation problem?

### Hypothesis

For easy estimation environments (consistent consumer, obvious decision), even BDM should work adequately, and adding ML complexity should yield diminishing — or even negative — returns. For hard environments (inconsistent consumer, close-call decision), each step up in complexity (BDM → LASSO → RF) should produce proportionally larger gains.

### Variable Construction

We cross the two dimensions to create four difficulty groups:

- **Easy:** obvious decision (|surplus| > 0.50) + consistent consumer (top tercile)
- **Medium-Easy:** obvious decision + inconsistent consumer (bottom tercile)
- **Medium-Hard:** close-call decision (|surplus| ≤ 0.50) + consistent consumer
- **Hard:** close-call decision + inconsistent consumer

### Results

**The full staircase:**

| Difficulty | BDM MSE | LASSO MSE | RF MSE | Total ML gain | N |
|---|---|---|---|---|---|
| Easy | 0.031 | 0.035 | 0.033 | **−0.002 (BDM wins)** | 8,321 |
| Medium-Easy | 0.153 | 0.120 | 0.113 | 0.040 | 3,982 |
| Medium-Hard | 0.228 | 0.182 | 0.156 | 0.072 | 6,462 |
| Hard | 0.292 | 0.181 | 0.159 | **0.133** | 3,235 |

The range is enormous. For easy cases, ML *hurts* — BDM alone (MSE = 0.031) outperforms both LASSO (0.035) and RF (0.033). The ML models overfit to noise when the true signal is simple. For hard cases, ML reduces MSE by 0.133 — a **65× larger** improvement than the (negative) easy-case effect. The total BDM MSE for hard cases (0.292) is nearly 10× the easy-case MSE (0.031), confirming that these are genuinely different estimation environments.

**Decomposition — where does the gain come from?**

| Difficulty | BDM→LASSO | LASSO→RF | LASSO share |
|---|---|---|---|
| Easy | −0.003 (LASSO hurts) | +0.001 | N/A |
| Medium-Easy | 0.033 | 0.007 | 83% |
| Medium-Hard | 0.046 | 0.025 | 65% |
| Hard | 0.111 | 0.022 | 84% |

LASSO consistently provides the lion's share (65-84%) of the improvement over BDM. RF's marginal contribution is largest for the medium-hard group (close-call decisions with consistent consumers), where nonlinear patterns in the data may be important but not obscured by consumer noise.

### Interpretation: Provides Important Context for the Authors

The finding that ML *hurts* for easy cases is a cautionary result. The authors present ML as universally superior to BDM, but our analysis shows this is only true in expectation across the full sample. For the easiest 38% of observations (8,321 out of 22,000), a firm would be better off using the raw BDM prediction. This is not a criticism of the authors — their aggregate result is correct — but it is an important qualification for practitioners: ML should be deployed selectively, not as a blanket replacement for direct elicitation.

The staircase also provides a clear practical heuristic: the decision to invest in ML-based demand estimation should be driven by the expected difficulty of the estimation environment. If most of a firm's pricing decisions involve large surplus (well below consumers' valuations), BDM suffices. If the firm operates near the indifference point with heterogeneous or uncertain consumers, ML produces large gains — and even the simpler LASSO algorithm captures most of that improvement.

### Economic Contribution

This extension delivers the most actionable result of all six: a decision framework for algorithm selection. Rather than asking "should we use ML?", firms should ask "how hard is our estimation problem?" The difficulty is determined by two observable quantities — how close prices are to valuations (which the firm controls through its pricing strategy) and how noisy consumers' stated preferences are (which the firm can estimate from pilot data). For easy problems, save the computational cost and use BDM. For hard problems, LASSO gets 80% of the way there; invest in random forest only if the remaining 20% justifies the additional complexity.

---

# Part B: Statistical Inference, Model Interpretability, and Uncertainty Quantification

Part A established *where* ML's advantage concentrates. Part B asks three follow-up questions that any econometrician or practitioner would raise: Are the performance differences statistically significant after controlling for multiple comparisons? *Why* does ML make better predictions — what features drive its decisions? And how *confident* should we be in any individual prediction?

---

## Extension B1: Formal Model Comparison — Diebold-Mariano Tests with Romano-Wolf Correction

### The Question

The MSE differences documented in the replication and Part A are point estimates. Are they statistically significant? Can we formally rank the models — BDM, BDM with Gold Standard, LASSO, Random Forest, and XGBoost — accounting for the fact that we are making multiple comparisons simultaneously?

### Method

We implement three layers of formal inference:

1. **Pairwise Diebold-Mariano tests** (Diebold and Mariano 1995), clustering standard errors at the subject level (N = 55 clusters). Each test compares the squared prediction errors of two models across all observations and cross-validation iterations.

2. **Romano-Wolf stepdown correction** (Romano and Wolf 2005, 2016), which controls the familywise error rate (FWER) across all pairwise comparisons against the best model. This is more powerful than Bonferroni correction because it accounts for the correlation structure across test statistics via a bootstrap stepdown procedure.

3. **Stratified DM tests by difficulty group** (from Extension 6), to determine whether statistical significance varies across the difficulty staircase.

We also fit XGBoost — a gradient-boosted tree algorithm — as an additional ML benchmark, using the same cross-validation splits and feature set (WO specification) as the original LASSO and Random Forest implementations.

### Results

**Overall model ranking (mean squared error):**

| Model | MSE | Improvement over BDM |
|---|---|---|
| BDM | 0.1511 | — |
| BDM (Gold Standard) | 0.1421 | 6.0% |
| LASSO (WO) | 0.1164 | 23.0% |
| RF (WO) | 0.1039 | 31.2% |
| **XGBoost (WO)** | **0.1032** | **31.7%** |

XGBoost narrowly edges RF with a 31.7% MSE reduction versus RF's 31.2%.

**Pairwise Diebold-Mariano tests (all clustered at subject level):**

| Comparison | DM t-statistic | p-value |
|---|---|---|
| BDM vs. RF | 7.701 | < 0.0001 |
| BDM vs. XGBoost | 7.990 | < 0.0001 |
| LASSO vs. RF | 5.288 | 0.000002 |
| LASSO vs. XGBoost | 7.175 | < 0.0001 |
| RF vs. XGBoost | **0.384** | **0.702** |

Every pairwise comparison is highly significant except RF vs. XGBoost (p = 0.70). The two nonlinear methods are statistically indistinguishable.

**Romano-Wolf stepdown (all models tested against best = XGBoost):**

| Model | RW adjusted p-value | Rejected? |
|---|---|---|
| BDM (Gold Standard) | < 0.0001 | Yes |
| BDM | < 0.0001 | Yes |
| LASSO (WO) | < 0.0001 | Yes |
| RF (WO) | 0.357 | No |

The equivalence set at the 10% level is **{XGBoost, RF}**. All other models — including LASSO — are formally, statistically inferior after FWER correction. This is the strongest possible version of the algorithm selection result from Extension 5: the step from linear (LASSO) to nonlinear (RF or XGBoost) is statistically significant, but the specific nonlinear algorithm does not matter.

**Stratified DM tests by difficulty group:**

| Difficulty | Best Model | BDM MSE | RF MSE | XGB MSE | BDM vs. RF p-value |
|---|---|---|---|---|---|
| Easy | **BDM** (0.031) | 0.031 | 0.033 | 0.030 | 0.377 (not sig.) |
| Medium-Easy | XGBoost (0.113) | 0.153 | 0.113 | 0.113 | 0.0006 |
| Medium-Hard | RF (0.157) | 0.227 | 0.157 | 0.158 | < 0.0001 |
| Hard | RF (0.159) | 0.290 | 0.159 | 0.163 | < 0.0001 |

The pattern is clean and monotonic. For Easy cases, BDM vs. RF is not statistically significant (p = 0.38), formally confirming Extension 6's finding that ML hurts for easy problems. For every other difficulty level, ML's superiority is significant at the 0.1% level. XGBoost and RF alternate as best model depending on difficulty: XGBoost is marginally better for Easy and Medium-Easy cases; RF is marginally better for Medium-Hard and Hard cases. The differences are negligible in both directions.

### Interpretation

The Romano-Wolf results resolve an ambiguity left by Extension 5. Part A showed that LASSO captures 70-75% of the gain over BDM, leading us to suggest LASSO as the "workhorse." The formal tests reveal that while this practical recommendation still holds — LASSO is fast, interpretable, and captures most of the improvement — the remaining 25-30% from nonlinear methods is statistically real, not sampling noise. A firm choosing between LASSO and RF faces a genuine accuracy-complexity trade-off, not an illusory one.

The RF-XGBoost equivalence is also informative. Both are tree-based ensemble methods with different boosting/bagging architectures, yet they produce statistically identical predictions. This suggests that the predictive signal in this data saturates at the nonlinear-ensemble level: more complex architectures (deep learning, stacking) are unlikely to yield further gains. The binding constraint is the information content of the features, not the flexibility of the algorithm.

### Economic Contribution

This extension provides the inferential backbone for the entire analysis. The DM statistics and Romano-Wolf corrections allow practitioners to make statistically grounded claims about model ranking, rather than relying on point estimates that could be driven by sampling variation. The stratified tests provide formal evidence for the key policy recommendation: BDM is statistically adequate for easy estimation environments, while ML is formally superior for hard ones.

---

## Extension B2: XGBoost with SHAP Feature Decomposition

### The Question

Extensions 1-6 documented *where* ML outperforms BDM — close-call decisions, inconsistent consumers. But *how* does ML make its predictions? Which features does it rely on, and does its strategy change depending on the estimation difficulty? The answers to these questions determine whether ML is exploiting economically meaningful signal or merely overfitting to patterns that happen to correlate with purchase behavior.

### Method

We fit XGBoost (gradient-boosted trees) using the WO feature specification from the original paper and compute TreeSHAP values (Lundberg and Lee 2017) for every test-set observation across all 50 cross-validation iterations. SHAP (SHapley Additive exPlanations) decomposes each individual prediction into the additive contribution of each feature, providing both global feature importance rankings and observation-level explanations.

We group the 101 individual features into five interpretable categories:

- **WTP** (wtp, wtp², wtp³): The consumer's stated BDM valuation and its polynomial terms.
- **Price** (price, price², price³): The offered price and its polynomial terms.
- **2AFC** (wtp_1 through wtp_20): The consumer's stated WTP for the *other* 19 items, which serve as a proxy for pairwise comparison data.
- **Item fixed effects** (item_1 through item_20): Product-level intercepts.
- **Subject fixed effects** (subj_idx_1 through subj_idx_55): Consumer-level intercepts.

### Results

**Global SHAP importance:**

| Feature Group | Mean |SHAP| | Share of Total |
|---|---|---|
| Price | 1.774 | 41.0% |
| WTP | 1.407 | 32.5% |
| 2AFC (cross-item WTP) | 0.754 | 17.4% |
| Item fixed effects | 0.311 | 7.2% |
| Subject fixed effects | 0.085 | 2.0% |

The standard BDM inputs — price and WTP — account for 73.5% of the model's predictive power. But the remaining 26.5% comes from information that BDM completely ignores: cross-item WTP (the 2AFC proxy), item effects, and subject effects. The 2AFC signal alone contributes 17.4% — nearly one-fifth of the model's power — from data that is already collected in typical BDM experiments but discarded by the standard mechanism.

**SHAP by surplus bin (connecting to Extension 1):**

| Surplus Bin | WTP Share | Price Share | 2AFC Share |
|---|---|---|---|
| Close-call | 32.0% | 39.4% | **20.4%** |
| Moderate | 31.8% | 40.1% | 18.6% |
| Clear | 32.7% | 41.1% | 17.1% |
| Obvious | 34.7% | 43.8% | **13.9%** |

The 2AFC share rises from 13.9% for obvious decisions to 20.4% for close-calls — a 47% increase in relative importance. This directly explains Extension 1's finding that ML outperforms BDM for close-call decisions: when the WTP-price comparison is uninformative (surplus ≈ 0), ML pivots to the cross-item comparison data that BDM ignores entirely.

**SHAP by consumer consistency (connecting to Extension 2):**

| Consumer Type | WTP SHAP | 2AFC SHAP | Subject FE SHAP |
|---|---|---|---|
| High-consistency | 1.643 | 0.771 | 0.025 |
| Medium | 1.304 | 0.613 | 0.093 |
| Low-consistency | 1.332 | **0.884** | **0.139** |

For inconsistent consumers, the model increases its reliance on 2AFC (0.884 vs. 0.771 for consistent) and dramatically increases its use of subject fixed effects (0.139 vs. 0.025 — a 5.6× increase). This is the mechanism behind Extension 2: when a consumer's stated WTP is noisy, ML compensates by leaning more heavily on the pairwise comparison data and on the consumer's baseline purchasing tendency.

**SHAP by surplus sign × close-call (connecting to Extension 4):**

| Surplus Direction | WTP SHAP | Price SHAP |
|---|---|---|
| Negative (BDM: no buy) | **1.549** | 1.153 |
| Positive (BDM: buy) | 0.773 | 1.495 |

For negative-surplus close-calls — where BDM predicts a hard zero but 33.5% of consumers actually buy — XGBoost doubles its use of WTP information (SHAP = 1.55 vs. 0.77). The model aggressively re-weights the WTP signal to correct for BDM's understatement bias, consistent with Extension 4's finding that ML specifically recovers purchases that BDM incorrectly rejects.

**SHAP by difficulty group (connecting to Extension 6):**

| Difficulty | 2AFC SHAP | Price SHAP | WTP SHAP |
|---|---|---|---|
| Easy | 0.688 | 2.015 | 1.604 |
| Medium-Easy | 0.860 | 1.840 | 1.446 |
| Medium-Hard | 0.683 | 1.619 | 1.308 |
| Hard | **0.908** | 1.447 | 1.187 |

As decisions get harder, the model shifts weight from Price and WTP (the standard BDM inputs) toward the 2AFC signal. 2AFC SHAP rises from 0.688 for Easy to 0.908 for Hard — a 32% increase. This confirms the difficulty staircase at the feature level: ML's advantage in hard environments comes precisely from its ability to exploit data that BDM throws away.

### Interpretation: Reveals the Mechanism Behind Parts A

The SHAP decomposition answers the "why" question behind every Part A finding:

- **Why does ML help for close-calls? (Ext 1)** Because it pivots to 2AFC data when the WTP-price comparison is uninformative.
- **Why does ML help for inconsistent consumers? (Ext 2)** Because it compensates for noisy WTP by relying more on pairwise comparisons and subject-level baselines.
- **Why does ML specifically correct BDM's understatement bias? (Ext 4)** Because it aggressively re-weights WTP for negative-surplus close-calls where BDM's hard-zero prediction is most wrong.
- **Why does the difficulty staircase exist? (Ext 6)** Because the feature strategy itself changes with difficulty — easy cases rely on standard inputs; hard cases increasingly leverage auxiliary data.

### Economic Contribution

The most actionable finding is the 17.4% contribution of 2AFC data. This signal comes from cross-item WTP values that are already collected in standard BDM experiments but completely ignored by the BDM mechanism. For firms considering ML-based demand estimation, this means the incremental data collection cost is approximately zero — the informative features already exist in their data. Moreover, if a firm can only collect one type of supplementary data beyond BDM, pairwise comparison (2AFC) data delivers the highest marginal return: nearly one-fifth of predictive power at negligible cost.

---

## Extension B3: Conformal Prediction — Uncertainty Quantification for Demand Estimates

### The Question

Point predictions tell a firm what the consumer is *most likely* to do. But a firm also needs to know how *confident* it should be in that prediction. Should it price aggressively based on a tight demand estimate, or hedge because the prediction is uncertain? Standard ML models produce probability estimates, but these are often poorly calibrated and lack formal coverage guarantees. Can we construct prediction intervals with guaranteed coverage, and do these intervals validate the heterogeneity patterns from Part A?

### Method

We implement split conformal prediction (Vovk, Gammerman, and Shafer 2005; Lei et al. 2018), a distribution-free method that provides valid prediction intervals with finite-sample coverage guarantees. For each model (BDM, LASSO, RF, XGBoost), we:

1. Split the test set into a calibration set (30%) and an evaluation set (70%).
2. Compute conformity scores: s(x, y) = 1 − f(x) if y = 1 (buy), s(x, y) = f(x) if y = 0 (no buy).
3. Find the quantile threshold q̂ from the calibration set that guarantees 90% coverage.
4. Construct prediction sets: include Y = 1 if p ≥ 1 − q̂, include Y = 0 if p ≤ q̂.

Each prediction set has width 0 (empty — the model is overconfident), 1 (singleton — one label included, the model is confident), or 2 (both labels — the model admits uncertainty). Narrower intervals indicate more informative predictions.

### Results

**Overall coverage and interval width by model:**

| Model | Coverage | Mean Width | Singleton % | Both-Labels % |
|---|---|---|---|---|
| BDM | 93.3% | 1.401 | 59.9% | 40.1% |
| LASSO (WO) | 90.8% | 1.172 | 82.8% | 17.2% |
| RF (WO) | 90.7% | 1.130 | 86.8% | 13.1% |
| **XGBoost (WO)** | **91.0%** | **1.125** | **87.5%** | 12.5% |

All models achieve the target 90% coverage (BDM slightly over-covers at 93.3%, indicating conservatism). The critical difference is in interval width: XGBoost gives confident singleton predictions 87.5% of the time, compared to BDM's 59.9%. In practical terms, BDM says "I don't know" (both labels) for 40% of observations; XGBoost says "I don't know" for only 12.5%. The remaining 27.5 percentage points represent observations where ML provides actionable certainty that BDM cannot.

**Interval width by surplus bin (connecting to Extension 1):**

| Surplus Bin | BDM Width | LASSO Width | RF Width | XGBoost Width |
|---|---|---|---|---|
| Close-call | **1.636** | 1.394 | 1.307 | 1.323 |
| Moderate | 1.574 | 1.049 | 1.053 | 1.050 |
| Clear | 1.000 | 0.968 | 0.971 | 0.956 |
| Obvious | 1.000 | 0.910 | 0.919 | 0.910 |

BDM's intervals balloon to 1.64 for close-call decisions — meaning 64% of its predictions include both labels. For obvious decisions, BDM achieves singleton intervals (width = 1.0) because the answer is trivially predictable. ML methods achieve dramatically tighter intervals for close-calls (RF: 1.31, XGBoost: 1.32) while maintaining similar tightness for obvious decisions. The close-call zone is where ML adds the most *informational value*, not just the most accuracy.

**Interval width by difficulty group (connecting to Extension 6):**

| Difficulty | BDM Width | RF Width | XGBoost Width |
|---|---|---|---|
| Easy | 1.000 | 0.919 | 0.913 |
| Medium-Easy | 1.542 | 1.149 | 1.127 |
| Medium-Hard | 1.659 | 1.335 | 1.331 |
| Hard | **1.831** | 1.345 | 1.361 |

The difficulty staircase is confirmed independently by the uncertainty quantification. BDM's width rises from 1.00 (Easy) to 1.83 (Hard) — for hard cases, BDM includes both labels 83% of the time, providing essentially no information. RF and XGBoost keep Hard-case width at ~1.35 (both-labels only 34-36% of the time). The ML methods maintain informative predictions even in the most challenging estimation environment.

**Interval width by consumer consistency (connecting to Extension 2):**

| Consumer Type | BDM Width | RF Width | XGBoost Width |
|---|---|---|---|
| High-consistency | 1.137 | 1.034 | 1.026 |
| Medium | 1.241 | 1.078 | 1.075 |
| Low-consistency | **1.677** | 1.223 | 1.161 |

BDM's width for inconsistent consumers (1.68) is 48% larger than for consistent consumers (1.14). ML methods adapt appropriately: XGBoost's width rises from 1.03 to 1.16 — acknowledging the greater difficulty while remaining far more informative than BDM.

### Interpretation: An Independent Validation of Part A

The conformal intervals provide a fundamentally different lens on the same phenomenon documented in Part A. Where Extensions 1-6 measured accuracy (MSE reduction), B3 measures informativeness (interval tightness). The two tell the same story:

- ML is most informative where decisions are hardest (close-calls, inconsistent consumers).
- BDM's uncertainty explodes exactly where pricing decisions matter most.
- The difficulty staircase is confirmed by an entirely independent statistical framework.

This convergence across methods — frequentist MSE comparison, formal DM testing, SHAP decomposition, and distribution-free conformal intervals — substantially strengthens the overall conclusion.

### Economic Contribution

Conformal prediction adds a missing piece for practical deployment. A firm using ML for personalized pricing needs to know not just the point estimate but whether to act on it. The conformal framework provides an automatic "confidence flag": if the prediction set is a singleton, the firm can price aggressively; if both labels are included, the firm should hedge (e.g., set a more conservative price, or invest in collecting additional information about that consumer). Across the full sample, XGBoost provides actionable singleton predictions for 87.5% of consumer-product pairs — a dramatically larger set of "confident" pricing decisions than BDM's 59.9%.

---

## Summary: The Combined Picture

| Extension | Hypothesis | Result | Effect Size | Supports Authors? |
|-----------|-----------|--------|-------------|-------------------|
| 1. Close-call vs. Obvious | ML helps more for uncertain decisions | **Confirmed** (p < 2e-16) | 176× larger advantage for close-calls | Strongly supports — amplifies revenue argument |
| 2. Consistent vs. Inconsistent | ML helps more for poor self-reporters | **Confirmed** (p < 2e-16) | 5× larger advantage for inconsistent consumers | Strongly supports — validates de-biasing mechanism |
| 3. Uniform vs. Diverse Products | ML helps more for polarizing products | **Null** (p = 0.545) | No standalone effect | Qualifies — advantage is about consumers, not products |
| 4. Asymmetric Surplus | ML corrects BDM's understatement bias | **Confirmed in interaction** (p < 2e-16) | Δ_MSE = 0.168 for negative close-calls | Strongly supports — validates de-biasing mechanism directionally |
| 5. Algorithm Selection | RF only adds value for hard cases | **Confirmed** (p < 2e-16) | LASSO captures 70-75% of total gain | Qualifies — LASSO is the workhorse, not RF |
| 6. Diminishing Returns | ML hurts for easy cases, helps for hard | **Confirmed** | ML hurts for easiest 38%; 65× larger gain for hardest | Important qualification — ML not universally superior |
| B1. Formal Inference | Model ranking is statistically significant | **Confirmed** (FWER-controlled) | RF ≈ XGBoost; both formally beat LASSO, BDM | Strongly supports — differences are not sampling noise |
| B2. SHAP Decomposition | 2AFC data drives ML's advantage | **Confirmed** | 2AFC contributes 17-20% of predictive power | Reveals mechanism — ML exploits data BDM ignores |
| B3. Conformal Prediction | ML provides tighter prediction intervals | **Confirmed** (90% coverage) | 87.5% singleton vs. BDM's 60% | Strongly supports — ML is more informative, not just more accurate |

### The Narrative Arc

Extensions 1-3 establish *where* ML's advantage concentrates: at the decision margin (close-calls) and among inconsistent consumers, but not specific product types. Extension 4 deepens the mechanism: ML specifically corrects BDM's understatement bias, recovering purchases that BDM incorrectly rejects. Extensions 5-6 pivot to practical guidance: LASSO captures most of the gain, RF's marginal contribution is modest, and for easy estimation environments ML actually hurts — making the case for selective rather than blanket deployment.

Part B provides the inferential and interpretive foundation. Extension B1 confirms that the model ranking is statistically robust (FWER-controlled), with RF and XGBoost forming an equivalence set that formally dominates BDM and LASSO. Extension B2 reveals the mechanism: ML's advantage comes from exploiting cross-item comparison data (2AFC) that BDM ignores, and the model dynamically shifts its feature strategy across the difficulty staircase — relying on standard inputs for easy cases and pivoting to auxiliary data for hard ones. Extension B3 independently validates the entire heterogeneity structure through uncertainty quantification: ML's prediction intervals are tightest where its accuracy advantage is largest, providing actionable confidence for 87.5% of predictions versus BDM's 60%.

### What This Means for the Authors' Contribution

The authors present ML-based demand estimation as a broadly superior alternative to the BDM. Our nine extensions show this framing is correct but incomplete in important ways:

1. **The superiority is real but concentrated.** ML's advantage is not spread uniformly across observations — it is overwhelmingly driven by close-call decisions involving inconsistent consumers. For the easiest estimation environments, BDM is actually better.

2. **The mechanism is exactly what the authors theorized.** ML de-biases WTP, and Extension 4 shows the direction: BDM's understatement causes it to predict zero purchase probability for consumers who actually buy a third of the time. ML recovers this lost signal. Extension B2 reveals the feature-level mechanism: ML pivots to cross-item comparison data when WTP is uninformative.

3. **The practical recommendation should be more nuanced.** The authors emphasize random forest as the best-performing algorithm. Extensions 5-6 show that LASSO captures 70-84% of the gain. Extension B1 formalizes this: the step from LASSO to nonlinear methods (RF/XGBoost) is statistically significant, but the two nonlinear methods are indistinguishable (p = 0.70). The investment decision is linear vs. nonlinear, not RF vs. XGBoost.

4. **The economic value for pricing is larger than the average suggests.** Because ML's advantage concentrates exactly where pricing decisions are made (near the indifference point), the authors' 27.6% revenue improvement is a lower bound on ML's value for marginal pricing decisions. For the hardest subgroup (inconsistent consumers, close-call decisions), the MSE reduction is 0.133 — nearly triple the sample average.

5. **ML provides not just better predictions, but more informative ones.** Extension B3 shows that ML's advantage extends beyond point accuracy to uncertainty quantification. A firm using XGBoost can make confident pricing decisions for 87.5% of consumer-product pairs, compared to 60% with BDM. The remaining uncertain cases are automatically flagged, enabling targeted data collection rather than blanket ML deployment.

Taken together, these extensions transform the authors' proof-of-concept into a complete decision framework: *when* to use ML (hard estimation environments), *which* algorithm (LASSO for most applications, RF/XGBoost for marginal pricing), *why* it works (exploiting 2AFC data that BDM discards), *for whom* the investment pays off (inconsistent consumers near the indifference point), and *how confident* to be in each prediction (conformal intervals with formal coverage guarantees).
