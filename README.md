Developed as part of the Quantitative Finance course at the University of Rome Tor Vergata, this project focused on advanced volatility analysis and financial risk forecasting for a portfolio 
comprising Prysmian, Generali, and Recordati stocks. The core objective of the research was to rigorously compare the predictive capabilities of various GARCH-family specifications against the 
RiskMetrics market benchmark ($\lambda=0.06$). By implementing GARCH(1,1) and GJR-GARCH(1,1) models in R—incorporating both Gaussian and Student’s $t$ distributions—it was possible to accurately 
capture typical stylized facts of financial returns, such as volatility clustering, leverage effects, and leptokurtosis.The forecasting methodology employed a rolling window approach based on a 
moving window of 3,000 observations, utilizing a monthly parameter refitting strategy to dynamically reflect market evolutions. Validation of the 5% Value at Risk (VaR) forecasts was conducted 
through violation tests (Hit Tests) and the application of an asymmetric loss function designed to penalize risk underestimation. To ensure statistical rigor, the Diebold-Mariano test with HAC 
(Newey-West) correction was utilized to identify where GARCH specifications significantly outperformed the benchmark. Empirical results highlighted that complex models such as the tGARCH and 
tGJR-GARCH offer superior precision in tail risk management, demonstrating—specifically in the cases of Generali (p-value 0.0931) and Recordati—the critical importance of correctly modeling fat tails 
and distributional asymmetries for accurate portfolio risk quantification.
