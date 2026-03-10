#' Parametric tests for multiple comparisons
#'
#' Unpaired ANOVA or t-test with post-hoc multiple comparisons
#' and boxplots with letters (using agricolae::LSD.test).
#' Mean values are added as diamond points.
#' 
#' @author François Gillet, 2021-08-22 (adapted to agricolae 1.3-5)
#' @param Y numeric response variable
#' @param X explanatory factor (group, treatment...) or a qualitative 
#' variable that can be converted to a factor
#' @param p.adj correction of p-values for multiple comparisons after ANOVA test
#' (default = none, bonferroni, holm...)
#' @param varwidth if TRUE, adapt boxplot width to relative group size
#' @param bcol fill colour(s) of boxplots
#' @param cexy expansion factor for axis titles and labels (see par())
#' @param main main title
#' @param xlab x-axis title (name of the explanatory factor X)
#' @param ylab y-axis title (name of the numeric response variable Y)
#' @param las orientation of axis labels (see par())
#' @return A summary table ($comparison) is printed and boxplots are drawn with result
#' of the test ($p.value) and, if it is significant, of post-hoc tests as letters
#' (in decreasing order).
#' @importFrom grDevices hcl.colors
#' @importFrom graphics boxplot mtext points
#' @importFrom stats anova aov median reshape sd t.test wilcox.test
#' @export
#' @examples
#' data(sweetpotato)
#' 
#' # Check ANOVA assumptions
#' shapiro.test(resid(aov(sweetpotato$yield ~ sweetpotato$virus)))
#' bartlett.test(sweetpotato$yield, sweetpotato$virus)
#' 
#' # Since assumptions are met, perform the paramtetric tests:
#' boxplert(
#'   sweetpotato$yield,
#'   sweetpotato$virus,
#'   p.adj = "holm",
#'   xlab = "virus",
#'   ylab = "yield",
#'   bcol = "orange")

boxplert <-
  function(Y,
           X,
           main = NULL,
           xlab = "X factor",
           ylab = "Y value",
           bcol = "bisque",
           p.adj = "none",
           cexy = 1,
           varwidth = TRUE,
           las = 1) {
    
    if (!is.factor(X)) {
      X <- as.factor(X)
    }
    aa <- levels(X)
    
    tt1 <- matrix(nrow = length(aa), ncol = 6)
    for (i in 1:length(aa)) {
      temp <- Y[X == aa[i]]
      tt1[i, 1] <- mean(temp, na.rm = TRUE)
      tt1[i, 2] <- sd(temp, na.rm = TRUE) / sqrt(length(temp))
      tt1[i, 3] <- sd(temp, na.rm = TRUE)
      tt1[i, 4] <- min(temp, na.rm = TRUE)
      tt1[i, 5] <- max(temp, na.rm = TRUE)
      tt1[i, 6] <- length(temp)
    }
    tt1 <- as.data.frame(tt1)
    row.names(tt1) <- aa
    colnames(tt1) <- c("mean", "se", "sd", "min", "max", "n")
    
    boxplot(
      Y ~ X,
      main = main,
      xlab = xlab,
      ylab = ylab,
      las = las,
      col = bcol,
      cex.axis = cexy,
      cex.lab = cexy,
      varwidth = varwidth)
    
    sig <- "ns"
    model <- aov(Y ~ X)
    
    pp <- anova(model)$Pr[1]
    comp <- LSD.test(model,
                     "X",
                     alpha = 0.05,
                     p.adj = p.adj,
                     group = TRUE)
    gror <- comp$groups[aa, ]
    tt1$group <- gror$groups
    # }
    
    if (pp <= 0.1)
      sig <- "."
    if (pp <= 0.05)
      sig <- "*"
    if (pp <= 0.01)
      sig <- "**"
    if (pp <= 0.001)
      sig <- "***"
    if (pp <= 0.0001)
      sig <- "****"
    mtext(
      sig,
      side = 3,
      line = 0.5,
      adj = 0,
      cex = 2,
      font = 1)
    
    if (pp <= 0.1) {
      mtext(
        tt1$group,
        side = 3,
        at = c(1:length(aa)),
        line = 0.5,
        cex = 1,
        font = 4
      )
    }
    
    points(
      c(1:length(aa)),
      tt1$mean,
      pch = 9,
      cex = 2
    )
    
    list(comparison = tt1, p.value = pp, p.adjust = p.adj)
  }
