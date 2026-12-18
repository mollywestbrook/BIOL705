# covid contigency tables for Exam

#disease

nocase <- c(21712, 21558)
case <- c(8, 162)
contable <- cbind(nocase, case)
fisher.test(x = contable, alternative = "two.sided")

#severe disease

nocase <- c(21719, 21716)
case <- c(1, 4)
contable <- cbind(nocase, case)
fisher.test(x = contable, alternative = "two.sided")

#confidence interval

#cases first:

#original permutation:
#of the 43440, 21712 had VaxNoCase, 8 had VaxCase, 21558 had NoVaxNoCase and 162 had NoVaxCase
#original absolute risk: 0.000368 for vax and 0.00746 for novax

casecount <- c(rep("NoCase", 21712), rep("Case", 8), rep("NoCase", 21558), rep("Case", 162))
vaxcount <- c(rep("Vax", 21720), rep("NoVax", 21720))
originalsample <- cbind(casecount, vaxcount)
originalsample <- as.data.frame(originalsample)

casecount_bootstrap <- function(df) {
  random <- df
  random$vaxcount <- sample(random$vaxcount)
  case_vax <- sum(random$casecount == "Case" & random$vaxcount == "Vax")
  case_novax <- sum(random$casecount == "Case" & random$vaxcount == "NoVax")
  ar_vax <- case_vax/21720
  ar_novax <- case_novax/21720
  ar <- c(ar_vax, ar_novax)
  return(ar)
}

casecount_bootstrap(originalsample)

casecountbootstrap <- replicate(1000, casecount_bootstrap(originalsample))
casecountbootstrap <- t(casecountbootstrap)
casecountbootstrap <- as.data.frame(casecountbootstrap)
ar_vax_ci <- quantile(casecountbootstrap$V1, probs = c(0.025, 0.975))
ar_novax_ci <- quantile(casecountbootstrap$V2, probs = c(0.025, 0.975))

#severe cases:
#of the 43440, 21719 had VaxNoCase, 1 had VaxCase, 21716 had NoVaxNoCase and 4 had NoVaxCase
#original absolute risk: 1/21720 for vax and 0.00018 for novax

casecount <- c(rep("NoCase", 21719), rep("Case", 1), rep("NoCase", 21716), rep("Case", 4))
vaxcount <- c(rep("Vax", 21720), rep("NoVax", 21720))
originalsample <- cbind(casecount, vaxcount)
originalsample <- as.data.frame(originalsample)
