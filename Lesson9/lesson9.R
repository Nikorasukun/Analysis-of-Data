# chi - squared test and Cramer's V ####

# two-way contingency table
table(chisqDataset$Education, chisqDataset$Product)

chisqDataset$Edu = factor(chisqDataset$Education)
str(chisqDataset)
chisqDataset$Edu = relevel(chisqDataset$Edu, ref = "High school")
table(chisqDataset$Edu)


counts = table(chisqDataset$Edu, chisqDataset$Product)


# some very useful functions
addmargins(counts) # adds the marginals to our table

prop.table(counts) # only works with a table
                   # creates the joint relative frequency table by default

prop.table(counts, margin=1) # if you put margin=1 you get row profiles, conditioned
                             # on the marginals, 45% of highschoolers choose prodouct A

prop.table(counts, margin=2) # if you put margin=2 you get column profiles, conditioned on the
                             # marginals, 45% of people who chose porduct A are highschoolers


# Chi-Square test
chisq.obj = chisq.test(counts) # df=4 because it's (3-1)*(3-1), #rowsx#cols
                               # Cramer's V = Tchuprov
                               # having p-val = 4*10^(-4) means the variables are dependant
                               # also having obsChi = 20 is very far from 1 can tell it
                               # very strong dependance among the units, now compute Tchuprov

chisq.obj$statistic # val of ChiObs
chisq.obj$parameter # dfs
chisq.obj$p.value # p-val

chisq.obj$expected # how the table will look under the assumption of independance
chisq.obj$observed # observed vals, original table


# Cramer's V / Tchuprov T ####
# just mapping these values between 0 and 1 so we can interpret them better
# tchuprov works only with square matrices, cramer's v with every dimension with a tweaked formula
# sqrt(x^2) / ( n * ( min(s-1, h-1) ) )

n = sum(counts) # total sample size
k = min( nrow(counts)-1, ncol(counts)-1)
V.Cramer = sqrt(as.numeric(chisq.obj$statistic) / ( n*k )) # V = 0 only for completely independance
                                                           # V = 1 only for completely dependance
# in this case we have 18.37% dependance in our data


# manual version of chi-squared calculations

O = counts # O for observed

row.tot = rowSums(O) # row marginals (regarding people)
col.tot = colSums(O) # col marginals (regarding product)

N = sum(O) #total sample size

# expected freq
outer(row.tot, col.tot, "*") / N # first method
row.tot%*%t(col.tot) / N         # second method
E = outer(row.tot, col.tot, "*") / N


# cell-by-cell contributions

contrib = (O-E)^2 / E # weighted importance in contribution to the final chi-square
X2.manual = sum(contrib) # chisqrobs
df.manual = (nrow(O)-1) * (ncol(O)-1) #dfs
pchisq(X2.manual, df = df.manual, lower.tail = FALSE) # p-value










