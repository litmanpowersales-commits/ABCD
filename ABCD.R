# Design of Experiments Practicals

############################################################
# PRACTICAL 1: HADAMARD MATRICES
############################################################

# Aim: To study the construction and properties of Hadamard matrices using R.
# Problem: Given the Hadamard matrix of order two (make matrix), construct the
# Hadamard matrix of order 4,8,16,32 using the Kronecker product of matrices.
# Also verify these matrices are row orthogonal.
# THEORY:
# A Hadamard matrix is a square matrix containing only +1 and -1, with all its
# rows mutually orthogonal.
# The Hadamard matrix of order 2 is:
#  | [,1] | [,2]
# [1,] | 1 | 1
# [2,] | 1 | -1

# Using the Kronecker product, higher-order Hadamard matrices are constructed
# as follows:
# H_(2n) = H_(2)  (x)  H_(n)
# VERIFICATION:
# The rows are orthogonal if the dot product of any two different rows is
# zero.
# For a Hadamard matrix of order (n):
# H_(n)H_(n)^(T) = nI_(n)
# SYNTAX AND PURPOSE:
# Function / Operator | Purpose
# matrix() | Creates a matrix
# kronecker() | Computes the Kronecker product
# %*% | Performs matrix multiplication
# t() | Finds the transpose of a matrix
# diag() | Creates an identity matrix
# all() | Checks whether all conditions are TRUE

# R CODE:
#Define H2
H2<-matrix(c(1,1,1,-1),nrow=2,byrow=TRUE)
H2

#Define H4
H4=kronecker(H2,H2)
H4

#Define H8
H8=kronecker(H2,H4)
H8

#Define H16
H16=kronecker(H4,H4)
H16


#Define H32
H32=kronecker(H4,H8)
H32



#verification of H4
P4 <- H4 %*% t(H4)
P4

if(all(P4 == 4 * diag(4))){
  print("Rows of H4 are orthogonal")
}
#verification of H8, H16, H32
Hlist <- list(H8, H16, H32)
nlist <- c(8, 16, 32)

for(i in 1:length(Hlist)){
  H <- Hlist[[i]]
  n <- nlist[i]
  P <- H %*% t(H)
  if(all(P == n * diag(n))){
    print(paste("Rows of H", n, "are orthogonal", sep = ""))
  }
}
# RESULTS:
# 1. The Hadamard matrices H4, H8, H16 and H32 were successfully constructed
# using the Kronecker product.
# 2. The rows of H2, H4, H8, H16 and H32 were successfully verified to be
# orthogonal.
# 3. Thus, the required Hadamard matrices were constructed successfully and
# their row orthogonality was verified.
# Handwritten signature: [UNCLEAR IN ORIGINAL].


############################################################
# PRACTICAL 2: PRIMITIVE ROOT OF GF(11)
############################################################

# PROBLEM:
# Find the primitive root of GF(11) and generate the elements.
# AIM
# To find a primitive root of GF(11) and generate all the non-zero elements of
# the field using powers of the primitive root in R.
# THEORY
# 1. Galois Field (GF)
# A Galois Field, denoted by GF(p), is a finite field containing exactly p
# elements, where p is a prime number.
# For
# GF(11)
# the elements are
# {0,1,2,3,4,5,6,7,8,9,10}
# The non-zero elements form a multiplicative group of order 10.
# 2. Primitive Root
# A primitive root of GF(p) is an element whose successive powers generate
# every non-zero element of the field exactly once before repeating.
# If g is a primitive root, then
# g^(1), g^(2), ..., g^(p-1) (mod p)
# produce all non-zero elements of the field.
# 3. Modular Arithmetic
# All calculations are performed modulo 11.
# For any integer a,
# a [UNCLEAR IN ORIGINAL] 11
# gives the remainder after division by 11.
# 4. R Functions Used
# for
# Used for iteration.
# c()
# Creates a vector.
# length()
# Returns the number of elements in a vector.
# unique()
# Returns only distinct values of a vector.
# %%
# Returns the remainder after division (modulus operator).
# R CODE:
#----PROBLEM 2----

# Primitive root of GF(11)
p <- 11
for(g in 2:(p-1))
{
  x <- c()
  for(i in 1:(p-1))
  {
    x[i] <- (g^i) %% p
  }
  if(length(unique(x)) == (p-1))
  {
    cat("Primitive Root =", g, "\n")
    cat("Generated Elements:\n")
    print(x)
    break
  }
}
# RESULT:
# Primitive root obtained:
# Primitive Root = 2
# CONCLUSION:
# The primitive root of GF(11) was successfully determined as 2. By taking
# successive powers of 2 modulo 11, all ten non-zero elements of the field
# were generated exactly once. This confirms that 2 is a primitive root of
# GF(11) and generates the multiplicative group of the field.
# Handwritten signature: [UNCLEAR IN ORIGINAL].


############################################################
# PRACTICAL 3: ORTHOGONAL ARRAYS FROM HADAMARD MATRICES
############################################################

# Objective: To construct the following two-level orthogonal arrays using a
# Hadamard matrix of order 8:
# 1. A = OA (8,7,2,2)
# 2. B = OA (16,7,2,3)
# Problem Statement: Construct: (a) A=OA(8,7,2,2) and (b) B=OA(16,8,2,3) using
# Hadamard matrix of order 8.
# Theory: For this practical, the Hadamard matrix of order 8 is constructed
# from the Hadamard matrix of order 2 using the Kronecker product:
#  | [,1] | [,2]
# [1,] | 1 | 1
# [2,] | 1 | -1

# H_(4) = H_(2)  (x)  H_(2)
# H_(8) = H_(4)  (x)  H_(2)
# To obtain a two-level orthogonal array from H_(8) the first column is
# deleted and the remaining entries are converted from +1,-1 to 1,0
# respectively. This gives an orthogonal array with 8 runs and 7 factors:
# OA(8,7,2,2)
# For obtaining OA(16,8,2,3), the foldover of H8 is used. The foldover is
# formed by placing H_(8) and -H_(8) one below the other:
# H_(16) = [[ H_(8) | -H_(8) ]]
# After replacing [UNCLEAR IN ORIGINAL] by [UNCLEAR IN ORIGINAL], the
# resulting matrix gives: OA(16,8,2,3). Thus, Hadamard matrices provide a
# systematic method for constructing two-level orthogonal arrays.
# R CODE (PART A):
#PART A
#Construction of H2
H2=matrix(c(1, 1,
            1, -1), nrow=2,ncol=2, byrow=TRUE)
#Construction of H8
H4=kronecker(H2,H2)
H8=kronecker(H4,H2)
#Construction of A= OA(8,7,2,2)
#remove first column
H8_trimmed = H8[,-1]
#replace -1 with 0
OA_A= replace(H8_trimmed, H8_trimmed==-1,0)
cat("The required Orthogonal Array A = OA(8,7,2,2) is given by:\n")
print(OA_A)

# R CODE (PART B):
#PART B
#foldover [H8 -H8] and replace -1 by 0
H16_fo=rbind(H8,-H8)
OA_B=replace(H16_fo, H16_fo==-1,0)
cat("The required Orthogonal Array B = OA(16,8,2,3) is given by:\n")
print(OA_B)

# RESULT:
# The required arrays were successfully constructed.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 25/08/2026.


############################################################
# PRACTICAL 4: FOLDOVER ORTHOGONAL ARRAYS
############################################################

# Aim: Construct the orthogonal array using foldover technique.
# Problem: Given OA(8,7,2,2), construct OA(16,8,2,3) using foldover technique.
# THEORY:
# The foldover technique is used to construct a higher-strength orthogonal
# array from an existing orthogonal array.
# Suppose A is an OA(8,7,2,2). Since the array has two levels 0 and 1, its
# foldover or complement is obtained by interchanging 0 and 1.
# Thus,
# A* = 1 - A.
# The foldover array is constructed as:
# B = [[ A, 0 | 1 - A, 1 ]]
# The original array A has 8 rows and 7 columns. Its complement 1-A also has 8
# rows and 7 columns. A new eighth column is added, containing 0 for the
# original array and 1 for the foldover array.
# Therefore:
# Number of rows = 8 + 8 = 16
# Number of columns = 7 + 1 = 8
# The resulting array is an OA(16,8,2,3).
# For an OA(16,8,2,3), every three columns must contain all 2^(3) = 8 possible
# combinations equally often.
# Since there are 16 runs, each combination occurs 16/8 = 2 times.
# METHODOLOGY:
# The foldover is obtained by replacing every 0 by 1 and every 1 by 0 using
# 1-A. The original array and its foldover are then combined using rbind(). A
# new column is added using cbind(), with 0 for the original array and 1 for
# the foldover. The resulting matrix is the required OA(16,8,2,3).
# R CODE:
# Construct OA8 from the order-8 Hadamard matrix.
H2 <- matrix(c(1, 1, 1, -1), nrow = 2, byrow = TRUE)
H4 <- kronecker(H2, H2)
H8 <- kronecker(H4, H2)
OA8 <- H8[, -1]
OA8[OA8 == -1] <- 0

#Given
A=OA8
# REPLACING 1 TO 0 AND 0 TO 1
A_fold= 1-OA8
A_fold

#Combining rows and columns
C8 = cbind(rep(0,8),rep(1,8))
B=rbind(cbind(A,C8[1:8]),cbind(A_fold,C8[9:16]))
B

# RESULT:
# Orthogonal array B = OA(16,8,2,3) are successfully constructed using
# OA(8,7,2,2) and foldover technique
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 25/08/2026.
# Name : AYUSH CHAUDHARY


############################################################
# PRACTICAL 5: ARITHMETIC IN GF(11)
############################################################

# Aim: To construct the addition and multiplication tables of GF(11) using R
# programming.
# Problem: Given the GF(11) construct the addition and multiplication tables
# of GF(11).
# THEORY:
# A Galois Field (GF) is a finite set of elements in which addition,
# subtraction, multiplication, and division (except division by zero) are
# defined and the results always remain within the same set.
# For this practical, we consider GF(11). Since 11 is a prime number, the
# elements of GF(11) are:
# GF(11) = {0,1,2,3,4,5,6,7,8,9,10}
# All arithmetic operations in GF(11) are performed modulo 11. Therefore,
# whenever the result of an operation is greater than or equal to 11, the
# remainder after division by 11 is taken.
# For addition, the operation is:
# (a + b) (mod 11)
# For multiplication, the operation is:
# (a * b) (mod 11)
# For example,
# 8 + 9 = 17  ==  6 (mod 11)
# and
# 8 * 9 = 72  ==  6 (mod 11)
# Thus, the addition table and multiplication table of GF(11) contain the
# results of these operations for every possible pair of elements from 0 to
# 10.
# The tables are represented as 11 * 11 matrices, where the rows and columns
# correspond to the elements of GF(11). Each cell contains the result of the
# corresponding operation modulo 11. These tables demonstrate the closure
# property of GF(11), because every result is again an element of GF(11).
# R CODE:
# Elements of GF(11)
R <- c(0,1,2,3,4,5,6,7,8,9,10)
# Addition Table
Add <- matrix(0, nrow = 11, ncol = 11)
for(i in 1:11) {
  for(j in 1:11) {
    Add[i, j] <- (R[i] + R[j]) %% 11
  }
}
rownames(Add) <- R
cat("Addition Table of GF(11):\n\n")
print(Add)

# Multiplication Table
Mul <- matrix(0, nrow = 11, ncol = 11)
for(i in 1:11) {
  for(j in 1:11) {
    Mul[i, j] <- (R[i] * R[j]) %% 11
  }
}
rownames(Mul) <- R
cat("Multiplication Table of GF(11):\n\n")
print(Mul)

# RESULT:
# The addition and multiplication tables of GF(11) were successfully
# constructed using R programming. The operations were performed modulo 11,
# and all the resulting elements belong to GF(11).
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 25/08/2026.


############################################################
# PRACTICAL 6: MUTUALLY ORTHOGONAL LATIN SQUARES
############################################################

# Aim: To construct a complete set of MOLS of size 5.
# THEORY
# Latin Square:
# A Latin square of order n is an n * n array containing n symbols such that
# every symbol occurs exactly once in each row and exactly once in each
# column.
# Orthogonal Latin Square:
# Two Latin squares of the same order are said to be orthogonal if, when they
# are superimposed, each ordered pair of symbols occurs exactly once.
# For two Latin squares of order 5, there are
# 5^(2) = 25
# possible ordered pairs. Therefore, two Latin squares are orthogonal if all
# 25 ordered pairs occur exactly once.
# Mutually Orthogonal Latin Squares (MOLS):
# A set of Latin squares is called mutually orthogonal if every pair of Latin
# squares in the set is orthogonal.
# For a prime p, a complete set of MOLS contains
# p - 1
# mutually orthogonal Latin squares. Therefore, for n = 5, a complete set
# contains
# 5 - 1 = 4
# mutually orthogonal Latin squares.
# Hence, the objective is to construct
# 4 MOLS of order 5
# Construction using GF(5):
# The elements of GF(5) are arranged in the order determined by the primitive
# element r = 2:
# 1,2,4,3.
# Including zero, the required ordering is
# 0,1,2,4,3
# This ordering is used for both the rows and columns of the addition table of
# GF(5).
# Addition in GF(5) is performed modulo 5. Thus, the entries of the addition
# table are calculated as
# A_(ij) = (GF5_(i) + GF5_(j)) (mod 5).
# The resulting addition table forms the first Latin square L_(1).
# Construction of the Complete Set:
# The remaining Latin squares are obtained by cyclically rearranging the rows
# of the first Latin square while retaining the same column order.
# The row arrangements used are
# L_(1): (1,2,3,4,5),
# L_(2): (1,3,4,5,2),
# L_(3): (1,4,5,2,3),
# Thus,
# L_(4): (1,5,2,3,4).
# Then,
# L_(1) = A[1,2,3,4,5],
# L_(2) = A[1,3,4,5,2],
# L_(3) = A[1,4,5,2,3],
# L_(4) = A[1,5,2,3,4].
# Each resulting array is a Latin square of order 5. The four Latin squares
# form the required complete set of MOLS, in which every pair of Latin squares
# is mutually orthogonal.
# R CODE:
# Practical-6.R
s <- 5
# Find the primitive root
for (r in 2:(s-1))
{
  A <- c()
  for(i in 1:(s-1))
  {
    A <- c(A, (r^i) %% s)
  }
  if(length(unique(A)) == (s-1))
  {
    cat("Primitive Root =", r, "\n")
    break
  }
}
# Generate elements of GF(5)
GF5 <- numeric(s)
GF5[1] <- 0
GF5[2] <- 1
for(i in 1:(s-2))
{
  GF5[i+2] <- (r^i) %% s
}
cat("Elements of GF(5):\n")
print(GF5)
# Addition
A <- matrix(0, nrow = 5, ncol = 5)
for(i in 1:5)
{
  for(j in 1:5)
  {
    A[i,j] <- (GF5[i] + GF5[j]) %% s
  }
}
print(A)

# First Latin Square
L1 <- A[c(1,2,3,4,5),]
# Second Latin Square
L2 <- A[c(1,3,5,2,4),]
# Third Latin Square
L3 <- A[c(1,4,2,5,3),]
# Fourth Latin Square
L4 <- A[c(1,5,4,3,2),]
# Display the Latin squares
cat("Latin Square 1:\n")
L1

cat("\nLatin Square 2:\n")
L2

cat("\nLatin Square 3:\n")
L3

cat("\nLatin Square 4:\n")
L4

# RESULTS AND CONCLUSION:
# 1. The elements of GF(5) were arranged in the order 0,1,2,4,3 using the
# primitive element r = 2.
# 2. The addition table of GF(5) was successfully constructed using this
# specific ordering and was taken as the first Latin square.
# 3. The four additional Latin squares were obtained by cyclically rearranging
# the rows of the first Latin square.
# 4. The four Latin squares constitute a complete set of mutually orthogonal
# Latin squares of order 5.
# 5. Thus, a complete set of
# 5 - 1 = 4
# MOLS of size 5 was successfully constructed.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 25/08/2026.


############################################################
# PRACTICAL 7: HADAMARD MATRIX OF ORDER 12
############################################################

# AIM
# To construct a Hadamard matrix of order 12 using the elements of GF(11) and
# verify that the constructed matrix satisfies the Hadamard matrix property.
# THEORY
# The finite field GF(11) consists of the elements
# GF(11) = {0,1,2,3,4,5,6,7,8,9,10}.
# We use the difference set
# S_(0) = {1,4,5,9,3}.
# The cyclic shifts of S_(0) are obtained using addition modulo 11:
# S_(i) = (S_(0) + i) (mod 11).
# Using these cyclic sets, we construct an 11 * 11 matrix A = (a_(ij)), where
# a_(ij) = {1, if j  in  S_(i); -1, otherwise}.
# The matrix A has the property
# AA^(T) = 11I_(11) + J_(11),
# where I_(11) is the identity matrix and J_(11) is the all-one matrix.
# Now, by bordering A with a row and column of 1's, we obtain
# H = [[ 1, 1^(T) | 1, A ]].
# Therefore,
# HH^(T) = 12I_(12).
# A matrix whose entries are +1 and -1 and which satisfies
# HH^(T) = nI_(n)
# is called a Hadamard matrix of order n.
# Hence, the constructed matrix H is a Hadamard matrix of order 12.
# R CODE:
# Construction of Hadamard Matrix of Order 12 Using elements of GF(11)
# GF(11) elements
w<-11
R <- c(0,1,2,4,8,5,10,9,7,3,6)
# Difference set in GF(11)
S0 <- c(1, 4, 5, 9, 3)
# Construct cyclic shifts of S0
S <- list()
for (i in 1:w) {
  S[[i]] <- (S0 + R[i]) %% w
}
print("difference sets:")
print(S)
# Construction of matrix A
A <- matrix(0, nrow = w, ncol = w)
for (i in 1:w) {
  for (j in 1:w) {
    if (R[j] %in% S[[i]]) {
      A[i, j] <- 1
    } else {
      A[i, j] <- -1
    }
  }
}
print("Matrix A:")
print(A)

# Construction of Hadamard matrix H
# First row and first column consisting of 1's
H <- rbind(
  c(1, rep(1, w)),
  cbind(rep(1, w), A)
)
print("Hadamard Matrix H:")
print(H)

#VERIFICATION OF HADAMARD MATRIX H
# Calculate H %*% transpose(H)
HTH <- H %*% t(H)
print("H %*% t(H):")
print(HTH)

# Required matrix is 12 * I12
required <- 12 * diag(12)
print("12 * I12:")
print(required)

# Check Hadamard matrix property
Expected <- 12 * diag(12)
print("Expected 12I:")
print(Expected)

if (all(HTH == Expected)) {
  print("H is a Hadamard matrix of order 12.")
} else {
  print("H is NOT a Hadamard matrix.")
}
# RESULT
# The Hadamard matrix H of order 12 was successfully constructed using the
# elements of GF(11) and the difference set
# S_(0) = {1,4,5,9,3}.
# On verification, the R program gives
# HH^(T) = 12I_(12).
# Therefore, the constructed 12 * 12 matrix is a Hadamard matrix of order 12.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 01/09/2026.
# Name : AYUSH CHAUDHARY


############################################################
# PRACTICAL 8: ORTHOGONAL ARRAYS FROM LATIN SQUARES
############################################################

# AIM:
# To construct an orthogonal array OA(25, 6, 5, 2) using mutually orthogonal
# Latin squares of order 5 in R.
# PROBLEM:
# Construct OA(25, 6, 5, 2) using the MOLS of order 5 using R.
# THEORY:
# An Orthogonal Array (OA) is a matrix used in experimental design in which
# the levels of any selected set of columns occur in a balanced and systematic
# manner.
# An orthogonal array is denoted by
# OA(N, k, s, t),
# where:
# - N = number of runs (rows),
# - k = number of factors (columns),
# - s = number of levels for each factor,
# - t = strength of the array.
# # Mutually Orthogonal Latin Squares
# A Latin square of order s is an s * s array containing s symbols such that
# every symbol occurs exactly once in each row and each column.
# Two Latin squares are orthogonal if, when they are superimposed, every
# possible ordered pair of symbols occurs exactly once.
# For a prime order s = 5, there exist
# s - 1 = 4
# mutually orthogonal Latin squares.
# These four MOLS can be obtained from operations in the finite field
# GF(5) = {0,1,2,3,4}.
# The addition operation is performed modulo 5:
# a + b (mod 5).
# The resulting Latin squares are then combined with row and column/block
# indices to obtain the required six-column orthogonal array.
# For an OA(25, 6, 5, 2), the construction follows:
# 4 MOLS + 2 indexing columns = 6 columns.
# Thus,
# 5^(2) = 25 runs, (5 - 1) + 2 = 6 columns.
# R CODE:
# GF(5) = {0,1,2,3,4}
# Addition table for GF(5)
R = c(0,1,2,4,3)
Add = matrix(0, nrow=5, ncol=5)
for(i in 1:5){
  for(j in 1:5){
    Add[i,j] = (R[i] + R[j]) %% 5
  }
}
Add

# Compute 4 MOLS of order 5
s = 5
MOLS = list()
L1 = Add
MOLS[[1]] = Add
repeat{
  L = L1
  for(i in 3:s){
    L[(i-1),] = L1[i,]
  }
  L[s,] = L1[2,]
  MOLS[[length(MOLS)+1]] = L
  L1 = L
  if(length(MOLS) == s-1){
    break
  }
}
MOLS




# Construction of OA using MOLS
OA1 = matrix(0, nrow=5, ncol=5*4)
for(j in 1:5){
  OA1[,(4*(j-1)+1):(4*j)] =
    cbind(MOLS[[1]][,j],
          MOLS[[2]][,j],
          MOLS[[3]][,j],
          MOLS[[4]][,j])
}
# Prefix and postfix
OA2 = cbind(
  c(0,1,2,3,4), OA1[,1:4], rep(0,5),
  c(0,1,2,3,4), OA1[,5:8], rep(1,5),
  c(0,1,2,3,4), OA1[,9:12], rep(2,5),
  c(0,1,2,3,4), OA1[,13:16], rep(3,5),
  c(0,1,2,3,4), OA1[,17:20], rep(4,5)
)
# Final OA
Final_OA = matrix(t(OA2), nrow=25, ncol=6, byrow=TRUE)
Final_OA

# RESULTS:
# An orthogonal array with 25 runs, 6 factors, and 5 levels per factor was
# successfully constructed using four mutually orthogonal Latin squares of
# order 5 in R. The resulting design satisfies the required strength of 2,
# ensuring that every pair of factor levels occurs exactly once.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 15/09/2026.


############################################################
# PRACTICAL 9: BOSE-BUSH CONSTRUCTION I
############################################################

# AIM:
# To construct the orthogonal arrays OA(9,4,3,2) and OA(27,4,3,3) using the
# Bose and Bush lemma (Construction I).
# PROBLEM:
# Construct OA(9,4,3,2) and OA(27,4,3,3) using Bose and Bush's Construction I.
# THEORY:
# An Orthogonal Array (OA) is a matrix in which, for any selected set of
# columns, all possible combinations of symbols occur with equal frequency.
# Bose and Bush Lemma
# Let C be an r * n matrix with elements from the finite field GF(m). If every
# r * g submatrix of C has rank g, then an orthogonal array
# OA(m^(r), n, m, g)
# can be constructed.
# Let
# xi = (xi_(1), xi_(2), ..., xi_(r))^(T)
# be a typical r * 1 vector whose entries belong to GF(m). All the m^(r)
# possible values of xi are listed as rows to form an m^(r) * r matrix G.
# The required orthogonal array is obtained by multiplying G and C, with all
# arithmetic performed in GF(m):
# A = GC (mod m).
# Different choices of C lead to different constructions of orthogonal arrays.
# Bose and Bush Construction I
# Let m >= 2 be a prime or a prime power and let g be an integer such that
# 0 < g <= m.
# In Construction I, choose
# r = g, n = m + 1.
# Let
# R_(0), R_(1), ..., R_(m-1)
# be the elements of GF(m). The matrix C is constructed as
# C_(g*(m+1)) = [[ R_(1), R_(1), R_(1), ..., R_(1), R_(0) | R_(0), R_(1), R_(2), ..., R_(m-1), R_(0) | R_(0)^(2), R_(1)^(2), R_(2)^(2), ..., R_(m-1)^(2), R_(0) | ..., ..., ..., ..., ..., ... | R_(0)^(g-1), R_(1)^(g-1), R_(2)^(g-1), ..., R_(m-1)^(g-1), R_(1) ]].
# The first row consists of R_(1) repeated m times followed by R_(0). Each
# succeeding row contains successive powers of the elements of GF(m). The last
# column contains R_(0), except for the last row, where it contains R_(1).
# Next, all m^(r) possible r-tuples from GF(m) are arranged as the rows of G.
# The orthogonal array is then obtained using
# OA(m^(r), m, +, 1mg) = GC (mod m).
# For this practical, m = 3. The construction is applied for g = 2 to obtain
# OA(9,4,3,2), and for g = 3 to obtain OA(27,4,3,3).
# R CODE:
m <- 3
g <- 2
r <- g
n <- m + 1
# Elements of GF(3)
R <- c(0,1,2)
# Construction of G matrix: all m^r vectors of GF(m), one below another
G <- matrix(c(rep(c(0,1,2),3),
              rep(0,3), rep(1,3), rep(2,3)),
            nrow = m^r, ncol = r, byrow = FALSE)
cat("G matrix (Construction 1, for OA(9,4,3,2)):\n")
print(G)

# Construction of C matrix (Construction I)
C <- matrix(0, nrow = r, ncol = n)
C[1, 1:(n-1)] <- rep(R[2], (n-1))
C[1:(r-1), n] <- rep(R[1], (r-1))
C[r, n] <- R[2]
for(i in 2:r) {
  for(j in 1:(n-1)) {
    C[i,j] <- (R[j]^(i-1)) %% m
  }
}
cat("\nC matrix (Construction 1, for OA(9,4,3,2)):\n")
print(C)

# OA(9,4,3,2) = G %*% C mod m
OA1 <- (G %*% C) %% m
cat("\nOA(9,4,3,2):\n")
print(OA1)

m <- 3
g <- 3
r <- g
n <- m + 1
R <- c(0,1,2)
# Construction of G matrix: all m^r vectors of GF(m), one below another
G <- matrix(c(rep(c(0,1,2), 9),
              rep(c(rep(0,3), rep(1,3), rep(2,3)), 3),
              rep(c(rep(0,9), rep(1,9), rep(2,9)), 1)),
            nrow = m^r, ncol = r, byrow = FALSE)
cat("\nG matrix (Construction 2, for OA(27,4,3,3)):\n")
print(G)

# Construction of C matrix (Construction I)
C <- matrix(0, nrow = r, ncol = n)
C[1, 1:(n-1)] <- rep(R[2], (n-1))
C[1:(r-1), n] <- rep(R[1], (r-1))
C[r, n] <- R[2]
for(i in 2:r) {
  for(j in 1:(n-1)) {
    C[i,j] <- (R[j]^(i-1)) %% m
  }
}
cat("\nC matrix (Construction 2, for OA(27,4,3,3)):\n")
print(C)

# OA(27,4,3,3) = G %*% C mod m
OA2 <- (G %*% C) %% m
cat("\nOA(27,4,3,3):\n")
print(OA2)

# RESULTS:
# The orthogonal arrays were successfully constructed using Bose and Bush
# Construction I in R.
# 1. For m = 3, g = 2, the construction gives
# OA(9,4,3,2)
# with 9 runs, 4 columns, 3 symbols, and strength 2.
# 2. For m = 3, g = 3, the construction gives
# OA(27,4,3,3)
# with 27 runs, 4 columns, 3 symbols, and strength 3.
# Thus, OA(9,4,3,2) and OA(27,4,3,3) were successfully constructed using Bose
# and Bush's Construction I.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 15/09/2026.


############################################################
# PRACTICAL 10: BOSE-BUSH CONSTRUCTION III
############################################################

# AIM:
# To construct the orthogonal arrays using Bose-Bush Lemma, Construction III
# in R.
# PROBLEM:
# To construct the orthogonal arrays OA(8,4,2,3) and OA(27,4,3,3) using
# Bose-Bush Lemma, Construction III.
# THEORY:
# Orthogonal Array (OA): is a mathematical arrangement used in the design of
# experiments. It provides a systematic way of studying several factors
# simultaneously with a reduced number of experimental runs.
# An orthogonal array is denoted by
# OA(N, k, s, t),
# where:
# - N = number of rows or experimental runs,
# - k = number of columns or factors,
# - s = number of levels of each factor,
# - t = strength of the orthogonal array.
# An OA(N,k,s,t) is called orthogonal of strength t if, on selecting any t
# columns, every possible combination of the s levels occurs the same number
# of times.
# This common number of occurrences is called the index lambda, given by
# lambda = N/s^(t).
# For the present practical, both arrays have lambda = 1. Therefore, every
# possible combination in any three columns occurs exactly once.
# Bose-Bush Construction III
# It constructs an orthogonal array using elements of a finite field.
# For s = 2, we use
# GF(2) = {0,1},
# and for s = 3,
# GF(3) = {0,1,2}.
# Let three independent columns be
# C_(1), C_(2), C_(3).
# All possible combinations of these three columns are generated. Therefore,
# the number of rows is
# s^(3).
# The fourth column is constructed as
# C_(4) = C_(1) + C_(2) + C_(3) (mod s).
# Hence,
# OA = [C_(1), C_(2), C_(3), C_(4)].
# For s = 2:
# C_(4) = (C_(1) + C_(2) + C_(3)) (mod 2),
# giving OA(8,4,2,3).
# For s = 3:
# C_(4) = (C_(1) + C_(2) + C_(3)) (mod 3),
# giving OA(27,4,3,3).
# R CODE:
# CONSTRUCTION OF OA(8,4,2,3)
m = 2
g = 3
r = g
n = g + 1
R = c(0,1)
# Elements of GF(2)
# Number of rows = m^g = 2^3 = 8
# Number of columns = g = 3
G = matrix(
  c(
    rep(R, each = 4),
    rep(rep(R, each = 2), times = 2),
    rep(R, times = 4)
  ),
  nrow = 8,
  ncol = 3
)
G

# The first 3 columns of OA are the columns of G.
OA = matrix(0, nrow = 8, ncol = 4)
for(i in 1:3){
  OA[,i] = G[,i]
}
OA[,4] = (G[,1] + G[,2] + G[,3]) %% 2
OA

# CONSTRUCTION OF OA(27,4,3,3)
m = 3
g = 3
r = g
n = g + 1
# GF(3) = {0,1,2}
R = c(0,1,2)
# Number of rows = m^g = 3^3 = 27
# Number of columns = g = 3
G = matrix(
  c(
    rep(R, each = 9),                    # Column 1
    rep(rep(R, each = 3), times = 3),    # Column 2
    rep(R, times = 9)                    # Column 3
  ),
  nrow = 27,
  ncol = 3
)
G

# Create the OA matrix
OA = matrix(0, nrow = m^g, ncol = n)
for(i in 1:g){
  OA[,i] = G[,i]
}
OA[,n] = (G[,1] + G[,2] + G[,3]) %% m
# FINAL OA(27,4,3,3)
OA

# RESULT:
# The Bose-Bush Lemma, Construction III was successfully created. The
# construction generates the required basic matrix G containing all possible
# combinations of the independent columns and obtains the fourth column using
# C_(4) = (C_(1) + C_(2) + C_(3)) (mod s).
# The resulting arrays OA(8,4,2,3) and OA(27,4,3,3) satisfy the required
# strength-3 orthogonality property. Thus, the practical demonstrates how
# finite-field arithmetic can be used to construct orthogonal arrays
# systematically.
# Handwritten remark: Late!
# Handwritten signature: [UNCLEAR IN ORIGINAL].


############################################################
# PRACTICAL 11: BOSE-BUSH CONSTRUCTION IV
############################################################

# AIM:
# Construct OA (9,4,3,2) and OA (27,13,3,2) using Bose and Bush Lemma based
# construction IV.
# THEORY: ORTHOGONAL ARRAY NOTATION-
# An orthogonal array OA (N, k, s, t) is an N * k array with entries from s
# symbols, such that in every N * t sub-array formed by choosing any t
# columns, each of the s^t possible t-tuples occurs equally often (lambda
# times), where N = lambdas^t. Here t = 2 (strength 2).
# Construction IV (Bose-Bush Construction):
# Let m >= 2 be a prime or a prime power, and let r >= 2 be an integer. Then
# an orthogonal array
# OA(m^(r), (m^(r) - 1)/(m - 1), m, 2)
# can be constructed by taking
# n = (m^(r) - 1)/(m - 1)
# as the number of constraints (columns), using Bush's Lemma.
# Method (Bush's Lemma construction):
# - Work over the Galois field GF(m).
# - For each j = 1, 2, ..., r, define T_(j) as an r * 1 set of vectors:
# - Fix the first (j - 1) positions of the vector as (v_(0), v_(0), ...,
# v_(0)) - i.e., filled with the additive identity element (0) of GF(m) - j -
# 1 times.
# - Fix the j-th position as 1 (the multiplicative identity).
# - Fill the remaining (r - j) positions with all possible combinations of
# elements of GF(m).
# - This gives T_(j) an order of r * m^(r-j), i.e., m^(r-j) distinct vectors,
# each of size r * 1.
# - The full set of columns is obtained as
# C = union_(j=1)^(r) T_(j)
# - The total number of columns generated is
# n = m^(r-1) + m^(r-2) + ... + m^(0) = (m^(r) - 1)/(m - 1)
# - These n vectors (each of order r * 1) are used to generate the rows of the
# array over GF(m), giving an array of size m^r rows * n columns, which forms
# the required orthogonal array OA(m^r, n, m, 2).
# Application to the given problems:
# - For OA(9,4,3,2): take m = 3, r = 2 (GF(3)). Then N = m^r = 9, n = (3^(2) -
# 1)/(3 - 1) = 4, giving OA(9,4,3,2).
# - For OA(27,13,3,2): take m = 3, r = 3 (GF(3)). Then N = m^r = 27, n =
# (3^(3) - 1)/(3 - 1) = 13, giving OA(27,13,3,2).
# R CODE:
# OA(9,4,3,2)
m = 3
r = 2
n = (m^r - 1)/(r - 1)
R = c(0, 1, 2)
Ts = list()
# Construction of Ts
for(s in 1:r){
  Tx = matrix(0, nrow = r, ncol = m^(r-s))
  R1 = rep(R, m^(r-s-1))
  R2 = c(rep(R[1], m^(r-s-1)),
         rep(R[2], m^(r-s-1)),
         rep(R[3], m^(r-s-1)))
  for(i in 1:m^(r-s)){
    if(s > 1){
      Tx[1:(s-1), ] = R[1]
    }
    Tx[s, ] = R[2]
    if(s < r){
      Tx[r, i] = R[i]
    }
    if((s+1) < r){
      Tx[(s+1), i] = R2[i]
    }
  }
  Ts[[s]] = Tx
}
# Display Ts
Ts


# Generator matrix C
C = cbind(Ts[[1]], Ts[[2]])
C

# Construct full factorial matrix G
G = matrix(c(
  rep(c(0, 1, 2), 3),
  rep(0, 3),
  rep(1, 3),
  rep(2, 3)
), nrow = m^r, ncol = r, byrow = FALSE)
G

# Construct orthogonal array
OA_1 = (G %*% C) %% m
OA_1

# OA(27,13,3,2)
m = 3
r = 3
n = (m^r - 1)/(m - 1)
R = c(0, 1, 2)
Ts = list()
# Construction of Ts
for(s in 1:r){
  Tx = matrix(0, nrow = r, ncol = m^(r-s))
  R1 = rep(R, m^(r-s-1))
  R2 = c(rep(R[1], m^(r-s-1)),
         rep(R[2], m^(r-s-1)),
         rep(R[3], m^(r-s-1)))
  for(i in 1:m^(r-s)){
    if(s > 1){
      Tx[1:(s-1), ] = R[1]
    }
    Tx[s, ] = R[2]
    if(s < r){
      Tx[r, i] = R1[i]
      if((s+1) < r){
        Tx[(s+1), i] = R2[i]
      }
    }
  }
  Ts[[s]] = Tx
}
# Display Ts
Ts



# Generator matrix C
C = cbind(Ts[[1]], Ts[[2]], Ts[[3]])
C

# Construct full factorial matrix G
G = matrix(c(
  rep(c(0, 1, 2), times = 9),
  rep(c(0, 1, 2), each = 3, times = 3),
  rep(c(0, 1, 2), each = 9)
), nrow = m^r, ncol = r, byrow = FALSE)
G

# Construct orthogonal array
OA = (G %*% C) %% m
OA

# RESULT:
# In this practical, Orthogonal Arrays OA (9,4,3,2) and OA (27,13,3,2) were
# successfully constructed using the Bose-Bush Lemma (Construction IV), based
# on the general result
# OA(m^(r), (m^(r) - 1)/(m - 1), m, 2)
# - For m = 3, r = 2, the construction gave OA (9,4,3,2), verified by
# generating the vectors T_(1) and T_(2) over GF(3), forming the matrix C, and
# computing OA = (G %*% C) mod m.
# - For m = 3, r = 3, the same procedure was extended to obtain OA(27,13,3,2),
# using T_(1), T_(2), T_(3) generated over GF(3) and combined via C =
# cbind(T_(3)[[1]], T_(3)[[2]], T_(3)[[3]]).
# Both arrays satisfied the defining property of an orthogonal array of
# strength 2 - every pair of columns contained all possible symbol
# combinations (0,1,2) an equal number of times.
# Thus, it was verified that the Bose-Bush Lemma provides a systematic and
# general method for constructing orthogonal arrays OA (m^(r), n, m, 2) for
# any prime or prime power m and integer r >= 2, and the R implementation
# confirmed the theoretical construction practically for both OA (9,4,3,2) and
# OA (27,13,3,2).
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 13/11/2026.


############################################################
# PRACTICAL 12: DESIGN OPTIMALITY
############################################################

# AIM :
# To study the behavior of the two 4-run fractional factorial design for a
# 2^(3) factorial experiment with f = t = 1, and to compare the two designs
# using D-, A-, and E-optimality criteria.
# PROBLEM :
# Consider the following 4-run fractional factorial plans for a 2^3 factorial:
# d1 = {000,011,101,110}
# d2 = {000,001,010,100}.
# Explore the behavior of d1 and d2 with f=t=1. Also, compare d1 and d2 w.r.t.
# D-, A- and E-optimality criteria.
# THEORY :
# A 2^(3) factorial experiment has three factors A, B, C, each at two levels.
# Using the usual -1, +1 coding, the full factorial has 2^(3) = 8 treatment
# combinations.
# For f = t = 1, we consider the first-order model, i.e. the intercept and the
# three main effects:
# Y = beta_(0) + beta_(A) A + beta_(B) B + beta_(C) C + epsilon.
# For a design d, the information matrix is
# I_(d) = X_(d)'X_(d),
# or, in the notation used in the R program,
# I_(d) = P_(1)R_(d)P_(1)',
# where P_(1) is the model matrix and R_d is the design-selection matrix.
# D-optimality
# A design is D-optimal if it maximizes the determinant of its information
# matrix:
# D(d) = |I_(d)|
# A larger determinant indicates smaller generalized variance of the parameter
# estimates.
# A-optimality
# A design is A-optimal if it minimizes the sum of the variances of the
# parameter estimates:
# A(d) = tr(I_(d)^(-1))
# Thus, smaller A-criterion is better.
# Note: If the practical code uses sum(diag(I_d)), it is calculating the trace
# of I_d, not the usual A-optimality criterion. The standard A-criterion
# requires solve(I_d).
# E-optimality
# A design is E-optimal if it maximizes the smallest eigenvalue of the
# information matrix:
# E(d) = lambda_(min)(I_(d))
# A larger minimum eigenvalue indicates better protection against the least
# precisely estimated direction in the parameter space.
# R CODE:
# Construct the full 2^3 model matrix
m = c(1, 1)
p = c(1, -1)
P_d1 = rbind(
  kronecker(m, kronecker(m, m)),
  kronecker(m, kronecker(m, p)),
  kronecker(m, kronecker(p, m)),
  kronecker(p, kronecker(m, m))
)
P_d1

# Normalize the model matrix
P1_d1 = (1 / (2 * sqrt(2))) * P_d1
P1_d2 = P1_d1
# Construct design matrices
Rd1 = diag(c(1, 0, 0, 1, 0, 1, 1, 0))
Rd2 = diag(c(1, 1, 1, 0, 1, 0, 0, 0))
# Information matrices
I_d1 = P1_d1 %*% Rd1 %*% t(P1_d1)
I_d2 = P1_d2 %*% Rd2 %*% t(P1_d2)
I_d1

I_d2

# D-Optimality Criterion
D_d1 = det(I_d1)
D_d2 = det(I_d2)
D_d1
D_d2
# A-Optimality Criterion
trace_d1 = sum(diag(I_d1))
trace_d2 = sum(diag(I_d2))
trace_d1
trace_d2
# E-Optimality Criterion
eigen_d1 = eigen(I_d1, symmetric = TRUE)$values
eigen_d2 = eigen(I_d2, symmetric = TRUE)$values
eigen_d1
eigen_d2
E1 = min(eigen_d1)
E2 = min(eigen_d2)
E1
E2
# Display all results together
cat("D-Optimality:\n")
cat("Design d1 =", D_d1, "\n")
cat("Design d2 =", D_d2, "\n\n")
cat("A-Optimality (Trace):\n")
cat("Design d1 =", trace_d1, "\n")
cat("Design d2 =", trace_d2, "\n\n")
cat("E-Optimality:\n")
cat("Design d1 =", E1, "\n")
cat("Design d2 =", E2, "\n")
# RESULT :
# The two 4-run fractional factorial designs (d1) and (d2) for a (2^3)
# factorial experiment with (f=t=1) were studied and compared using D-, A-,
# and E-optimality criteria.
# The obtained values are summarized below:
# Optimality Criterion | Design (d_1) | Design (d_2)
# D-criterion | 0.0625 | 0.015625
# Trace of (I_d) | 2 | 2
# E-criterion | 0.5000 | 0.0669873
# A-criterion | 8 | 20

# The results indicate that design (d_1) performs better than design (d_2)
# under all three standard optimality criteria.
# CONCLUSION :
# From the above analysis, it is concluded that design (d_1) is superior to
# design (d_2) according to the D-, A-, and E-optimality criteria. Design
# (d_1) has a larger determinant of the information matrix, a smaller trace of
# the inverse information matrix, and a larger minimum eigenvalue. These
# properties indicate greater precision and better estimation of the model
# parameters.
# Although both designs have the same trace of the information matrix, their
# A-optimality values differ. Therefore, based on the standard optimality
# criteria, design (d_1) is preferred over design (d_2) for the given
# first-order model.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 13/11/2026.


############################################################
# PRACTICAL 13: WHEAT TRIAL PBIB ANALYSIS
############################################################

# AIM:
# To analyse the wheat varietal trial data using a two-associate PBIB (2)
# design, calculate the adjusted treatment sum of squares, construct the ANOVA
# table, and test the significance of treatment effects.
# PROBLEM:
# The following data is collected from a varietal trial on wheat crop in India
# by adopting a two-associate Partially Balanced Incomplete Block (PBIB)
# design with parameters
# v = 9, b = 9, r = 3, k = 3,
# n_(1) = 6, n_(2) = 2, lambda_(1) = 1, lambda_(2) = 0.
# Analyse the data and interpret the result.
# The treatments and corresponding wheat yields (observations) are given
# below.
# Block | Treatment | Yield
# 1 | 3, 8, 4 | 59, 56, 53
# 2 | 2, 7, 4 | 35, 33, 40
# 3 | 1, 7, 5 | 48, 42, 42
# 4 | 7, 8, 9 | 46, 56, 51
# 5 | 4, 5, 6 | 61, 61, 55
# 6 | 3, 9, 5 | 52, 53, 48
# 7 | 1, 8, 6 | 54, 58, 62
# 8 | 2, 9, 6 | 45, 46, 47
# 9 | 1, 2, 3 | 31, 27, 35

# THEORY:
# A Partially Balanced Incomplete Block (PBIB) design is an experimental
# design in which every treatment does not occur with every other treatment
# equally often.
# In a PBIB design, treatments are classified into associate classes according
# to their relationships.
# For a PBIB (2) design, there are two associate classes:
# - First associates, with association parameter lambda_(1).
# - Second associates, with association parameter lambda_(2).
# The design parameters are:
# v = 9, b = 9, r = 3, k = 3,
# n_(1) = 6, n_(2) = 2,
# lambda_(1) = 1, lambda_(2) = 0.
# Here,
# - v = number of treatments,
# - b = number of blocks,
# - r = number of replications per treatment,
# - k = number of treatments per block,
# - n_(1), n_(2) = numbers of first and second associates,
# - lambda_(1), lambda_(2) = association parameters.
# The total number of observations is
# N = bk = 9 * 3 = 27.
# The correction factor is
# CF = G^(2)/N,
# where G is the grand total of all observations.
# The total sum of squares is
# SST = sum y_(ij)^(2) - CF.
# The block sum of squares is
# SSB = (1/k) sum_(j=1)^(b) B_(j)^(2) - CF,
# where B_(j) is the total yield of the jth block.
# Adjusted Treatment Totals:
# Let T_(i) denote the total yield of treatment i.
# The adjusted treatment total is
# Q_(i) = T_(i) - (1/k) sum_(j in B_(i)) B_(j),
# where B_(i) represents the blocks containing treatment i.
# Let S_(1)(Q_(i)) denote the sum of adjusted treatment totals corresponding
# to the first associates of treatment i.
# The constants are defined as
# A = r(k - 1) + lambda_(2),
# B = lambda_(2) - lambda_(1),
# C = B P_(2)(1,2),
# D = A + B [P_(1)(1,1) - P_(2)(1,1)].
# The adjusted treatment coefficient is
# a_(i) = k [D Q_(i) - B S_(1)(Q_(i))]/(AD - BC).
# The adjusted treatment sum of squares is
# SSTr(adj) = sum_(i=1)^(v) Q_(i) a_(i).
# The error sum of squares is
# SSE = SST - SSB - SSTr(adj)
# R CODE:
# Data
wheat = data.frame(
  Block = factor(rep(1:9, each=3)),
  Treatment = factor(c(
    3,8,4,
    2,7,4,
    1,7,5,
    7,8,9,
    4,5,6,
    3,9,5,
    1,8,6,
    2,9,6,
    31,2,3
  )),
  Yield = c(
    59,56,53,
    35,33,40,
    48,42,42,
    46,56,51,
    61,61,55,
    52,53,48,
    54,58,62,
    45,46,47,
    31,27,35
  )
)
# Design Parameters
v = 9
b = 9
r = 3
k = 3
n1 = 6
n2 = 2
l1 = 1
l2 = 0
P1 = matrix(
  c(3,2,2,0),
  nrow=2,
  ncol=2,
  byrow=TRUE
)
P2 = matrix(
  c(6,0,0,1),
  nrow=2,
  ncol=2,
  byrow=TRUE
)
A = r*(k-1) + l2
B = l2-l1
C = B*P2[1,2]
D = A + B*(P1[1,1]-P2[1,1])
n = b*k
G = sum(wheat$Yield)
CF = G^2/n
# Sum of Squares
TSS = sum(wheat$Yield^2) - CF
B_total = tapply(
  wheat$Yield,
  wheat$Block,
  sum
)
SSB = sum(B_total^2)/k - CF
T_total = tapply(
  wheat$Yield,
  wheat$Treatment,
  sum
)
# Adjusted Treatment Totals (Q_i)
Q = c()
sum_blocks = c()
for(i in 1:9){
  blocks_i = unique(
    wheat$Block[wheat$Treatment == i]
  )
  sum_blocks[i] = sum(
    B_total[as.character(blocks_i)]
  )
  Q[i] = T_total[i] - (1/k)*sum_blocks[i]
}
# First Associates
associate1 = data.frame(
  treat = factor(rep(1:9, each=6)),
  associates = factor(c(
    2,3,5,6,7,8,
    1,3,4,6,7,9,
    1,2,4,5,8,9,
    2,3,5,6,7,8,
    1,3,4,6,7,9,
    1,2,4,5,8,9,
    1,2,4,5,8,9,
    1,3,4,6,7,9,
    2,3,5,6,7,8
  )))
# Calculation of S1(Q_i)
S1_Q = c()
for(i in 1:9){
  treat_i = associate1$associates[
    associate1$treat == i
  ]
  S1_Q[i] = sum(Q[as.numeric(treat_i)])}
# Adjusted Treatment Sum of Squares
a = c()
for(i in 1:9){
  a[i] = (
    k*(D*Q[i] - B*S1_Q[i])
  )/(A*D - B*C)}
SST_adj = sum(Q*a)
SSE = TSS - SSB - SST_adj
# 8. Mean Squares
MST_adj = SST_adj/(v-1)
MSB = SSB/(b-1)
MSE = SSE/(n-b-v+1)
# F-test
F_tabulated = qf(
  0.95,
  v-1,
  n-b-v+1
)
F_calculated = MST_adj/MSE
# ANOVA Table
Source = c(
  "Blocks",
  "Adjusted Treatments",
  "Error",
  "Total")
DF = c(
  b-1,
  v-1,
  n-b-v+1,
  n-1
)
SS = c(
  SSB,
  SST_adj,
  SSE,
  TSS
)
MS = c(
  MSB,
  MST_adj,
  MSE,
  NA
)
F_value = c(
  NA,
  F_calculated,
  NA,
  NA
)
ANOVA = data.frame(
  Source,
  DF,
  SS,
  MS,
  F_value
)
print(ANOVA)
# Final Results
cat("TSS:",TSS,"\n")
cat("SSB:",SSB,"\n")
cat("SST_adj:",SST_adj,"\n")
cat("SSE:",SSE,"\n")
cat("MST_adj:",MST_adj,"\n")
cat("MSB:",MSB,"\n")
cat("MSE:",MSE,"\n")
cat("F_calculated:",F_calculated,"\n")
cat("F_tabulated:",F_tabulated,"\n")
# 12. Decision
if(F_calculated > F_tabulated){
  print("Treatment effects are significant")
} else {
  print("Treatment effects are not significant")}

# RESULT AND CONCLUSION:
# The calculated and tabulated F-values are
# F_(calculated) = 1.515781
# and
# F_(tabulated) = 3.071658.
# Since
# F_(calculated) < F_(tabulated),
# the null hypothesis is not rejected at the 5% level of significance.
# The null and alternative hypotheses are
# H_(0): All treatment effects are equal.
# H_(1): At least one treatment effect differs.
# Since the calculated F-value is less than the tabulated F-value, there is
# insufficient evidence to reject the null hypothesis.
# Thus, the differences in wheat yield among the nine treatments are not
# statistically significant at the 5% level.
# Although the observed yields differ numerically, these differences may be
# attributed to experimental variation rather than significant treatment
# effects.
# The wheat varietal trial data were analysed using a two-associate PBIB(2)
# design.
# The adjusted treatment sum of squares was found to be 121.6667, and the
# error sum of squares was 100.3333.
# The calculated F-value was 1.515781, which is less than the tabulated value
# 3.071658.
# Hence, the treatment effects are not significant at the 5% level of
# significance.
# Therefore, no statistically significant difference in wheat yield among the
# nine treatments was established under the given PBIB(2) design.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 13/11/2026.


############################################################
# PRACTICAL 14: SECOND-ORDER RESPONSE SURFACE
############################################################

# FITTING A SECOND-ORDER RESPONSE SURFACE MODEL
# 1. AIM
# To fit a second-order response surface model involving three independent
# variables using the method of least squares in R, and to test the overall
# significance of the fitted model using ANOVA.
# 2. THEORY
# Response Surface Methodology (RSM) is used to study the relationship between
# a response variable and several independent variables. A second-order model
# accounts for linear, quadratic and interaction effects.
# For three independent variables, the model is
# Y = beta_(0) + beta_(1)x_(1) + beta_(2)x_(2) + beta_(3)x_(3)
# + beta_(11)x_(1)^(2) + beta_(22)x_(2)^(2) + beta_(33)x_(3)^(2)
# + beta_(12)x_(1)x_(2) + beta_(13)x_(1)x_(3) + beta_(23)x_(2)x_(3) + epsilon.
# Here, beta_(0) is the intercept, beta_(i) are linear coefficients, beta_(ii)
# are quadratic coefficients, beta_(ij) are interaction coefficients and
# epsilon is the random error.
# In matrix form,
# Y = Xbeta + epsilon,
# where X is the design matrix containing the intercept, linear, quadratic and
# interaction terms.
# 3. FORMULAE USED
# The least squares estimator is
# beta = (X'X)^(-1)X'Y
# Fitted values and residuals are
# Y_hat = Xbeta, e = Y - Y_hat.
# The sums of squares are
# TSS = sum(y_(i) - y_bar)^(2),
# SSR = sum(y_hat_(i) - y_bar)^(2),
# SSE = sum(y_(i) - y_hat_(i))^(2).
# TSS = SSR + SSE
# For ANOVA,
# MSR = SSR/(p - 1), MSE = SSE/(n - p),
# F = MSR/MSE
# where n is the number of observations and p is the number of estimated
# coefficients including the intercept.
# 4. R FUNCTIONS USED
# Function | Purpose
# sqrt() | Square root
# c() | Create vectors
# data.frame() | Create data frame
# cbind() | Construct design matrix
# t() | Matrix transpose
# %*% | Matrix multiplication
# solve() | Matrix inverse
# sum(), mean() | Calculate sum and mean
# length(), ncol() | Count observations and columns
# qf(), pf() | F critical value and p-value
# round(), print() | Display results

# 5. EXPERIMENTAL DATA
# The experiment consists of 18 observations with three independent variables
# and one response variable.
# Let
# s = sqrt3 = 1.732051.
# Table 1: Experimental Data
# x_(1) | x_(2) | x_(3) | Y
# -1 | -1 | -1 | 1.32
# 1 | -1 | -1 | 1.25
# -1 | 1 | -1 | 1.45
# 1 | 1 | -1 | 1.30
# -1 | -1 | 1 | 1.86
# 1 | -1 | 1 | 1.30
# -1 | 1 | 1 | 1.51
# 1 | 1 | 1 | 1.37
# -s | 0 | 0 | 1.88
# s | 0 | 0 | 1.06
# 0 | -s | 0 | 1.75
# 0 | s | 0 | 1.18
# 0 | 0 | -s | 1.15
# 0 | 0 | s | 1.68
# 0 | 0 | 0 | 1.27
# 0 | 0 | 0 | 1.22
# 0 | 0 | 0 | 1.20
# 0 | 0 | 0 | 1.21

# R CODE:
# Step 1: Enter experimental data
s = sqrt(3)
x1 = c(-1,1,-1,1,-1,1,-1,1,
       -s,s,0,0,0,0,0,0,0,0)
x2 = c(-1,-1,1,1,-1,-1,1,1,
       0,0,-s,s,0,0,0,0,0,0)
x3 = c(-1,-1,-1,-1,1,1,1,1,
       0,0,0,0,-s,s,0,0,0,0)
y = c(1.32,1.25,1.45,1.30,1.86,1.30,
      1.51,1.37,1.88,1.06,1.75,1.18,
      1.15,1.68,1.27,1.22,1.20,1.21)
data = data.frame(x1,x2,x3,y)
# Step 2: Construct design matrix
X = cbind(Intercept=1, x1=x1, x2=x2, x3=x3,
          x1.sq=x1^2, x2.sq=x2^2, x3.sq=x3^2,
          x1x2=x1*x2, x1x3=x1*x3, x2x3=x2*x3)
print("Design Matrix")
print(X)
# Step 3: Calculate X'X and X'Y
XtX = t(X) %*% X
XtY = t(X) %*% y
print("Matrix X'X")
print(XtX)
print("Matrix X'Y")
print(XtY)
# Step 4: Estimate regression coefficients
inv_XtX = solve(XtX)
beta = as.vector(inv_XtX %*% XtY)
names(beta) = colnames(X)
print("Regression Coefficients")
print(round(beta,6))
# Step 5: Calculate fitted values and residuals
y_hat = X %*% beta
residuals = y - y_hat
print("Fitted Values")
print(round(y_hat,6))
print("Residuals")
print(round(residuals,6))
# Step 6: Prepare results table
results = data.frame(
  Observation=1:length(y),
  Observed=y,
  Fitted=as.vector(y_hat),
  Residuals=as.vector(residuals)
)
print(round(results,6))
# Step 7: Calculate sum of squares
n = length(y)
p = ncol(X)
TSS = sum((y-mean(y))^2)
SSR = sum((y_hat-mean(y))^2)
SSE = sum(residuals^2)
# Step 8: Degrees of freedom and mean squares
df_reg = p-1
df_error = n-p
df_total = n-1
MSR = SSR/df_reg
MSE = SSE/df_error
# Step 9: F-test
F = MSR/MSE
F_crit = qf(0.95,df_reg,df_error)
p_val = pf(F,df_reg,df_error,lower.tail=FALSE)
print(F)
print(F_crit)
print(p_val)
# Step 10: ANOVA table
ANOVA = data.frame(
  Source=c("Regression","Error","Total"),
  DF=c(df_reg,df_error,df_total),
  SS=c(SSR,SSE,TSS),
  MS=c(MSR,MSE,NA),
  F_value=c(F,NA,NA),
  P_value=c(p_val,NA,NA)
)
print(ANOVA)
# RESULTS:

# Fitted Second-Order Model
# Substituting the estimated coefficients gives
# Y_hat = 1.225 - 0.167163x_(1) - 0.077662x_(2)
# + 0.116999x_(3) + 0.075952x_(1)^(2)
# + 0.074286x_(2)^(2) + 0.057619x_(3)^(2)
# + 0.042500x_(1)x_(2) - 0.060000x_(1)x_(3)
# - 0.057500x_(2)x_(3).

# ANOVA Table
# The calculated sums of squares and degrees of freedom are
# TSS = 1.0560000,
# SSR = 0.8751052,
# SSE = 0.1808948.
# df_(R) = 9, df_(E) = 8, df_(T) = 17.

# At the 5% significance level,
# F_(cal) = 4.300132, F_(crit) = 3.38813.
# Since F_cal > F_crit and p = 0.02596438 < 0.05, we reject H_(0). Thus, the
# overall regression model is statistically significant.
# 8. CONCLUSION
# A second-order response surface model was successfully fitted using the
# least squares method in R. The regression coefficients, fitted values and
# residuals were obtained. The ANOVA test showed that the fitted model is
# statistically significant at the 5% level of significance.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 13/11/2026.


############################################################
# PRACTICAL 15: BOX-BEHNKEN LACK OF FIT
############################################################

# BOX-BEHNKEN DESIGN: SECOND-ORDER MODEL AND TEST FOR LACK OF FIT
# 1 AIM
# To fit a second-order response surface model, in coded factor levels, to
# data from a Box-Behnken design using the method of least squares in R, to
# test the overall significance of the fitted model using ANOVA, and to test
# for model lack of fit.
# 2 THEORY
# A Box-Behnken design is a three-level design for fitting second-order
# response surface models. Each pair of factors is run at the levels +/-1
# while the remaining factor is held at its centre level 0, and the design is
# completed with replicated centre points. The replicated centre points
# provide an estimate of pure error, which makes a test for lack of fit
# possible.
# For three independent variables, the model is
# Y = beta_(0) + beta_(1)x_(1) + beta_(2)x_(2) + beta_(3)x_(3) + beta_(11)x_(1)^(2) + beta_(22)x_(2)^(2) + beta_(33)x_(3)^(2)
# + beta_(12)x_(1)x_(2) + beta_(13)x_(1)x_(3) + beta_(23)x_(2)x_(3) + epsilon.
# Here, beta_(0) is the intercept, beta_(i) are linear coefficients, beta_(ii)
# are quadratic coefficients, beta_(ij) are interaction coefficients and
# epsilon is the random error.
# In matrix form,
# Y = Xbeta + epsilon,
# where X is the design matrix containing the intercept, linear, quadratic and
# interaction terms.
# 3 FORMULAE USED
# The least squares estimator is
# beta = (X'X)^(-1)X'Y
# Fitted values and residuals are
# Y_hat = Xbeta, e = Y - Y_hat.
# The sums of squares are
# TSS = sum(y_(i) - y_bar)^(2),
# SSR = sum(y_hat_(i) - y_bar)^(2),
# SSE = sum(y_(i) - y_hat_(i))^(2),
# with TSS = SSR + SSE.
# Test for significance of regression. H_(0): beta_(1) = beta_(2) = ... =
# beta_(23) = 0 against H_(1): at least one of them is non-zero.
# MSR = SSR/(p - 1), MSE = SSE/(n - p), F = MSR/MSE
# where n is the number of observations and p is the number of estimated
# coefficients including the intercept. Reject H_(0) if F_cal > F_crit =
# F_(0.05;p-1,n-p) (equivalently, if the p-value < 0.05).
# Test for lack of fit. H_(0): the second-order model fits adequately. Let m
# be the number of replicated centre runs with mean y_bar_c. Then
# SS_(PE) = sum(y_(c) - y_bar_(c))^(2), df_(PE) = m - 1,
# SS_(LOF) = SSE - SS_(PE), df_(LOF) = (n - p) - (m - 1).
# F_(LOF) = MS_(LOF)/MS_(PE) = (SS_(LOF)/df_(LOF))/(SS_(PE)/df_(PE))
# Reject H_(0) if F_cal > F_crit = F_(0.05;df_LOF,df_PE) (equivalently, if the
# p-value < 0.05).
# 4 R FUNCTIONS USED
# Function | Purpose
# c() | Create vectors
# data.frame() | Create data frame
# cbind() | Construct design matrix
# t() | Matrix transpose
# %*% | Matrix multiplication
# solve() | Matrix inverse
# sum(), mean() | Calculate sum and mean
# length(), ncol() | Count observations and columns
# qf(), pf() | F critical value and p-value
# round(), print() | Display results

# 5 EXPERIMENTAL DATA
# A Box-Behnken design was used to study the drying conditions of a resin
# process. The three factors are temperature T (150,185,220 degreesC),
# relative humidity H (0,50,100%) and air pressure P (1,5,9 torr), and the
# response y is the product degradation (ppm). The experiment consists of 17
# observations (12 edge-midpoint runs and 5 centre runs). In coded levels,
# x_(1) = T, x_(2) = H and x_(3) = P.
# Table 1: Experimental Data (Table 16.28)
# x_(1) | x_(2) | x_(3) | Y
# -1 | -1 | 0 | 83
# -1 | 0 | -1 | 103
# -1 | 0 | 1 | 94
# -1 | 1 | 0 | 98
# 0 | -1 | -1 | 51
# 0 | -1 | 1 | 48
# 0 | 1 | -1 | 106
# 0 | 1 | 1 | 108
# 1 | -1 | 0 | 36
# 1 | 0 | -1 | 153
# 1 | 0 | 1 | 107
# 1 | 1 | 0 | 87
# 0 | 0 | 0 | 80
# 0 | 0 | 0 | 81
# 0 | 0 | 0 | 77
# 0 | 0 | 0 | 80
# 0 | 0 | 0 | 82

# R CODE:
# Step 1: Enter experimental data
x1 = c(-1,-1,-1,-1,0,0,0,0,1,1,1,1,0,0,0,0,0)
x2 = c(-1,0,0,1,-1,-1,1,1,-1,0,0,1,0,0,0,0,0)
x3 = c(0,-1,1,0,-1,1,-1,1,0,-1,1,0,0,0,0,0,0)
y = c(83,103,94,98,51,48,106,108,36,153,107,87,
      80,81,77,80,82)
data = data.frame(x1,x2,x3,y)
# Step 2: Construct design matrix
X = cbind(Intercept=1, x1=x1, x2=x2, x3=x3,
          x1.sq=x1^2, x2.sq=x2^2, x3.sq=x3^2,
          x1x2=x1*x2, x1x3=x1*x3, x2x3=x2*x3)
print("Design Matrix")
print(X)
# Step 3: Calculate X'X and X'Y
XtX = t(X) %*% X
XtY = t(X) %*% y
print("Matrix X'X")
print(XtX)
print("Matrix X'Y")
print(XtY)
# Step 4: Estimate regression coefficients
inv_XtX = solve(XtX)
beta = as.vector(inv_XtX %*% XtY)
names(beta) = colnames(X)
print("Regression Coefficients")
print(round(beta,6))
# Step 5: Calculate fitted values and residuals
y_hat = X %*% beta
residuals = y - y_hat
print("Fitted Values")
print(round(y_hat,6))
print("Residuals")
print(round(residuals,6))
# Step 6: Prepare results table
results = data.frame(
  Observation=1:length(y),
  Observed=y,
  Fitted=as.vector(y_hat),
  Residuals=as.vector(residuals)
)
print(round(results,6))
# Step 7: Calculate sum of squares
n = length(y)
p = ncol(X)
TSS = sum((y-mean(y))^2)
SSR = sum((y_hat-mean(y))^2)
SSE = sum(residuals^2)
# Step 8: Degrees of freedom and mean squares
df_reg = p-1
df_error = n-p
df_total = n-1
MSR = SSR/df_reg
MSE = SSE/df_error
# Step 9: F-test
F = MSR/MSE
F_crit = qf(0.95,df_reg,df_error)
p_val = pf(F,df_reg,df_error,lower.tail=FALSE)
print(F)
print(F_crit)
print(p_val)
# Step 10: ANOVA table
ANOVA = data.frame(
  Source=c("Regression","Error","Total"),
  DF=c(df_reg,df_error,df_total),
  SS=c(SSR,SSE,TSS),
  MS=c(MSR,MSE,NA),
  F_value=c(F,NA,NA),
  P_value=c(p_val,NA,NA)
)
print(ANOVA)
# Step 11: Test for lack of fit
yc = y[13:17]
SS_PE = sum((yc-mean(yc))^2)
df_PE = length(yc)-1
SS_LOF = SSE-SS_PE
df_LOF = df_error-df_PE
MS_LOF = SS_LOF/df_LOF
MS_PE = SS_PE/df_PE
F_LOF = MS_LOF/MS_PE
F_LOF_crit = qf(0.95,df_LOF,df_PE)
p_LOF = pf(F_LOF,df_LOF,df_PE,lower.tail=FALSE)
print(F_LOF)
print(F_LOF_crit)
print(p_LOF)
# Step 12: Lack of fit table
LOF = data.frame(
  Source=c("Lack of fit","Pure error","Error"),
  DF=c(df_LOF,df_PE,df_error),
  SS=c(SS_LOF,SS_PE,SSE),
  MS=c(MS_LOF,MS_PE,NA),
  F_value=c(F_LOF,NA,NA),
  P_value=c(p_LOF,NA,NA)
)
print(LOF)
# RESULTS:

# Fitted Second-Order Model
# Substituting the estimated coefficients gives
# Y_hat = 80.000000 + 0.625000x_(1) + 22.625000x_(2)
# - 7.000000x_(3) + 16.000000x_(1)^(2)
# - 20.000000x_(2)^(2) + 18.250000x_(3)^(2)
# + 9.000000x_(1)x_(2) - 9.250000x_(1)x_(3)
# + 1.250000x_(2)x_(3).

# ANOVA Table
# The calculated sums of squares and degrees of freedom are
# TSS = 11675.5294,
# SSR = 9166.7794,
# SSE = 2508.7500.
# df_(R) = 9, df_(E) = 7, df_(T) = 16.

# At the 5% significance level,
# F_(cal) = 2.841940, F_(crit) = 3.676675.
# Since F_cal < F_crit and p = 0.091170 > 0.05, we do not reject H_(0). Thus,
# the overall regression model is not statistically significant.
# Test for Lack of Fit
# The five replicated centre runs give
# SS_(PE) = 14.0000, df_(PE) = 4, SS_(LOF) = 2494.7500, df_(LOF) = 3.

# At the 5% significance level,
# F_(cal) = 237.5952, F_(crit) = 6.591382.
# Since F_cal > F_crit and p = 0.0000583 < 0.05, we reject H_(0). Thus, there
# is significant lack of fit.
# 8 CONCLUSION
# A second-order response surface model was fitted to the Box-Behnken data in
# coded levels using the least squares method in R, and the regression
# coefficients, fitted values and residuals were obtained. The ANOVA test
# showed that the fitted model is not statistically significant at the 5%
# level of significance, and the lack-of-fit test showed that the second-order
# model does not adequately fit the data.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 17/11/2026.


############################################################
# PRACTICAL 16: SCHEFFE QUADRATIC MIXTURE MODEL
############################################################

# AIM
# To fit a second degree Scheffe quadratic mixture model to the yarn
# elongation data obtained from a {3, 2} simplex-lattice design, to estimate
# the linear and binary blending coefficients and their standard errors, and
# to test whether each binary blending effect is significantly different from
# zero at the 1% level of significance.
# PROBLEM
# A textile manufacturing company wishes to investigate how the proportions of
# three fibre components influence the elongation of yarn. The three
# components are denoted by x_(1), x_(2) and x_(3), where x_(3) represents
# polypropylene. A {3, 2} simplex-lattice design is used for the experiment,
# and the mixture proportions satisfy x_(1) + x_(2) + x_(3) = 1, x_(i) >= 0.
# Two replicate observations are collected at each pure-component blend and
# three replicate observations at each binary blend.
# Design point | x_(1) | x_(2) | x_(3) | Observed elongation values | Average
# 1 | 1 | 0 | 0 | 11.0, 12.4 | 11.7
# 2 | 1/2 | 1/2 | 0 | 15.0, 14.8, 16.1 | 15.3
# 3 | 0 | 1 | 0 | 8.8, 10.0 | 9.4
# 4 | 0 | 1/2 | 1/2 | 10.0, 9.7, 11.8 | 10.5
# 5 | 0 | 0 | 1 | 16.8, 16.0 | 16.4
# 6 | 1/2 | 0 | 1/2 | 17.7, 16.4, 16.6 | 16.9

# (i) Fit a second-degree Scheffe quadratic mixture model to the yarn
# elongation data. (ii) Estimate the linear and binary blending-effect
# coefficients of the fitted model. (iii) Obtain the standard errors of the
# estimated model coefficients. (iv) Test whether each of the three binary
# blending effects is significantly different from zero at the 1% level of
# significance.
# THEORY
# Mixture experiments: In a mixture experiment the response depends only on
# the relative proportions of the components and not on the total amount of
# the mixture. If x_(1), x_(2), ..., x_q are the proportions of q components,
# then
# 0 <= x_(i) <= 1,    sum_(i=1)^(q) x_(i) = x_(1) + x_(2) + ... + x_(q) = 1
# so the factor space is a (q - 1)-dimensional simplex; for q = 3 it is an
# equilateral triangle whose vertices are the pure blends.
# Design: A {q, m} simplex-lattice design consists of all blends in which each
# proportion takes the values 0, 1/m, 2/m, ..., 1. The {3, 2} simplex-lattice
# has the three pure blends (1,0,0), (0,1,0), (0,0,1) and the three binary
# blends (1/2,1/2,0), (1/2,0,1/2), (0,1/2,1/2), i.e. six design points; with
# the given replicates there are n = 15 observations.
# Scheffe quadratic model: Because sumx_(i) = 1, the intercept and the pure
# quadratic terms can be absorbed into the other terms, and the second degree
# (canonical) Scheffe polynomial is
# E(y) = sum_(i=1)^(q) beta_(i)x_(i) + sum_(i<j) beta_(ij)x_(i)x_(j)
# = beta_(1)x_(1) + beta_(2)x_(2) + beta_(3)x_(3) + beta_(12)x_(1)x_(2) + beta_(13)x_(1)x_(3) + beta_(23)x_(2)x_(3)
# with p = 6 parameters. beta_(i) is the expected response to the pure
# component i (linear blending), and beta_(ij) measures the non-linear
# (binary) blending of components i and j: beta_(ij) > 0 is synergistic
# blending and beta_(ij) < 0 is antagonistic blending. For the {3, 2} lattice
# the estimates are
# b_(i) = y_bar_(i) and b_(ij) = 4y_bar_(ij) - 2(y_bar_(i) + y_bar_(j)).
# Least squares estimation: In matrix form the model is y = Xbeta + epsilon,
# where X is the n * p matrix with columns x_(1), x_(2), x_(3), x_(1)x_(2),
# x_(1)x_(3), x_(2)x_(3) (no column of ones). The model is fitted in R with
# lm() using the formula Elongation ~ 0 + x1 + x2 + x3 + x1:x2 + x1:x3 +
# x2:x3, where 0 removes the intercept. Then
# beta = (X'X)^(-1)X'y,   y_hat = Xbeta,   e = y - y_hat
# Analysis of variance: Since the model has no intercept, the sums of squares
# are uncorrected (taken about zero). The total sum of squares sumy_(u)^(2) on
# n df is split by anova() into sequential sums of squares of the six terms (1
# df each) and the error sum of squares
# SSE = sum_(u=1)^(n) e_(u)^(2) = sum_(u=1)^(n) (y_(u) - y_hat_(u))^(2),    MSE = SSE/(n - p)
# on n - p df, and each term is tested with F = MS_term/MSE. Since the model
# is saturated in the six distinct design points, SSE here is the pure error
# sum of squares from the replicates. The overall F statistic and R^(2)
# reported by summary() are also uncorrected (about zero).
# ANOVA table about the mean: To test the overall regression in the usual way,
# the sums of squares are computed about the mean y_bar:
# SSR = sum_(u=1)^(n) (y_hat_(u) - y_bar)^(2),    SSE = sum_(u=1)^(n) (y_(u) - y_hat_(u))^(2),
# TSS = sum_(u=1)^(n) (y_(u) - y_bar)^(2)
# with TSS = SSR + SSE on p - 1, n - p and n - 1 degrees of freedom. Then
# MSR = SSR/(p - 1),    MSE = SSE/(n - p),    F = MSR/MSE ~ F(p - 1, n - p)
# and the regression is significant at the 1% level if F > F_(0)._(01)(p - 1,
# n - p). The coefficient of determination is R^(2) = SSR/TSS.
# Standard errors and tests: If c_(jj) is the j-th diagonal element of
# (X'X)^(-1), then
# se(beta_(j)) = sqrt(c_(jj) MSE),    t = beta_(j)/se(beta_(j)) ~ t_(n-p)
# and H_(0): beta_(ij) = 0 is rejected at the 1% level if |t| > t_(0.005)(n -
# p).
# R CODE:
# Practical 16
# Fitting a second degree Scheffe quadratic mixture model to the yarn elongation data
# ({3, 2} simplex-lattice design with replicated observations)

## ---- Step 1: Enter the experimental data ----
data = data.frame(
  Point = 1:6,
  x1 = c(1, 0.5, 0, 0, 0, 0.5),
  x2 = c(0, 0.5, 1, 0.5, 0, 0),
  x3 = c(0, 0, 0, 0.5, 1, 0.5)
)
# Replicated observations
Y = list(
  c(11.0, 12.4),
  c(15.0, 14.8, 16.1),
  c(8.8, 10.0),
  c(10.0, 9.7, 11.8),
  c(16.8, 16.0),
  c(17.7, 16.4, 16.6)
)
## ---- Step 2: Construct complete data set ----
df = do.call(rbind, lapply(1:6, function(i) {
  data.frame(
    Point = i,
    x1 = data$x1[i],
    x2 = data$x2[i],
    x3 = data$x3[i],
    Elongation = Y[[i]]
  )
}))
print(df)
## ---- Step 3: Calculate average elongation at each point ----
aggregate(Elongation ~ Point, data = df, mean)
## ---- Step 4: Fit the quadratic Scheffe mixture model ----
model = lm(
  Elongation ~ 0 + x1 + x2 + x3 + x1:x2 + x1:x3 + x2:x3,
  data = df
)
# Model summary
summary(model)
## ---- Step 5: Estimated regression coefficients ----
coef(model)
## ---- Step 6: Estimated standard errors ----
sqrt(diag(vcov(model)))
## ---- Step 7: Individual t-tests for binary blending effects ----
summary(model)$coefficients
# t tabulated at 1% level of significance (two-sided)
qt(1 - 0.01/2, df = model$df.residual)
## ---- Step 8: Analysis of Variance ----
anova(model)
## ---- Step 9: Calculate SSR, SSE and TSS ----
y = df$Elongation
yhat = fitted(model)
ybar = mean(y)
SSR = sum((yhat - ybar)^2)
SSE = sum((y - yhat)^2)
TSS = sum((y - ybar)^2)
cat("SSR =", SSR, "\n")
cat("SSE =", SSE, "\n")
cat("TSS =", TSS, "\n")
## ---- Step 10: Construct ANOVA table ----
N = nrow(df)
p = length(coef(model))
df_reg = p - 1
df_res = N - p
df_total = N - 1
MSR = SSR/df_reg
MSE = SSE/df_res
F_value = MSR/MSE
p_value = pf(F_value, df_reg, df_res, lower.tail = FALSE)
F_tab = qf(0.99, df_reg, df_res)
ANOVA = data.frame(
  Source = c("Regression", "Residual", "Total"),
  DF = c(df_reg, df_res, df_total),
  SS = round(c(SSR, SSE, TSS), 4),
  MS = round(c(MSR, MSE, NA), 4),
  F_value = round(c(F_value, NA, NA), 4),
  p_value = signif(c(p_value, NA, NA), 4)
)
print(ANOVA, row.names = FALSE)
cat("F tabulated (1%) =", round(F_tab, 4), "\n")
cat("R^2 =", round(SSR/TSS, 4), "\n")






# RESULT AND CONCLUSION
# The data were analysed as a {3, 2} simplex-lattice design with n = 15
# observations at six design points. Following the steps of the code, the
# complete data set of 15 observations was constructed and the average
# elongations at the six points were 11.7, 15.3, 9.4, 10.5, 16.4 and 16.9. The
# quadratic Scheffe mixture model was fitted with lm() without intercept,
# giving (part i)
# y_hat = 11.7x_(1) + 9.4x_(2) + 16.4x_(3) + 19.0x_(1)x_(2) + 11.4x_(1)x_(3) - 9.6x_(2)x_(3)
# As expected for the {3, 2} lattice, b_(i) equals the average elongation of
# the pure blend and, for example,
# b_(12) = 4(15.3) - 2(11.7 + 9.4) = 19.0.
# Estimated coefficients (part ii): the linear blending coefficients are b_(1)
# = 11.7, b_(2) = 9.4 and b_(3) = 16.4; since b_(3) > b_(1) > b_(2), pure
# polypropylene (x_(3)) gives the highest elongation and component 2 the
# lowest. The binary blending coefficients are b_(12) = 19.0, b_(13) = 11.4
# and b_(23) = -9.6: components 1 and 2, and components 1 and 3, blend
# synergistically (higher elongation than the average of their pure
# components), whereas components 2 and 3 blend antagonistically.
# Standard errors (part iii): from sqrt(diag(vcov(model))), se(b_(i)) = 0.6037
# for each linear coefficient and se(b_(ij)) = 2.6082 for each binary blending
# coefficient, based on the residual standard error 0.8537 (MSE = 0.73) on 9
# df.
# Tests at the 1% level (part iv): with t_(0.005)(9) = 3.2498, the t-values
# are 7.285 for b_(12) (p = 0.000046), 4.371 for b_(13) (p = 0.0018) and
# -3.681 for b_(23) (p = 0.0051). All three exceed 3.2498 in absolute value
# (all p-values are below 0.01), so all three binary blending effects are
# significantly different from zero at the 1% level.
# Analysis of variance: in the sequential ANOVA the binary terms x_(1)x_(2) (F
# = 55.503, p = 0.000039), x_(1)x_(3) (F = 27.901, p = 0.0005) and x_(2)x_(3)
# (F = 13.547, p = 0.0051) are all significant at the 1% level, with SSE =
# 6.56 on 9 df. The overall F-statistic is 658.1 on 6 and 9 df (p-value
# 2.271e-11), and the multiple R^(2) = 0.9977 (uncorrected, since the model
# has no intercept).
# SSR, SSE and TSS (Steps 9 and 10): computed about the mean, SSR = 128.296 on
# 5 df, SSE = 6.56 on 9 df and TSS = 134.856 on 14 df, with SSR + SSE = TSS.
# Hence MSR = 25.6592, MSE = 0.7289 and F = 35.2032 with p-value 0.000012,
# which exceeds F_(0.01)(5,9) = 6.0569, so the fitted quadratic mixture model
# is highly significant at the 1% level. R^(2) = 0.9514, that is, the model
# explains about 95% of the variation in yarn elongation about its mean.
# Hence the quadratic mixture model is needed in place of the linear blending
# model: blending components 1 with 2 or 1 with 3 increases yarn elongation,
# while blending components 2 and 3 decreases it, and the highest elongation
# is expected from blends of component 1 with polypropylene.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 17/11/2026.


############################################################
# PRACTICAL 17: SCHEFFE SPECIAL QUARTIC MIXTURE MODEL
############################################################

# FITTING A SPECIAL QUARTIC SCHEFFE MIXTURE MODEL
# 1. AIM
# To construct and fit the 15-term special quartic Scheffe mixture model to
# the mite survival data of a four-component simplex-centroid design using the
# method of least squares in R, to write the estimated response equation, and
# to compare the fitted mite-survival percentages with the observed values.
# 2. THEORY
# For four pesticide components the mixture proportions satisfy
# x_(1) + x_(2) + x_(3) + x_(4) = 1,    x_(i) >= 0.
# The special quartic Scheffe model contains the linear, binary, ternary and
# quaternary blending terms (no intercept and no squared terms):
# Y = sumbeta_(i)x_(i) + sum_(i<j) beta_(ij)x_(i)x_(j) + sum_(i<j<k) beta_(ijk)x_(i)x_(j)x_(k) + beta_(1234)x_(1)x_(2)x_(3)x_(4) + epsilon.
# The number of terms is 4 + 6 + 4 + 1 = 15, which equals the 15 points of the
# simplex-centroid design (4 pure, 6 binary, 4 ternary and 1 overall centroid
# blend). In matrix form,
# Y = Xbeta + epsilon,
# where X is the 15 * 15 design matrix containing the linear, binary, ternary
# and quaternary product terms.
# 3. FORMULAE USED
# The least squares estimator is
# beta = (X'X)^(-1)X'Y
# Fitted values and residuals are
# Y_hat = Xbeta,    e = Y - Y_hat.
# For the simplex-centroid design the estimates can also be written directly
# in terms of the observed responses y_(i), y_(ij), y_(ijk) and y_(1234) at
# the corresponding blends:
# beta_(i) = y_(i),
# beta_(ij) = 4y_(ij) - 2(y_(i) + y_(j)),
# beta_(ijk) = 27y_(ijk) - 12(y_(ij) + y_(ik) + y_(jk)) + 3(y_(i) + y_(j) + y_(k)),
# beta_(1234) = 256y_(1234) - 108sumy_(ijk) + 32sumy_(ij) - 4sumy_(i).
# 4. R FUNCTIONS USED
# Function | Purpose
# sqrt() | Square root
# c() | Create vectors
# data.frame() | Create data frame
# cbind() | Construct design matrix
# t() | Matrix transpose
# %*% | Matrix multiplication
# solve() | Matrix inverse
# sum(), mean() | Calculate sum and mean
# length(), ncol() | Count observations and columns
# round(), print() | Display results

# 5. EXPERIMENTAL DATA
# The experiment consists of 15 mixture treatments with four components (x_(1)
# = Vendex, x_(2) = Omite, x_(3) = Kelthane, x_(4) = Dibron) and one response,
# the average percentage of mite survival.
# Table 1: Experimental Data
# Treatment | x_(1) | x_(2) | x_(3) | x_(4) | Survival (%)
# V | 1 | 0 | 0 | 0 | 1.8
# O | 0 | 1 | 0 | 0 | 25.4
# K | 0 | 0 | 1 | 0 | 28.6
# D | 0 | 0 | 0 | 1 | 38.5
# VO | 1/2 | 1/2 | 0 | 0 | 4.9
# VK | 1/2 | 0 | 1/2 | 0 | 3.1
# VD | 1/2 | 0 | 0 | 1/2 | 28.7
# OK | 0 | 1/2 | 1/2 | 0 | 3.4
# OD | 0 | 1/2 | 0 | 1/2 | 37.4
# KD | 0 | 0 | 1/2 | 1/2 | 10.7
# VOK | 1/3 | 1/3 | 1/3 | 0 | 22.0
# VOD | 1/3 | 1/3 | 0 | 1/3 | 2.6
# VKD | 1/3 | 0 | 1/3 | 1/3 | 2.4
# OKD | 0 | 1/3 | 1/3 | 1/3 | 11.1
# VOKD | 1/4 | 1/4 | 1/4 | 1/4 | 0.8

# R CODE:
# Step 1: Enter experimental data
x1 = c(1,0,0,0, 1/2,1/2,1/2,0,0,0, 1/3,1/3,1/3,0, 1/4)
x2 = c(0,1,0,0, 1/2,0,0,1/2,1/2,0, 1/3,1/3,0,1/3, 1/4)
x3 = c(0,0,1,0, 0,1/2,0,1/2,0,1/2, 1/3,0,1/3,1/3, 1/4)
x4 = c(0,0,0,1, 0,0,1/2,0,1/2,1/2, 0,1/3,1/3,1/3, 1/4)
y = c(1.8,25.4,28.6,38.5, 4.9,3.1,28.7,3.4,37.4,10.7,
      22.0,2.6,2.4,11.1, 0.8)
trt = c("V","O","K","D","VO","VK","VD","OK","OD","KD",
        "VOK","VOD","VKD","OKD","VOKD")
data = data.frame(trt,x1,x2,x3,x4,y)
# Step 2: Construct design matrix (special quartic, 15 terms)
X = cbind(x1=x1, x2=x2, x3=x3, x4=x4,
          x1x2=x1*x2, x1x3=x1*x3, x1x4=x1*x4,
          x2x3=x2*x3, x2x4=x2*x4, x3x4=x3*x4,
          x1x2x3=x1*x2*x3, x1x2x4=x1*x2*x4,
          x1x3x4=x1*x3*x4, x2x3x4=x2*x3*x4,
          x1x2x3x4=x1*x2*x3*x4)
print("Design Matrix")
print(round(X,4))
# Step 3: Calculate X'X and X'Y
XtX = t(X) %*% X
XtY = t(X) %*% y
print("Matrix X'X")
print(round(XtX,4))
print("Matrix X'Y")
print(XtY)
# Step 4: Estimate regression coefficients
inv_XtX = solve(XtX)
beta = as.vector(inv_XtX %*% XtY)
names(beta) = colnames(X)
print("Regression Coefficients")
print(round(beta,4))
# Step 5: Calculate fitted values and residuals
y_hat = X %*% beta
residuals = y - y_hat
print("Fitted Values")
print(round(y_hat,4))
print("Residuals")
print(round(residuals,4))
# Step 6: Compare observed and fitted values
results = data.frame(
  Treatment=trt,
  Observed=y,
  Fitted=as.vector(y_hat),
  Residuals=as.vector(residuals)
)
print(round(results[,-1],4))
# RESULTS:

# Fitted Special Quartic Model
# Substituting the estimated coefficients gives
# Y_hat = 1.8x_(1) + 25.4x_(2) + 28.6x_(3) + 38.5x_(4)
# - 34.8x_(1)x_(2) - 48.4x_(1)x_(3) + 34.2x_(1)x_(4)
# - 94.4x_(2)x_(3) + 21.8x_(2)x_(4) - 91.4x_(3)x_(4)
# + 624.6x_(1)x_(2)x_(3) - 584.7x_(1)x_(2)x_(4)
# - 238.5x_(1)x_(3)x_(4) - 40.8x_(2)x_(3)x_(4)
# - 1464.8x_(1)x_(2)x_(3)x_(4).

# Every fitted value equals the corresponding observed value and all residuals
# are zero (any non-zero value printed by R is of the order of 10^(-13), due
# to rounding in the matrix inversion).
# 8. CONCLUSION
# The 15-term special quartic Scheffe mixture model was successfully fitted to
# the mite survival data using the least squares method in R, and the
# estimated response equation was obtained. Since the model has 15 parameters
# for 15 design points, it is saturated: the fitted survival percentages
# coincide exactly with the observed values and no error degrees of freedom
# remain,
# so the model reproduces the design points but no F-test or t-test of
# significance can be carried out. Among the 15 mixtures, the four-component
# blend (0.8%), VKD (2.4%) and VOD (2.6%) gave the lowest mite survival, i.e.
# the best control.
# Handwritten signature: [UNCLEAR IN ORIGINAL]. Date: 17/11/2026.
