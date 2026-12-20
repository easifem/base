!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a matrix between CSR, CSC, MSR and ELL
!
! This tutorial uses the matrix of tutorial 1:
!
!   A = | 4 1 0 0 |
!       | 2 5 3 0 |
!       | 0 0 6 0 |
!       | 7 0 0 8 |
!
! The formats store the same elements in a different way:
!
! - CSR stores the matrix by rows.
! - CSC stores it by columns.
! - MSR is like CSR, but it stores the diagonal separately.
! - ELL stores it in two arrays with one row for each matrix row.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToCSC
USE Sparsekit, ONLY: CSRToELL
USE Sparsekit, ONLY: CSRToMSR
USE Sparsekit, ONLY: ELLToCSR
USE Sparsekit, ONLY: MSRToCSR
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4 ! number of rows and columns
INTEGER(I4B), PARAMETER :: nnz = 8 ! number of nonzero elements
INTEGER(I4B), PARAMETER :: maxcol = 3 ! length of the longest row
REAL(DFP) :: a(nnz), ac(nnz), am(nnz + 1), ae(n, maxcol), b(nnz), wk(n)
INTEGER(I4B) :: ja(nnz), ia(n + 1), jc(nnz), ic(n + 1), jm(nnz + 1)
INTEGER(I4B) :: je(n, maxcol), jb(nnz), ib(n + 1), iwk(n + 1), ndiag, ierr

CALL Display("## Step 1: the matrix in CSR format")

a = [4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP]
ja = [1, 2, 1, 2, 3, 3, 1, 4]
ia = [1, 3, 6, 7, 9]
CALL Display(val=ia, msg="ia", orient="row", full=.TRUE.)
CALL Display(val=ja, msg="ja", orient="row", full=.TRUE.)
CALL Display(val=a, msg="a", orient="row", full=.TRUE.)

CALL Display("## Step 2: convert CSR to CSC")

! job = 1 also converts the values. The other 1 is the first position in ac
! and jc. Now ic points to the columns, and jc has the row numbers.
CALL CSRToCSC(n, 1, 1, a, ja, ia, ac, jc, ic)
CALL Display(val=ic, msg="ic", orient="row", full=.TRUE.)
CALL Display(val=jc, msg="jc", orient="row", full=.TRUE.)
CALL Display(val=ac, msg="ac", orient="row", full=.TRUE.)

CALL Display("## Step 3: convert CSC to CSR")

! The same routine converts the matrix back
CALL CSRToCSC(n, 1, 1, ac, jc, ic, b, jb, ib)
CALL Display(val=jb, msg="jb", orient="row", full=.TRUE.)
CALL Display(val=b, msg="b", orient="row", full=.TRUE.)

CALL Display("## Step 4: convert CSR to MSR")

! MSR has only two arrays, with one element more than nnz.
! - am(1:n) is the diagonal, and am(n + 1) is not used.
! - jm(1:n + 1) has the row starts.
! - The other elements and their columns start at n + 2.
am = 0.0_DFP
CALL CSRToMSR(n, a, ja, ia, am, jm, wk, iwk)
CALL Display(val=am, msg="am", orient="row", full=.TRUE.)
CALL Display(val=jm, msg="jm", orient="row", full=.TRUE.)

CALL Display("## Step 5: convert MSR to CSR")

! The routine puts each diagonal element back in its place in the row
CALL MSRToCSR(n, am, jm, b, jb, ib, wk, iwk)
CALL Display(val=ib, msg="ib", orient="row", full=.TRUE.)
CALL Display(val=jb, msg="jb", orient="row", full=.TRUE.)
CALL Display(val=b, msg="b", orient="row", full=.TRUE.)

CALL Display("## Step 6: convert CSR to ELL")

! Row i of ae has the values of matrix row i, and je has their columns.
! Short rows have extra zeros. ndiag is the length of the longest row.
! ierr is 1 if ae has too few columns.
CALL CSRToELL(n, a, ja, ia, maxcol, ae, je, n, ndiag, ierr)
IF (ierr .NE. 0) ERROR STOP "CSRToELL failed"
CALL Display(val=ndiag, msg="ndiag = ")
CALL Display(val=ae, msg="ae")
CALL Display(val=je, msg="je")

CALL Display("## Step 7: convert ELL to CSR")

! The routine does not copy the extra zeros. nnz is the size of b and jb.
CALL ELLToCSR(n, ae, je, n, ndiag, b, jb, ib, nnz, ierr)
IF (ierr .NE. 0) ERROR STOP "ELLToCSR failed"
CALL Display(val=ib, msg="ib", orient="row", full=.TRUE.)
CALL Display(val=jb, msg="jb", orient="row", full=.TRUE.)
CALL Display(val=b, msg="b", orient="row", full=.TRUE.)

END PROGRAM main
