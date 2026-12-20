!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Matrix-vector products and triangular solves
!
! The products use the matrix of tutorial 1:
!
!   A = | 4 1 0 0 |
!       | 2 5 3 0 |
!       | 0 0 6 0 |
!       | 7 0 0 8 |
!
! The triangular solves use
!
!   L = | 1 0 0 |   U = | 2 1 3 |
!       | 2 1 0 |       | 0 4 2 |
!       | 3 4 1 |       | 0 0 5 |
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: CSRToELL
USE Sparsekit, ONLY: CSRToMSR
USE Sparsekit, ONLY: CSRTransposeMatVec
USE Sparsekit, ONLY: CSRUnitLowerSolve
USE Sparsekit, ONLY: ELLMatVec
USE Sparsekit, ONLY: MSRMatVec
USE Sparsekit, ONLY: MSRUpperSolve
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4, nnz = 8, maxcol = 3
REAL(DFP) :: a(nnz), am(nnz + 1), ae(n, maxcol), x(n), y(n), wk(n)
INTEGER(I4B) :: ja(nnz), ia(n + 1), jm(nnz + 1), je(n, maxcol), iwk(n + 1)
INTEGER(I4B) :: ndiag, ierr

REAL(DFP) :: al(3), au(7), rhs(3), z(3), sol(3)
INTEGER(I4B) :: jal(3), ial(4), jau(7)

a = [4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP]
ja = [1, 2, 1, 2, 3, 3, 1, 4]
ia = [1, 3, 6, 7, 9]
x = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]

CALL Display("## Step 1: y = A x in CSR format")

CALL CSRMatVec(n, x, y, a, ja, ia)
CALL Display(val=x, msg="x", orient="row", full=.TRUE.)
CALL Display(val=y, msg="y", orient="row", full=.TRUE.)

CALL Display("## Step 2: y = TRANSPOSE(A) x")

! There is no need to build the transposed matrix
CALL CSRTransposeMatVec(n, x, y, a, ja, ia)
CALL Display(val=y, msg="y", orient="row", full=.TRUE.)

CALL Display("## Step 3: y = A x in MSR format")

CALL CSRToMSR(n, a, ja, ia, am, jm, wk, iwk)
CALL MSRMatVec(n, x, y, am, jm)
CALL Display(val=y, msg="y", orient="row", full=.TRUE.)

CALL Display("## Step 4: y = A x in ELL format")

CALL CSRToELL(n, a, ja, ia, maxcol, ae, je, n, ndiag, ierr)
IF (ierr .NE. 0) ERROR STOP "CSRToELL failed"
CALL ELLMatVec(n, x, y, n, ndiag, ae, je)
CALL Display(val=y, msg="y", orient="row", full=.TRUE.)

CALL Display("## Step 5: solve L z = rhs")

! L has ones on the diagonal. The CSR arrays must not contain them.
al = [2.0_DFP, 3.0_DFP, 4.0_DFP]
jal = [1, 1, 2]
ial = [1, 1, 2, 4]

rhs = [13.0_DFP, 40.0_DFP, 110.0_DFP]
CALL CSRUnitLowerSolve(3, z, rhs, al, jal, ial)
CALL Display(val=rhs, msg="rhs", orient="row", full=.TRUE.)
CALL Display(val=z, msg="z", orient="row", full=.TRUE.)

CALL Display("## Step 6: solve U sol = z")

! U is in MSR format. The routine needs the inverse of each diagonal
! element: 1/2, 1/4 and 1/5.
au = [0.5_DFP, 0.25_DFP, 0.2_DFP, 0.0_DFP, 1.0_DFP, 3.0_DFP, 2.0_DFP]
jau = [5, 7, 8, 8, 2, 3, 3]
CALL MSRUpperSolve(3, sol, z, au, jau)

! The steps 5 and 6 together solve L U sol = rhs
CALL Display(val=sol, msg="sol", orient="row", full=.TRUE.)

END PROGRAM main
