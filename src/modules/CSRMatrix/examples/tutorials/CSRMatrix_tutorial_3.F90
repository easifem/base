!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Assemble a finite element matrix and solve the system
!
! The problem is -u'' = 2 for 0 < x < 1, with u(0) = 1 and u(1) = 3. The
! solution is u = 1 + 3 x - x^2. The mesh has five elements with two nodes:
!
!   1 --- 2 --- 3 --- 4 --- 5 --- 6
!
! In this problem, the finite element solution is exact at the nodes.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: ApplyDBC
USE CSRMatrix_Method, ONLY: Convert
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: Set
USE CSRMatrix_Method, ONLY: SetSparsity
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tElements = 5  ! number of elements
INTEGER(I4B), PARAMETER :: n = tElements + 1  ! number of nodes
INTEGER(I4B), PARAMETER :: dbc(2) = [1, n]  ! nodes with a given value
REAL(DFP), PARAMETER :: h = 1.0_DFP / tElements  ! length of an element

TYPE(CSRMatrix_) :: mat
REAL(DFP) :: ke(2, 2), force(n), given(n), rhs(n), u(n), x(n)
REAL(DFP), ALLOCATABLE :: dense(:, :)
INTEGER(I4B) :: con(2), iel, ii, info

x = [((ii - 1) * h, ii=1, n)]

CALL Display("## Step 1: set the pattern from the elements")

! Two nodes are connected if they are in the same element
CALL Initiate(obj=mat, nrow=n, ncol=n)
DO iel = 1, tElements
  con = [iel, iel + 1]
  DO ii = 1, SIZE(con)
    CALL SetSparsity(obj=mat, row=con(ii), col=con)
  END DO
END DO
CALL SetSparsity(mat)

CALL Display("## Step 2: add the element matrices")

! Set the values to zero. This is only necessary for a second assembly with
! the same pattern.
CALL Set(obj=mat, VALUE=0.0_DFP)
force = 0.0_DFP
ke = RESHAPE([1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 2]) / h
DO iel = 1, tElements
  con = [iel, iel + 1]
  CALL Add(obj=mat, nodenum=con, VALUE=ke, scale=1.0_DFP)
  ! Each node gets half of the force 2 h of the element
  force(con) = force(con) + h
END DO
CALL Convert(To=dense, From=mat)
CALL Display(val=dense, msg="matrix")

CALL Display("## Step 3: apply the boundary conditions")

! First, move the given values to the right-hand side. This needs the
! columns that ApplyDBC sets to zero, so do it before ApplyDBC.
given = 0.0_DFP
given(dbc) = [1.0_DFP, 3.0_DFP]
rhs = force
CALL MatVec(obj=mat, x=given, y=rhs, addContribution=.TRUE., &
            scale=-1.0_DFP)
rhs(dbc) = given(dbc)

! Then set the rows and the columns to zero, and the diagonal to one. A
! symmetric matrix stays symmetric.
CALL ApplyDBC(obj=mat, dbcptrs=dbc)
CALL Convert(To=dense, From=mat)
CALL Display(val=dense, msg="matrix with the boundary conditions")

CALL Display("## Step 4: solve with the direct solver")

! LinSolve uses SuperLU. It factors the matrix and keeps the factors.
CALL LinSolve(X=u, A=mat, B=rhs, info=info)
CALL Display(val=info, msg="info, 0 is success = ")
CALL Display(val=u, msg="solution", orient="row")
CALL Display(val=1.0_DFP + 3.0_DFP * x - x**2, msg="exact", orient="row")

CALL Display("## Step 5: solve again with another right-hand side")

! Now the boundary values are zero. The matrix is the same, so use the old
! factors. This is much faster than a new factorization.
rhs = force
rhs(dbc) = 0.0_DFP
CALL LinSolve(X=u, A=mat, B=rhs, isFactored=.TRUE., info=info)
CALL Display(val=info, msg="info, 0 is success = ")
CALL Display(val=u, msg="solution", orient="row")
CALL Display(val=x - x**2, msg="exact", orient="row")

! This also releases the factors
CALL DEALLOCATE(mat)

END PROGRAM main
