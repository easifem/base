!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: LinearSolver_CG with relativeToRHS checks the starting residual

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: LinearSolver_CG
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: mat(3, 3), rhs(3), exact(3)

! mat = [4 1 0; 1 3 1; 0 1 2], exact = [1, 2, 3], rhs = mat * exact
mat = RESHAPE([4.0_DFP, 1.0_DFP, 0.0_DFP, &
               1.0_DFP, 3.0_DFP, 1.0_DFP, &
               0.0_DFP, 1.0_DFP, 2.0_DFP], [3, 3])
exact = [1.0_DFP, 2.0_DFP, 3.0_DFP]
rhs = [6.0_DFP, 10.0_DFP, 8.0_DFP]

! Test 1: exact initial guess, the solver returns at once
! (the starting residual is zero, so no 0/0 step is taken)
BLOCK
  REAL(DFP) :: sol(3), w(3, 3)
  sol = exact
  w = 1.0E+30_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol, w=w, maxIter=3_I4B, &
                       rtol=1.0E-12_DFP, atol=1.0E-14_DFP, &
                       relativeToRHS=.TRUE.)
  CALL OK(ALL(sol .EQ. exact), &
          "CG2: relativeToRHS, exact guess is kept")
END BLOCK

! Test 2: zero initial guess, the solver must iterate
BLOCK
  REAL(DFP) :: sol(3), w(3, 3)
  sol = 0.0_DFP
  w = 0.0_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol, w=w, maxIter=3_I4B, &
                       rtol=1.0E-12_DFP, atol=1.0E-14_DFP, &
                       relativeToRHS=.TRUE.)
  CALL OK(MAXVAL(ABS(sol - exact)) .LT. 1.0E-8_DFP, &
          "CG2: relativeToRHS, zero guess is solved")
END BLOCK

END PROGRAM main
