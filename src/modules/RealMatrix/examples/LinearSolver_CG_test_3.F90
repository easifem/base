!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: LinearSolver_CG that recomputes the residual every few steps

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

! Test 1: restartAfter = 2 still solves a 3 x 3 system in 3 steps
BLOCK
  REAL(DFP) :: sol(3)
  sol = 0.0_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol, maxIter=3_I4B, &
                       rtol=1.0E-12_DFP, atol=1.0E-14_DFP, &
                       restartAfter=2_I4B)
  CALL OK(MAXVAL(ABS(sol - exact)) .LT. 1.0E-8_DFP, &
          "CG1: restartAfter solution")
END BLOCK

END PROGRAM main
