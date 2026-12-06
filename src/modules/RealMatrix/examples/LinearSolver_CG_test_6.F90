!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: LinearSolver_CG does at most maxIter iterations

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: LinearSolver_CG
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: mat(3, 3), rhs(3), sol1(3)

! mat = [4 1 0; 1 3 1; 0 1 2], exact = [1, 2, 3], rhs = mat * exact
mat = RESHAPE([4.0_DFP, 1.0_DFP, 0.0_DFP, &
               1.0_DFP, 3.0_DFP, 1.0_DFP, &
               0.0_DFP, 1.0_DFP, 2.0_DFP], [3, 3])
rhs = [6.0_DFP, 10.0_DFP, 8.0_DFP]

! One CG step from sol = 0: r0 = rhs, mat * r0 = [34, 44, 26],
! alpha = (r0 . r0) / (r0 . mat * r0) = 200 / 852, sol1 = alpha * r0
sol1 = (200.0_DFP / 852.0_DFP) * rhs

! Test 1: maxIter = 1 does exactly one step (CG2)
BLOCK
  REAL(DFP) :: sol(3), w(3, 3)
  sol = 0.0_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol, w=w, maxIter=1_I4B, &
                       rtol=1.0E-12_DFP, atol=1.0E-14_DFP)
  CALL OK(MAXVAL(ABS(sol - sol1)) .LT. 1.0E-12_DFP, &
          "CG2: maxIter = 1 does one step")
END BLOCK

! Test 2: maxIter = 1 does exactly one step (CG1)
BLOCK
  REAL(DFP) :: sol(3)
  sol = 0.0_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol, maxIter=1_I4B, &
                       rtol=1.0E-12_DFP, atol=1.0E-14_DFP)
  CALL OK(MAXVAL(ABS(sol - sol1)) .LT. 1.0E-12_DFP, &
          "CG1: maxIter = 1 does one step")
END BLOCK

! Test 3: maxIter = 0 leaves sol unchanged
BLOCK
  REAL(DFP) :: sol(3), w(3, 3)
  sol = 0.0_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol, w=w, maxIter=0_I4B, &
                       rtol=1.0E-12_DFP, atol=1.0E-14_DFP)
  CALL OK(ALL(sol .EQ. 0.0_DFP), "CG2: maxIter = 0 does no step")
END BLOCK

END PROGRAM main
