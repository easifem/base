!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing LinearSolver_CG on a small symmetric positive definite
! system

PROGRAM main
USE BaseType, ONLY: convOpt => TypeConvergenceOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: LinearSolver_CG
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP) :: mat(3, 3), rhs(3), exact(3)

! mat = [4 1 0; 1 3 1; 0 1 2], exact = [1, 2, 3], rhs = mat * exact
mat = RESHAPE([4.0_DFP, 1.0_DFP, 0.0_DFP, &
               1.0_DFP, 3.0_DFP, 1.0_DFP, &
               0.0_DFP, 1.0_DFP, 2.0_DFP], [3, 3])
exact = [1.0_DFP, 2.0_DFP, 3.0_DFP]
rhs = [6.0_DFP, 10.0_DFP, 8.0_DFP]

! Test 1: CG without a work array, tight tolerance
BLOCK
  REAL(DFP) :: sol(3)
  sol = 0.0_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol, maxIter=10_I4B, &
                       rtol=1.0E-12_DFP, atol=1.0E-14_DFP)
  CALL OK(MAXVAL(ABS(sol - exact)) .LT. tol, "CG1: solution")
END BLOCK

! Test 2: CG with a user work array
BLOCK
  REAL(DFP) :: sol(3), w(3, 3)
  sol = 0.0_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol, w=w, maxIter=10_I4B, &
                       rtol=1.0E-12_DFP, atol=1.0E-14_DFP)
  CALL OK(MAXVAL(ABS(sol - exact)) .LT. tol, "CG2: solution")
END BLOCK

! Test 3: CG with default options
BLOCK
  REAL(DFP) :: sol(3)
  sol = 0.0_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol)
  CALL OK(MAXVAL(ABS(sol - exact)) .LT. 1.0E-4_DFP, &
          "CG1: solution with defaults")
END BLOCK

! Test 4: convergence checked on the solution change
BLOCK
  REAL(DFP) :: sol(3)
  sol = 0.0_DFP
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol, maxIter=10_I4B, &
                       rtol=1.0E-12_DFP, atol=1.0E-14_DFP, &
                       convergenceIn=convOpt%sol)
  CALL OK(MAXVAL(ABS(sol - exact)) .LT. tol, "CG1: convergence in sol")
END BLOCK

! Test 5: an exact initial guess is returned unchanged
BLOCK
  REAL(DFP) :: sol(3)
  sol = exact
  CALL LinearSolver_CG(mat=mat, rhs=rhs, sol=sol)
  CALL OK(ALL(sol .EQ. exact), "CG1: exact initial guess")
END BLOCK

END PROGRAM main
