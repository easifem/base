!> author: Shion Shimizu
! date: 2026-12-02
! summary: LinSolve with SuperLU, transpose solve and options
!
! Description:
!   A small non-symmetric matrix is solved with `isTranspose = .TRUE.`
!   (transpose(A) x = b) and with SuperLU options that differ from the
!   defaults: natural column ordering, no equilibration, no iterative
!   refinement and the condition number estimate. The residual is
!   checked after each solve.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SuperLUInterface, ONLY: colperm_t
USE SuperLUInterface, ONLY: IterRefine_t
USE SuperLUInterface, ONLY: yes_no_t
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: A(7) = [4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, &
                                3.0_DFP, 1.0_DFP, 6.0_DFP]
INTEGER(I4B), PARAMETER :: IA(4) = [1, 3, 5, 8]
INTEGER(I4B), PARAMETER :: JA(7) = [1, 3, 1, 2, 1, 2, 3]
REAL(DFP), PARAMETER :: Ad(3, 3) = RESHAPE([ &
                        4.0_DFP, 2.0_DFP, 3.0_DFP, &
                        0.0_DFP, 5.0_DFP, 1.0_DFP, &
                        1.0_DFP, 0.0_DFP, 6.0_DFP], [3, 3])
!! dense copy of the CSR matrix, given column by column

! Test 1: transpose solve, transpose(A) x = b
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: x(3), b(3)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, isTranspose=.TRUE._LGT, info=info)
  CALL OK(info .EQ. 0, "transpose: info")
  CALL OK(MAXVAL(ABS(MATMUL(TRANSPOSE(Ad), x) - b)) .LT. tol, &
          "transpose: transpose(A) x = b")

  ! the stored factors are used for a transpose solve again
  b = [-2.0_DFP, 0.0_DFP, 1.0_DFP]
  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, isTranspose=.TRUE._LGT, &
                isFactored=.TRUE._LGT, info=info)
  CALL OK(info .EQ. 0, "transpose, stored factors: info")
  CALL OK(MAXVAL(ABS(MATMUL(TRANSPOSE(Ad), x) - b)) .LT. tol, &
          "transpose, stored factors: transpose(A) x = b")

  ! the same factors solve A x = b
  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, isTranspose=.FALSE._LGT, &
                isFactored=.TRUE._LGT, info=info)
  CALL OK(info .EQ. 0, "no transpose, stored factors: info")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, x) - b)) .LT. tol, &
          "no transpose, stored factors: A x = b")

  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: options that differ from the defaults
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: x(3), b(3)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, colPerm=colperm_t%NATURAL, &
                equil=yes_no_t%NO, iterRefine=IterRefine_t%NOREFINE, &
                conditionNumber=yes_no_t%YES, diagPivotThresh=0.5_DFP, &
                info=info)
  CALL OK(info .EQ. 0, "options: info")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, x) - b)) .LT. tol, "options: A x = b")
  CALL OK(mat%slu%rcond .GT. 0.0_DFP, "options: rcond is estimated")

  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main
