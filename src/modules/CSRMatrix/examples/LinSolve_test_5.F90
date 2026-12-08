!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: LinSolve with SuperLU, options on a later call
!
! Description:
!   Regression test of issue 999. Before the fix, LinSolve with a
!   matrix b (LinSolve2 and LinSolve4) and LinSolve with the solution
!   in b (LinSolve3) used the solver options of the first call only.
!   Options given on a later call were ignored. Now all four LinSolve
!   routines apply the options at every call. The test solves twice
!   and gives new options on the second call. It checks the stored
!   options and the residual |A x - b|.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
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

! Test 1: LinSolve2, new options with the stored factors
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: x(3, 2), b(3, 2)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b(:, 2) = [3.0_DFP, 2.0_DFP, 1.0_DFP]
  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, info=info)
  CALL OK(info .EQ. 0, "LinSolve2, first call: info")

  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, isFactored=.TRUE._LGT, &
                iterRefine=IterRefine_t%NOREFINE, &
                diagPivotThresh=0.5_DFP, info=info)
  CALL OK(info .EQ. 0, "LinSolve2, stored factors: info")
  CALL OK(mat%slu%options%IterRefine .EQ. IterRefine_t%NOREFINE, &
          "LinSolve2, stored factors: iterRefine is applied")
  CALL OK(ABS(mat%slu%options%DiagPivotThresh - 0.5_DFP) .LT. tol, &
          "LinSolve2, stored factors: diagPivotThresh is applied")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, x) - b)) .LT. tol, &
          "LinSolve2, stored factors: A x = b")

  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: LinSolve2, condition number asked on the second call only
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: x(3, 2), b(3, 2)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b(:, 2) = [3.0_DFP, 2.0_DFP, 1.0_DFP]
  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, info=info)

  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, isFactored=.FALSE._LGT, &
                conditionNumber=yes_no_t%YES, info=info)
  CALL OK(info .EQ. 0, "LinSolve2, factored again: info")
  CALL OK(mat%slu%rcond .GT. 0.0_DFP, &
          "LinSolve2, factored again: rcond is estimated")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, x) - b)) .LT. tol, &
          "LinSolve2, factored again: A x = b")

  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: LinSolve3, new options with the stored factors
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: b(3), b0(3)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b0 = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b = b0
  CALL LinSolve(a=mat, b=b, info=info)

  b = b0
  CALL LinSolve(a=mat, b=b, isFactored=.TRUE._LGT, &
                iterRefine=IterRefine_t%NOREFINE, info=info)
  CALL OK(info .EQ. 0, "LinSolve3, stored factors: info")
  CALL OK(mat%slu%options%IterRefine .EQ. IterRefine_t%NOREFINE, &
          "LinSolve3, stored factors: iterRefine is applied")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, b) - b0)) .LT. tol, &
          "LinSolve3, stored factors: A x = b")

  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: LinSolve4, new options when the matrix is factored again
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: b(3, 2), b0(3, 2)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b0(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b0(:, 2) = [3.0_DFP, 2.0_DFP, 1.0_DFP]
  b = b0
  CALL LinSolve(a=mat, b=b, info=info)

  b = b0
  CALL LinSolve(a=mat, b=b, isFactored=.FALSE._LGT, &
                diagPivotThresh=0.5_DFP, info=info)
  CALL OK(info .EQ. 0, "LinSolve4, factored again: info")
  CALL OK(ABS(mat%slu%options%DiagPivotThresh - 0.5_DFP) .LT. tol, &
          "LinSolve4, factored again: diagPivotThresh is applied")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, b) - b0)) .LT. tol, &
          "LinSolve4, factored again: A x = b")

  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main
