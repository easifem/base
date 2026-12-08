!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: LinSolve with SuperLU rejects b and x of a wrong size
!
! Description:
!   LinSolve is called on a 3x3 matrix with a right-hand side `b` or a
!   solution `x` whose size does not match the matrix, and in LinSolve2
!   with `x` that has more columns than `b`. Each call must write an
!   error message, return `info = -1` and leave `x` (or `b`) unchanged.
!   A correct call after a rejected one must still solve the system.
!   Before the fix the sizes were not checked, and SuperLU read and
!   wrote out of bounds (easifem/base#705). The error messages on
!   stderr are expected.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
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

! Test 1: LinSolve1, b is too short
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: x(3), b(2)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b = [1.0_DFP, 2.0_DFP]
  x = 7.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, info=info)
  CALL OK(info .EQ. -1, "LinSolve1, SIZE(b) = 2: info = -1")
  CALL OK(ALL(x .EQ. 7.0_DFP), "LinSolve1, SIZE(b) = 2: x unchanged")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: LinSolve1, x is too long; a correct call still works
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: x(4), y(3), b(3)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  x = 7.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, info=info)
  CALL OK(info .EQ. -1, "LinSolve1, SIZE(x) = 4: info = -1")
  CALL OK(ALL(x .EQ. 7.0_DFP), "LinSolve1, SIZE(x) = 4: x unchanged")

  y = 0.0_DFP
  CALL LinSolve(x=y, a=mat, b=b, info=info)
  CALL OK(info .EQ. 0, "LinSolve1 after a rejected call: info = 0")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, y) - b)) .LT. tol, &
          "LinSolve1 after a rejected call: A x = b")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: LinSolve2, x has more columns than b
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: x(3, 3), b(3, 2)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b(:, 2) = [-1.0_DFP, 0.5_DFP, 4.0_DFP]
  x = 7.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, info=info)
  CALL OK(info .EQ. -1, "LinSolve2, SIZE(x, 2) = 3: info = -1")
  CALL OK(ALL(x .EQ. 7.0_DFP), "LinSolve2, SIZE(x, 2) = 3: x unchanged")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: LinSolve3, b is too long
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: b(4)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b = 7.0_DFP
  CALL LinSolve(a=mat, b=b, info=info)
  CALL OK(info .EQ. -1, "LinSolve3, SIZE(b) = 4: info = -1")
  CALL OK(ALL(b .EQ. 7.0_DFP), "LinSolve3, SIZE(b) = 4: b unchanged")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 5: LinSolve4, b has too few rows
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: b(2, 2)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b = 7.0_DFP
  CALL LinSolve(a=mat, b=b, info=info)
  CALL OK(info .EQ. -1, "LinSolve4, SIZE(b, 1) = 2: info = -1")
  CALL OK(ALL(b .EQ. 7.0_DFP), "LinSolve4, SIZE(b, 1) = 2: b unchanged")
  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main
