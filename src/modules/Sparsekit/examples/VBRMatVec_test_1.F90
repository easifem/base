!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Product of a VBR matrix and a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: VBRMatVec
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: the rows and columns are divided into blocks of size 2 and 1
!   | 1 2 | 5 |
!   | 3 4 | 6 |
!   |-----|---|
!   | 0 0 | 7 |
BLOCK
  REAL(DFP) :: a(7), x(3), b(3)
  INTEGER(I4B) :: ia(3), ja(3), kvstr(3), kvstc(3)

  a = [1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]
  ja = [1, 2, 2]
  ia = [1, 3, 4]
  kvstr = [1, 3, 4]
  kvstc = [1, 3, 4]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL VBRMatVec(2, 2, ia, ja, a, kvstr, kvstc, x, b)
  CALL OK(ALL(ABS(b - [20.0_DFP, 29.0_DFP, 21.0_DFP]) .LT. tol), &
          "square matrix")
END BLOCK

! Test 2: one block row and two block columns
!   | 1 | 2 3 |
!   | 4 | 5 6 |
BLOCK
  REAL(DFP) :: a(6), x(3), b(2)
  INTEGER(I4B) :: ia(2), ja(2), kvstr(2), kvstc(3)

  a = [1.0_DFP, 4.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP]
  ja = [1, 2]
  ia = [1, 3]
  kvstr = [1, 3]
  kvstc = [1, 2, 4]
  x = 1.0_DFP
  CALL VBRMatVec(1, 2, ia, ja, a, kvstr, kvstc, x, b)
  CALL OK(ALL(ABS(b - [6.0_DFP, 15.0_DFP]) .LT. tol), &
          "rectangular matrix")
END BLOCK

END PROGRAM main
