!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a variable block row matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: VBRToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(9)
INTEGER(I4B) :: ja(9), ia(4), ierr

! The matrix in the tests is
!   | 1 2 5 |
!   | 3 4 6 |
!   | 0 0 7 |

! Test 1: two block rows and two block columns, without zeros
BLOCK
  REAL(DFP) :: b(7)
  INTEGER(I4B) :: kvstr(3), kvstc(3), ib(3), jb(3), kb(4)

  kvstr = [1, 3, 4]
  kvstc = [1, 3, 4]
  ib = [1, 3, 4]
  jb = [1, 2, 2]
  kb = [1, 5, 7, 8]
  b = [1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]
  CALL VBRToCSR(ia, ja, a, 2, kvstr, kvstc, ib, jb, kb, b, 7, ierr)
  CALL OK(ierr .EQ. 0, "success")
  CALL OK(ALL(ABS(a(1:7) - &
              [1.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 4.0_DFP, 6.0_DFP, &
                7.0_DFP]) .LT. tol), &
          "values")
  CALL OK(ALL(ja(1:7) .EQ. [1, 2, 3, 1, 2, 3, 3]), &
          "column indices")
  CALL OK(ALL(ia .EQ. [1, 4, 7, 8]), &
          "row starts")
END BLOCK

! Test 2: one block column. The result keeps the zeros of the second block.
BLOCK
  REAL(DFP) :: b(9)
  INTEGER(I4B) :: kvstr(3), kvstc(2), ib(3), jb(2), kb(3)

  kvstr = [1, 3, 4]
  kvstc = [1, 4]
  ib = [1, 2, 3]
  jb = [1, 1]
  kb = [1, 7, 10]
  b = [1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 0.0_DFP, &
    0.0_DFP, 7.0_DFP]
  CALL VBRToCSR(ia, ja, a, 2, kvstr, kvstc, ib, jb, kb, b, 9, ierr)
  CALL OK(ierr .EQ. 0, "zeros in a block: success")
  CALL OK(ALL(ABS(a - &
              [1.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 4.0_DFP, 6.0_DFP, &
                0.0_DFP, 0.0_DFP, 7.0_DFP]) .LT. tol), &
          "zeros in a block: values")
  CALL OK(ALL(ja .EQ. [1, 2, 3, 1, 2, 3, 1, 2, 3]), &
          "zeros in a block: column indices")
  CALL OK(ALL(ia .EQ. [1, 4, 7, 10]), &
          "zeros in a block: row starts")
END BLOCK

END PROGRAM main
