!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: QuickSort for 4 vectors with a real key
!
! Description:
!   Covers RRRI, RRIR, RRII, RIRR, RIRI, RIIR and RIII. The vectors have
!   40 entries, so the partitioning part of the sort is used.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SortUtility, ONLY: QuickSort
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 40
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B) :: key(n), row(n), sortedRow(n), ii

! key is a permutation of 1..40, row is the original row number
row = [(ii, ii=1, n)]
key = [(MOD(37_I4B * ii, 41_I4B), ii=1, n)]

! after the sort, row ii holds the original row sortedRow(ii)
DO ii = 1, n
  sortedRow(key(ii)) = ii
END DO

! Test 1: real, real, real, integer
BLOCK
  REAL(DFP) :: v1(n), v2(n), v3(n)
  INTEGER(I4B) :: v4(n)
  v1 = 0.5_DFP * key - 10.0_DFP
  v2 = REAL(row, DFP)
  v3 = 10.0_DFP * row
  v4 = 100_I4B * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(v1, v2, v3, REAL(v4, DFP), "RRRI")
END BLOCK

! Test 2: real, real, integer, real
BLOCK
  REAL(DFP) :: v1(n), v2(n), v4(n)
  INTEGER(I4B) :: v3(n)
  v1 = 0.5_DFP * key - 10.0_DFP
  v2 = REAL(row, DFP)
  v3 = 10_I4B * row
  v4 = 100.0_DFP * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(v1, v2, REAL(v3, DFP), v4, "RRIR")
END BLOCK

! Test 3: real, real, integer, integer
BLOCK
  REAL(DFP) :: v1(n), v2(n)
  INTEGER(I4B) :: v3(n), v4(n)
  v1 = 0.5_DFP * key - 10.0_DFP
  v2 = REAL(row, DFP)
  v3 = 10_I4B * row
  v4 = 100_I4B * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(v1, v2, REAL(v3, DFP), REAL(v4, DFP), "RRII")
END BLOCK

! Test 4: real, integer, real, real
BLOCK
  REAL(DFP) :: v1(n), v3(n), v4(n)
  INTEGER(I4B) :: v2(n)
  v1 = 0.5_DFP * key - 10.0_DFP
  v2 = row
  v3 = 10.0_DFP * row
  v4 = 100.0_DFP * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(v1, REAL(v2, DFP), v3, v4, "RIRR")
END BLOCK

! Test 5: real, integer, real, integer
BLOCK
  REAL(DFP) :: v1(n), v3(n)
  INTEGER(I4B) :: v2(n), v4(n)
  v1 = 0.5_DFP * key - 10.0_DFP
  v2 = row
  v3 = 10.0_DFP * row
  v4 = 100_I4B * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(v1, REAL(v2, DFP), v3, REAL(v4, DFP), "RIRI")
END BLOCK

! Test 6: real, integer, integer, real
BLOCK
  REAL(DFP) :: v1(n), v4(n)
  INTEGER(I4B) :: v2(n), v3(n)
  v1 = 0.5_DFP * key - 10.0_DFP
  v2 = row
  v3 = 10_I4B * row
  v4 = 100.0_DFP * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(v1, REAL(v2, DFP), REAL(v3, DFP), v4, "RIIR")
END BLOCK

! Test 7: real, integer, integer, integer
BLOCK
  REAL(DFP) :: v1(n)
  INTEGER(I4B) :: v2(n), v3(n), v4(n)
  v1 = 0.5_DFP * key - 10.0_DFP
  v2 = row
  v3 = 10_I4B * row
  v4 = 100_I4B * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(v1, REAL(v2, DFP), REAL(v3, DFP), REAL(v4, DFP), "RIII")
END BLOCK

CONTAINS

! check that the key is sorted and that the other vectors follow it
SUBROUTINE Check(v1, v2, v3, v4, label)
  REAL(DFP), INTENT(IN) :: v1(:), v2(:), v3(:), v4(:)
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(ALL(ABS(v1 - (0.5_DFP * row - 10.0_DFP)) .LT. tol), &
          label//": vect1 is sorted")
  CALL OK(ALL(ABS(v2 - sortedRow) .LT. tol), &
          label//": vect2 follows vect1")
  CALL OK(ALL(ABS(v3 - 10.0_DFP * sortedRow) .LT. tol), &
          label//": vect3 follows vect1")
  CALL OK(ALL(ABS(v4 - 100.0_DFP * sortedRow) .LT. tol), &
          label//": vect4 follows vect1")
END SUBROUTINE Check

END PROGRAM main
