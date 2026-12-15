!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: QuickSort for 4 vectors with an integer key
!
! Description:
!   Covers IIIR, IIRI, IIRR, IRRR, IRRI and IRII. The vectors have 40
!   entries, so the partitioning part of the sort is used.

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

! Test 1: integer, integer, integer, real
BLOCK
  INTEGER(I4B) :: v1(n), v2(n), v3(n)
  REAL(DFP) :: v4(n)
  v1 = key
  v2 = row
  v3 = 10_I4B * row
  v4 = 100.0_DFP * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(REAL(v1, DFP), REAL(v2, DFP), REAL(v3, DFP), v4, "IIIR")
END BLOCK

! Test 2: integer, integer, real, integer
BLOCK
  INTEGER(I4B) :: v1(n), v2(n), v4(n)
  REAL(DFP) :: v3(n)
  v1 = key
  v2 = row
  v3 = 10.0_DFP * row
  v4 = 100_I4B * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(REAL(v1, DFP), REAL(v2, DFP), v3, REAL(v4, DFP), "IIRI")
END BLOCK

! Test 3: integer, integer, real, real
BLOCK
  INTEGER(I4B) :: v1(n), v2(n)
  REAL(DFP) :: v3(n), v4(n)
  v1 = key
  v2 = row
  v3 = 10.0_DFP * row
  v4 = 100.0_DFP * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(REAL(v1, DFP), REAL(v2, DFP), v3, v4, "IIRR")
END BLOCK

! Test 4: integer, real, real, real
BLOCK
  INTEGER(I4B) :: v1(n)
  REAL(DFP) :: v2(n), v3(n), v4(n)
  v1 = key
  v2 = REAL(row, DFP)
  v3 = 10.0_DFP * row
  v4 = 100.0_DFP * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(REAL(v1, DFP), v2, v3, v4, "IRRR")
END BLOCK

! Test 5: integer, real, real, integer
BLOCK
  INTEGER(I4B) :: v1(n), v4(n)
  REAL(DFP) :: v2(n), v3(n)
  v1 = key
  v2 = REAL(row, DFP)
  v3 = 10.0_DFP * row
  v4 = 100_I4B * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(REAL(v1, DFP), v2, v3, REAL(v4, DFP), "IRRI")
END BLOCK

! Test 6: integer, real, integer, integer
BLOCK
  INTEGER(I4B) :: v1(n), v3(n), v4(n)
  REAL(DFP) :: v2(n)
  v1 = key
  v2 = REAL(row, DFP)
  v3 = 10_I4B * row
  v4 = 100_I4B * row
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, n)
  CALL Check(REAL(v1, DFP), v2, REAL(v3, DFP), REAL(v4, DFP), "IRII")
END BLOCK

CONTAINS

! check that the key is 1..n and that the other vectors follow it
SUBROUTINE Check(v1, v2, v3, v4, label)
  REAL(DFP), INTENT(IN) :: v1(:), v2(:), v3(:), v4(:)
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(ALL(ABS(v1 - row) .LT. tol), label//": vect1 is sorted")
  CALL OK(ALL(ABS(v2 - sortedRow) .LT. tol), &
          label//": vect2 follows vect1")
  CALL OK(ALL(ABS(v3 - 10.0_DFP * sortedRow) .LT. tol), &
          label//": vect3 follows vect1")
  CALL OK(ALL(ABS(v4 - 100.0_DFP * sortedRow) .LT. tol), &
          label//": vect4 follows vect1")
END SUBROUTINE Check

END PROGRAM main
