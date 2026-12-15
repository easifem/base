!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: QuickSort for 3 vectors, the remaining type combinations
!
! Description:
!   Covers IRR, IRI, RRI, RIR and RII. The vectors have 40 entries, so
!   the partitioning part of the sort is used.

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

! Test 1: integer, real, real
BLOCK
  INTEGER(I4B) :: v1(n)
  REAL(DFP) :: v2(n), v3(n)
  v1 = key
  v2 = REAL(row, DFP)
  v3 = 10.0_DFP * row
  CALL QuickSort(v1, v2, v3, 1_I4B, n)
  CALL Check(REAL(v1, DFP), v2, v3, "IRR")
END BLOCK

! Test 2: integer, real, integer
BLOCK
  INTEGER(I4B) :: v1(n), v3(n)
  REAL(DFP) :: v2(n)
  v1 = key
  v2 = REAL(row, DFP)
  v3 = 10_I4B * row
  CALL QuickSort(v1, v2, v3, 1_I4B, n)
  CALL Check(REAL(v1, DFP), v2, REAL(v3, DFP), "IRI")
END BLOCK

! Test 3: real, real, integer
BLOCK
  INTEGER(I4B) :: v3(n)
  REAL(DFP) :: v1(n), v2(n)
  v1 = REAL(key, DFP)
  v2 = REAL(row, DFP)
  v3 = 10_I4B * row
  CALL QuickSort(v1, v2, v3, 1_I4B, n)
  CALL Check(v1, v2, REAL(v3, DFP), "RRI")
END BLOCK

! Test 4: real, integer, real
BLOCK
  INTEGER(I4B) :: v2(n)
  REAL(DFP) :: v1(n), v3(n)
  v1 = REAL(key, DFP)
  v2 = row
  v3 = 10.0_DFP * row
  CALL QuickSort(v1, v2, v3, 1_I4B, n)
  CALL Check(v1, REAL(v2, DFP), v3, "RIR")
END BLOCK

! Test 5: real, integer, integer
BLOCK
  INTEGER(I4B) :: v2(n), v3(n)
  REAL(DFP) :: v1(n)
  v1 = REAL(key, DFP)
  v2 = row
  v3 = 10_I4B * row
  CALL QuickSort(v1, v2, v3, 1_I4B, n)
  CALL Check(v1, REAL(v2, DFP), REAL(v3, DFP), "RII")
END BLOCK

CONTAINS

! check that the key is 1..n and that vect2 and vect3 follow it
SUBROUTINE Check(v1, v2, v3, label)
  REAL(DFP), INTENT(IN) :: v1(:), v2(:), v3(:)
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(ALL(ABS(v1 - row) .LT. tol), label//": vect1 is sorted")
  CALL OK(ALL(ABS(v2 - sortedRow) .LT. tol), &
          label//": vect2 follows vect1")
  CALL OK(ALL(ABS(v3 - 10.0_DFP * sortedRow) .LT. tol), &
          label//": vect3 follows vect1")
END SUBROUTINE Check

END PROGRAM main
