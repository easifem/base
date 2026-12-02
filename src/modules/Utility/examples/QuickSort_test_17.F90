!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: QuickSort for several vectors on a part of the vectors

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SortUtility, ONLY: QuickSort
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 8
INTEGER(I4B) :: key(n), row(n), keyPart(n), rowPart(n)
INTEGER(I4B) :: ii

key = [4_I4B, 8_I4B, 9_I4B, 6_I4B, 1_I4B, 7_I4B, 3_I4B, 2_I4B]
row = [(ii, ii=1, n)]

! key and row after sorting the rows 3:6
keyPart = [4_I4B, 8_I4B, 1_I4B, 6_I4B, 7_I4B, 9_I4B, 3_I4B, 2_I4B]
rowPart = [1_I4B, 2_I4B, 5_I4B, 4_I4B, 6_I4B, 3_I4B, 7_I4B, 8_I4B]

! Test 1: two vectors, only the rows 3:6 are sorted
BLOCK
  INTEGER(I4B) :: v1(n), v2(n)
  v1 = key
  v2 = row
  CALL QuickSort(v1, v2, 3_I4B, 6_I4B)
  CALL OK(ALL(v1 .EQ. keyPart), "two vectors: vect1(3:6) is sorted")
  CALL OK(ALL(v2 .EQ. rowPart), "two vectors: vect2 follows vect1")
END BLOCK

! Test 2: three vectors, only the rows 3:6 are sorted
BLOCK
  REAL(DFP) :: v1(n)
  INTEGER(I4B) :: v2(n), v3(n)
  v1 = REAL(key, DFP)
  v2 = row
  v3 = -row
  CALL QuickSort(v1, v2, v3, 3_I4B, 6_I4B)
  CALL OK(ALL(NINT(v1) .EQ. keyPart), "three vectors: vect1(3:6) is sorted")
  CALL OK(ALL(v2 .EQ. rowPart), "three vectors: vect2 follows vect1")
  CALL OK(ALL(v3 .EQ. -rowPart), "three vectors: vect3 follows vect1")
END BLOCK

! Test 3: four vectors, only the rows 3:6 are sorted
BLOCK
  INTEGER(I4B) :: v1(n), v2(n), v3(n)
  REAL(DFP) :: v4(n)
  v1 = key
  v2 = row
  v3 = -row
  v4 = REAL(row, DFP)
  CALL QuickSort(v1, v2, v3, v4, 3_I4B, 6_I4B)
  CALL OK(ALL(v1 .EQ. keyPart), "four vectors: vect1(3:6) is sorted")
  CALL OK(ALL(v2 .EQ. rowPart), "four vectors: vect2 follows vect1")
  CALL OK(ALL(v3 .EQ. -rowPart), "four vectors: vect3 follows vect1")
  CALL OK(ALL(NINT(v4) .EQ. rowPart), "four vectors: vect4 follows vect1")
END BLOCK

! Test 4: low = high and low > high do nothing
BLOCK
  INTEGER(I4B) :: v1(n), v2(n), v3(n), v4(n)
  v1 = key
  v2 = row
  v3 = row
  v4 = row
  CALL QuickSort(v1, 5_I4B, 5_I4B)
  CALL QuickSort(v1, v2, 5_I4B, 5_I4B)
  CALL QuickSort(v1, v2, v3, 5_I4B, 5_I4B)
  CALL QuickSort(v1, v2, v3, v4, 5_I4B, 5_I4B)
  CALL OK(ALL(v1 .EQ. key), "low = high: vect1 is not changed")
  CALL OK(ALL(v2 .EQ. row) .AND. ALL(v3 .EQ. row) .AND. &
          ALL(v4 .EQ. row), "low = high: other vectors are not changed")

  CALL QuickSort(v1, 6_I4B, 2_I4B)
  CALL QuickSort(v1, v2, 6_I4B, 2_I4B)
  CALL QuickSort(v1, v2, v3, 6_I4B, 2_I4B)
  CALL QuickSort(v1, v2, v3, v4, 6_I4B, 2_I4B)
  CALL OK(ALL(v1 .EQ. key), "low > high: vect1 is not changed")
  CALL OK(ALL(v2 .EQ. row) .AND. ALL(v3 .EQ. row) .AND. &
          ALL(v4 .EQ. row), "low > high: other vectors are not changed")
END BLOCK

! Test 5: empty vectors
BLOCK
  INTEGER(I4B) :: v1(0), v2(0), v3(0), v4(0)
  CALL QuickSort(v1, v2, 1_I4B, 0_I4B)
  CALL QuickSort(v1, v2, v3, 1_I4B, 0_I4B)
  CALL QuickSort(v1, v2, v3, v4, 1_I4B, 0_I4B)
  CALL OK(SIZE(v1) .EQ. 0_I4B, "empty vectors")
END BLOCK

! Test 6: many ties in the key, the rows stay together
BLOCK
  INTEGER(I4B), PARAMETER :: m = 100
  INTEGER(I4B) :: v1(m), v2(m)
  v1 = [(MOD(7_I4B * ii, 5_I4B), ii=1, m)]
  v2 = [(ii, ii=1, m)]
  CALL QuickSort(v1, v2, 1_I4B, m)
  CALL OK(ALL(v1 .EQ. [((ii - 1_I4B) / 20_I4B, ii=1, m)]), &
          "ties: vect1 is sorted")
  CALL OK(ALL(v1 .EQ. MOD(7_I4B * v2, 5_I4B)), "ties: rows stay together")
  CALL OK(ALL([(COUNT(v2 .EQ. ii) .EQ. 1, ii=1, m)]), &
          "ties: vect2 is a permutation")
END BLOCK

END PROGRAM main
