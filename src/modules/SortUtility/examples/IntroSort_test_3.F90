!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: IntroSort on input that reaches the heap sort fallback
!
! Description:
!   Constant input splits off one entry at each level, so the recursion
!   depth is used up and `HeapSort` sorts the rest. Sizes 15, 16 and 17
!   are around the limit below which insertion sort is used.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SortUtility, ONLY: IntroSort
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ii

! Test 1: integer, constant vector
BLOCK
  INTEGER(I4B) :: a(200)
  a = 7_I4B
  CALL IntroSort(a)
  CALL OK(ALL(a .EQ. 7_I4B), "constant vector")
END BLOCK

! Test 2: integer, two values only
BLOCK
  INTEGER(I4B) :: a(200)
  a = [(MOD(ii, 2_I4B), ii=1, 200)]
  CALL IntroSort(a)
  CALL OK(ALL(a(1:100) .EQ. 0_I4B) .AND. ALL(a(101:200) .EQ. 1_I4B), &
          "two values")
END BLOCK

! Test 3: real, organ-pipe vector [1, ..., k, k, ..., 1]
BLOCK
  INTEGER(I4B), PARAMETER :: k = 100
  REAL(DFP) :: r(2 * k), y(2 * k)
  r = [[(REAL(ii, DFP), ii=1, k)], [(REAL(ii, DFP), ii=k, 1, -1)]]
  y = [(REAL((ii + 1) / 2, DFP), ii=1, 2 * k)]
  CALL IntroSort(r)
  CALL OK(ALL(r .EQ. y), "organ-pipe vector")
END BLOCK

! Test 4: sizes around the insertion sort limit
BLOCK
  INTEGER(I4B) :: a(17), n
  DO n = 15, 17
    a(1:n) = [(n + 1_I4B - ii, ii=1, n)]
    CALL IntroSort(a(1:n))
    CALL OK(ALL(a(1:n) .EQ. [(ii, ii=1, n)]), "size near the limit")
  END DO
END BLOCK

! Test 5: a section with a stride, the other entries are not changed
BLOCK
  INTEGER(I4B) :: a(40)
  a = [(41_I4B - ii, ii=1, 40)]
  CALL IntroSort(a(1:39:2))
  CALL OK(ALL(a(1:39:2) .EQ. [(2_I4B * ii, ii=1, 20)]), &
          "section is sorted")
  CALL OK(ALL(a(2:40:2) .EQ. [(41_I4B - 2_I4B * ii, ii=1, 20)]), &
          "other entries are not changed")
END BLOCK

END PROGRAM main
