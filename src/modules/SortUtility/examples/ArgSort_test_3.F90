!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: ArgSort for empty and size 1 vectors and for many ties

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SortUtility, ONLY: ArgSort
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(13), PARAMETER :: names(4) = [ &
                            "INTROSORT    ", "QUICKSORT    ", &
                            "HEAPSORT     ", "INSERTIONSORT"]
INTEGER(I4B) :: ii, jj

! Test 1: empty vector
BLOCK
  INTEGER(I4B) :: e(0), arg(0)
  arg = ArgSort(e)
  CALL OK(SIZE(arg) .EQ. 0_I4B, "empty vector: default")
  DO jj = 1, SIZE(names)
    arg = ArgSort(e, names(jj))
    CALL OK(SIZE(arg) .EQ. 0_I4B, "empty vector: "//TRIM(names(jj)))
  END DO
END BLOCK

! Test 2: size 1
BLOCK
  REAL(DFP) :: c(1)
  INTEGER(I4B) :: arg(1)
  c = [-2.5_DFP]
  DO jj = 1, SIZE(names)
    arg = ArgSort(c, names(jj))
    CALL OK(arg(1) .EQ. 1_I4B, "size 1: "//TRIM(names(jj)))
  END DO
END BLOCK

! Test 3: long integer vector with ties and negative values
BLOCK
  INTEGER(I4B), PARAMETER :: n = 100
  INTEGER(I4B) :: x(n), y(n), arg(n)
  x = [(MOD(7_I4B * ii, 5_I4B) - 2_I4B, ii=1, n)]
  y = [((ii - 1_I4B) / 20_I4B - 2_I4B, ii=1, n)]
  DO jj = 1, SIZE(names)
    arg = ArgSort(x, names(jj))
    CALL OK(ALL(x(arg) .EQ. y), "ties: "//TRIM(names(jj)))
    CALL OK(ALL([(COUNT(arg .EQ. ii) .EQ. 1, ii=1, n)]), &
            "ties, permutation: "//TRIM(names(jj)))
  END DO
END BLOCK

! Test 4: insertion sort is stable, ties keep their order
BLOCK
  INTEGER(I4B) :: x(6), arg(6)
  x = [2_I4B, 1_I4B, 2_I4B, 1_I4B, 2_I4B, 1_I4B]
  arg = ArgSort(x, "INSERTIONSORT")
  CALL OK(ALL(arg .EQ. [2_I4B, 4_I4B, 6_I4B, 1_I4B, 3_I4B, 5_I4B]), &
          "INSERTIONSORT is stable")
END BLOCK

! Test 5: long real vector in reverse order
BLOCK
  INTEGER(I4B), PARAMETER :: n = 100
  REAL(DFP) :: x(n)
  x = [(0.5_DFP * (n + 1 - ii), ii=1, n)]
  DO jj = 1, SIZE(names)
    CALL OK(ALL(ArgSort(x, names(jj)) .EQ. [(n + 1 - ii, ii=1, n)]), &
            "reverse: "//TRIM(names(jj)))
  END DO
END BLOCK

END PROGRAM main
