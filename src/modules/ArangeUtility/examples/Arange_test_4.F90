!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Arange for integer ranges near the limits of the kind

PROGRAM main
USE ArangeUtility, ONLY: Arange
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: INT8, the count does not fit in INT8
BLOCK
  INTEGER(INT8), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii

  ans = Arange(0_INT8, 127_INT8)
  CALL OK(SIZE(ans) .EQ. 128, "INT8, 0 to 127: size")
  CALL OK(ALL(INT(ans, I4B) .EQ. [(ii, ii=0, SIZE(ans) - 1)]), &
          "INT8, 0 to 127: values")
END BLOCK

! Test 2: INT8, iend - istart does not fit in INT8
BLOCK
  INTEGER(INT8), ALLOCATABLE :: ans(:)
  LOGICAL :: isok

  ans = Arange(-100_INT8, 100_INT8, 50_INT8)
  isok = SIZE(ans) .EQ. 5
  CALL OK(isok, "INT8, -100 to 100: size")
  IF (isok) CALL OK(ALL(INT(ans, I4B) .EQ. [-100, -50, 0, 50, 100]), &
                    "INT8, -100 to 100: values")

  ans = Arange(100_INT8, -100_INT8, -100_INT8)
  isok = SIZE(ans) .EQ. 3
  CALL OK(isok, "INT8, 100 to -100: size")
  IF (isok) CALL OK(ALL(INT(ans, I4B) .EQ. [100, 0, -100]), &
                    "INT8, 100 to -100: values")
END BLOCK

! Test 3: INT16
BLOCK
  INTEGER(INT16), ALLOCATABLE :: ans(:)
  LOGICAL :: isok

  ans = Arange(0_INT16, 32767_INT16)
  isok = SIZE(ans) .EQ. 32768
  CALL OK(isok, "INT16, 0 to 32767: size")
  IF (isok) CALL OK(INT(ans(32768), I4B) .EQ. 32767, &
                    "INT16, 0 to 32767: last value")
END BLOCK

! Test 4: INT32
BLOCK
  INTEGER(INT32), ALLOCATABLE :: ans(:)
  LOGICAL :: isok

  ans = Arange(-2000000000_INT32, 2000000000_INT32, 1000000000_INT32)
  isok = SIZE(ans) .EQ. 5
  CALL OK(isok, "INT32, -2e9 to 2e9: size")
  IF (isok) CALL OK(ALL(ans .EQ. [-2000000000_INT32, -1000000000_INT32, &
                                  0_INT32, 1000000000_INT32, &
                                  2000000000_INT32]), &
                    "INT32, -2e9 to 2e9: values")
END BLOCK
END PROGRAM main
