!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Arange is empty when the increment points away from iend

PROGRAM main
USE ArangeUtility, ONLY: Arange
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the distance is smaller than the size of the increment
CALL OK(SIZE(Arange(5_INT8, 4_INT8, 2_INT8)) .EQ. 0, "INT8, 5 to 4")
CALL OK(SIZE(Arange(4_INT8, 5_INT8, -2_INT8)) .EQ. 0, "INT8, 4 to 5")
CALL OK(SIZE(Arange(5_INT16, 4_INT16, 2_INT16)) .EQ. 0, "INT16, 5 to 4")
CALL OK(SIZE(Arange(4_INT16, 5_INT16, -2_INT16)) .EQ. 0, "INT16, 4 to 5")
CALL OK(SIZE(Arange(5_INT32, 4_INT32, 2_INT32)) .EQ. 0, "INT32, 5 to 4")
CALL OK(SIZE(Arange(4_INT32, 5_INT32, -2_INT32)) .EQ. 0, "INT32, 4 to 5")
CALL OK(SIZE(Arange(5_INT64, 4_INT64, 2_INT64)) .EQ. 0, "INT64, 5 to 4")
CALL OK(SIZE(Arange(4_INT64, 5_INT64, -2_INT64)) .EQ. 0, "INT64, 4 to 5")

! Test 2: the distance is larger than the size of the increment
CALL OK(SIZE(Arange(9_INT32, 4_INT32, 2_INT32)) .EQ. 0, "INT32, 9 to 4")
CALL OK(SIZE(Arange(9_INT64, 4_INT64, 2_INT64)) .EQ. 0, "INT64, 9 to 4")

! Test 3: ranges with one value or more keep their values
BLOCK
  INTEGER(INT32), ALLOCATABLE :: a(:)
  INTEGER(INT64), ALLOCATABLE :: b(:)
  LOGICAL :: isok

  a = Arange(4_INT32, 5_INT32, 2_INT32)
  isok = SIZE(a) .EQ. 1
  IF (isok) isok = a(1) .EQ. 4_INT32
  CALL OK(isok, "INT32, 4 to 5: one value")

  b = Arange(5_INT64, 5_INT64, -2_INT64)
  isok = SIZE(b) .EQ. 1
  IF (isok) isok = b(1) .EQ. 5_INT64
  CALL OK(isok, "INT64, 5 to 5: one value")

  a = Arange(10_INT32, 1_INT32, -4_INT32)
  isok = SIZE(a) .EQ. 3
  IF (isok) isok = ALL(a .EQ. [10_INT32, 6_INT32, 2_INT32])
  CALL OK(isok, "INT32, 10 to 1: three values")

  b = Arange(10_INT64, 1_INT64, -4_INT64)
  isok = SIZE(b) .EQ. 3
  IF (isok) isok = ALL(b .EQ. [10_INT64, 6_INT64, 2_INT64])
  CALL OK(isok, "INT64, 10 to 1: three values")
END BLOCK
END PROGRAM main
