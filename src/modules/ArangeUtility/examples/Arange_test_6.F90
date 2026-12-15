!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Arange for reals does not return values past iend

PROGRAM main
USE ArangeUtility, ONLY: Arange
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: iend is past the last value by more than half an increment
BLOCK
  REAL(REAL64), ALLOCATABLE :: a(:)
  REAL(REAL32), ALLOCATABLE :: b(:)
  LOGICAL :: isok

  a = Arange(0.0_REAL64, 2.6_REAL64, 1.0_REAL64)
  isok = SIZE(a) .EQ. 3
  IF (isok) isok = ALL(ABS(a - [0.0_REAL64, 1.0_REAL64, 2.0_REAL64]) &
                       .LT. 1.0E-10_REAL64)
  CALL OK(isok, "REAL64, 0 to 2.6")

  b = Arange(0.0_REAL32, 2.6_REAL32, 1.0_REAL32)
  isok = SIZE(b) .EQ. 3
  IF (isok) isok = ALL(ABS(b - [0.0_REAL32, 1.0_REAL32, 2.0_REAL32]) &
                       .LT. 1.0E-5_REAL32)
  CALL OK(isok, "REAL32, 0 to 2.6")
END BLOCK

! Test 2: negative increment
CALL OK(SIZE(Arange(2.6_REAL64, 0.0_REAL64, -1.0_REAL64)) .EQ. 3, &
        "REAL64, 2.6 to 0")
CALL OK(SIZE(Arange(2.6_REAL32, 0.0_REAL32, -1.0_REAL32)) .EQ. 3, &
        "REAL32, 2.6 to 0")

! Test 3: empty, the distance is less than half an increment
CALL OK(SIZE(Arange(1.0_REAL64, 0.75_REAL64)) .EQ. 0, &
        "REAL64, 1 to 0.75 is empty")
CALL OK(SIZE(Arange(1.0_REAL32, 0.75_REAL32)) .EQ. 0, &
        "REAL32, 1 to 0.75 is empty")
CALL OK(SIZE(Arange(0.75_REAL64, 1.0_REAL64, -1.0_REAL64)) .EQ. 0, &
        "REAL64, 0.75 to 1 is empty")

! Test 4: round-off does not remove iend
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok64, isok32

  isok64 = .TRUE.
  isok32 = .TRUE.
  DO ii = 1, 1000
    isok64 = isok64 .AND. &
             SIZE(Arange(0.0_REAL64, REAL(ii, REAL64) / 10.0_REAL64, &
                         0.1_REAL64)) .EQ. ii + 1
    isok32 = isok32 .AND. &
             SIZE(Arange(0.0_REAL32, REAL(ii, REAL32) / 10.0_REAL32, &
                         0.1_REAL32)) .EQ. ii + 1
  END DO
  CALL OK(isok64, "REAL64, increment 0.1 includes iend")
  CALL OK(isok32, "REAL32, increment 0.1 includes iend")

  CALL OK(SIZE(Arange(100.1_REAL64, 101.1_REAL64, 0.1_REAL64)) .EQ. 11, &
          "REAL64, 100.1 to 101.1")
  CALL OK(SIZE(Arange(100.1_REAL32, 101.1_REAL32, 0.1_REAL32)) .EQ. 11, &
          "REAL32, 100.1 to 101.1")
END BLOCK
END PROGRAM main
