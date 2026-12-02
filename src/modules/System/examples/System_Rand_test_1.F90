!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Rand

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE SystemInterface, ONLY: System_Rand
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: a(20)
INTEGER :: ii

DO ii = 1, SIZE(a)
  a(ii) = System_Rand()
END DO

! Test 1: the numbers are not negative
CALL OK(ALL(a .GE. 0), "System_Rand: not negative")

! Test 2: the numbers differ
CALL OK(ANY(a .NE. a(1)), "System_Rand: numbers differ")
END PROGRAM main
