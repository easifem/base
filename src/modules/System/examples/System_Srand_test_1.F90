!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Srand

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE SystemInterface, ONLY: System_Rand
USE SystemInterface, ONLY: System_Srand
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: seed, a(5), b(5), c(5)
INTEGER :: ii

seed = 1001
CALL System_Srand(seed)
DO ii = 1, 5
  a(ii) = System_Rand()
END DO

CALL System_Srand(seed)
DO ii = 1, 5
  b(ii) = System_Rand()
END DO

seed = 2002
CALL System_Srand(seed)
DO ii = 1, 5
  c(ii) = System_Rand()
END DO

! Test 1: the same seed gives the same numbers
CALL OK(ALL(a .EQ. b), "System_Srand: same seed")

! Test 2: another seed gives other numbers
CALL OK(ANY(a .NE. c), "System_Srand: another seed")
END PROGRAM main
