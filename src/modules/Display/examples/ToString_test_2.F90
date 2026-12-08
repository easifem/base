!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: ToString converts logicals to strings

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: logical scalars
CALL OK(ToString(.TRUE._LGT) .EQ. "T", "logical scalar: true")
CALL OK(ToString(.FALSE._LGT) .EQ. "F", "logical scalar: false")

! Test 2: logical scalar with format
CALL OK(ToString(.TRUE._LGT, "L3") .EQ. "T", "logical with format")

! Test 3: logical vector
BLOCK
  LOGICAL(LGT) :: vec(3)

  vec = [.TRUE._LGT, .FALSE._LGT, .TRUE._LGT]
  CALL OK(ToString(vec) .EQ. "T, F, T", "logical vector")
END BLOCK

END PROGRAM main
