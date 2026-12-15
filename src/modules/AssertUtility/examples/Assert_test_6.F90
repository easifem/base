!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing Assert with two to four integers, all checks pass

PROGRAM main
USE AssertUtility, ONLY: Assert
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Assert stops the program in Debug mode when a check fails, so each
! OK line is reached only if the check passed.

! Test 1: two integers
BLOCK
  CALL Assert(n1=3, n2=3, msg="n1 and n2 are not same", &
              file=__FILE__, line=__LINE__, routine="main()")
  CALL OK(.TRUE., "Assert(n1, n2) equal")

  CALL Assert(n1=-3, n2=-3, msg="n1 and n2 are not same", &
              file=__FILE__, line=__LINE__, routine="main()")
  CALL OK(.TRUE., "Assert(n1, n2) negative")
END BLOCK

! Test 2: three integers
BLOCK
  CALL Assert(n1=0, n2=0, n3=0, msg="n1, n2, n3 are not same", &
              file=__FILE__, line=__LINE__, routine="main()")
  CALL OK(.TRUE., "Assert(n1, n2, n3) zero")
END BLOCK

! Test 3: four integers
BLOCK
  CALL Assert(n1=5, n2=5, n3=5, n4=5, &
              msg="n1, n2, n3, n4 are not same", &
              file=__FILE__, line=__LINE__, routine="main()")
  CALL OK(.TRUE., "Assert(n1, n2, n3, n4) equal")
END BLOCK

END PROGRAM main
