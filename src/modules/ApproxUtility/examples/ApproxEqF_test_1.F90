!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing the operator .APPROXEQF., which compares reals in ULP

PROGRAM main
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQF.)
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: values at most 10 ULP apart are equal
BLOCK
  REAL(DFP) :: a, b
  a = 1.0_DFP
  b = 1.0_DFP
  CALL OK(a.APPROXEQF.b, "APPROXEQF: equal values")
  b = NEAREST(a, 2.0_DFP)
  CALL OK(a.APPROXEQF.b, "APPROXEQF: 1 ULP above")
  b = NEAREST(a, -2.0_DFP)
  CALL OK(a.APPROXEQF.b, "APPROXEQF: 1 ULP below")
  b = a + 10.0_DFP * EPSILON(a)
  CALL OK(a.APPROXEQF.b, "APPROXEQF: 10 ULP above")
END BLOCK

! Test 2: values more than 10 ULP apart are not equal
BLOCK
  REAL(DFP) :: a, b
  a = 1.0_DFP
  b = a + 11.0_DFP * EPSILON(a)
  CALL OK(.NOT. (a.APPROXEQF.b), "APPROXEQF: 11 ULP above")
END BLOCK

! Test 3: negative values
BLOCK
  REAL(DFP) :: a, b
  a = -1.0_DFP
  b = NEAREST(a, -2.0_DFP)
  CALL OK(a.APPROXEQF.b, "APPROXEQF: negative, 1 ULP apart")
  b = a - 11.0_DFP * EPSILON(a)
  CALL OK(.NOT. (a.APPROXEQF.b), "APPROXEQF: negative, 11 ULP apart")
END BLOCK

! Test 4: values far apart are not equal
BLOCK
  REAL(DFP) :: a, b
  a = 1.0_DFP
  b = 2.0_DFP
  CALL OK(.NOT. (a.APPROXEQF.b), "APPROXEQF: 1 and 2 differ")
  b = 0.0_DFP
  CALL OK(.NOT. (a.APPROXEQF.b), "APPROXEQF: 1 and 0 differ")
  b = -1.0_DFP
  CALL OK(.NOT. (a.APPROXEQF.b), "APPROXEQF: opposite signs differ")
END BLOCK

END PROGRAM main
