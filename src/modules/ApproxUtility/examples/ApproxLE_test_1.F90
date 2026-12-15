!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing the operators .APPROXLE. and .APPROXGE.

PROGRAM main
USE ApproxUtility, ONLY: OPERATOR(.APPROXGE.)
USE ApproxUtility, ONLY: OPERATOR(.APPROXLE.)
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: .APPROXLE. for smaller, equal and larger values
BLOCK
  REAL(DFP) :: a, b
  a = 1.0_DFP
  b = 2.0_DFP
  CALL OK(a.APPROXLE.b, "APPROXLE: smaller value")
  CALL OK(a.APPROXLE.a, "APPROXLE: equal values")
  CALL OK(.NOT. (b.APPROXLE.a), "APPROXLE: larger value")
  CALL OK((-b) .APPROXLE.a, "APPROXLE: negative value")
END BLOCK

! Test 2: .APPROXLE. accepts a value slightly larger than the bound
BLOCK
  REAL(DFP) :: a, b
  a = 1.0E-16_DFP
  b = 0.0_DFP
  CALL OK(a.APPROXLE.b, "APPROXLE: larger by 1.0E-16")
END BLOCK

! Test 3: .APPROXGE. for larger, equal and smaller values
BLOCK
  REAL(DFP) :: a, b
  a = 2.0_DFP
  b = 1.0_DFP
  CALL OK(a.APPROXGE.b, "APPROXGE: larger value")
  CALL OK(a.APPROXGE.a, "APPROXGE: equal values")
  CALL OK(.NOT. (b.APPROXGE.a), "APPROXGE: smaller value")
  CALL OK(b.APPROXGE. (-a), "APPROXGE: negative bound")
END BLOCK

! Test 4: .APPROXGE. accepts a value slightly smaller than the bound
BLOCK
  REAL(DFP) :: a, b
  a = 0.0_DFP
  b = 1.0E-16_DFP
  CALL OK(a.APPROXGE.b, "APPROXGE: smaller by 1.0E-16")
END BLOCK

! Test 5: both operators are elemental
BLOCK
  REAL(DFP) :: a(3), b
  LOGICAL(LGT) :: ans(3)
  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b = 2.0_DFP
  ans = a.APPROXLE.b
  CALL OK(ans(1) .AND. ans(2) .AND. .NOT. ans(3), &
          "APPROXLE: elemental on arrays")
  ans = a.APPROXGE.b
  CALL OK(ans(2) .AND. ans(3) .AND. .NOT. ans(1), &
          "APPROXGE: elemental on arrays")
END BLOCK

END PROGRAM main
