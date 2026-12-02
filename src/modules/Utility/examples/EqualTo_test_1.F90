!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing the operators == and /= for logical values

PROGRAM main
USE ApproxUtility, ONLY: OPERATOR(/=)
USE ApproxUtility, ONLY: OPERATOR(==)
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL(LGT) :: yes, no

yes = .TRUE.
no = .FALSE.

! Test 1: == for all pairs of logical values
BLOCK
  CALL OK(yes == yes, "==: true and true")
  CALL OK(no == no, "==: false and false")
  CALL OK(.NOT. (yes == no), "==: true and false")
  CALL OK(.NOT. (no == yes), "==: false and true")
END BLOCK

! Test 2: /= for all pairs of logical values
BLOCK
  CALL OK(yes /= no, "/=: true and false")
  CALL OK(no /= yes, "/=: false and true")
  CALL OK(.NOT. (yes /= yes), "/=: true and true")
  CALL OK(.NOT. (no /= no), "/=: false and false")
END BLOCK

! Test 3: both operators are elemental
BLOCK
  LOGICAL(LGT) :: a(2), b(2), ans(2)
  a = [yes, no]
  b = [yes, yes]
  ans = (a == b)
  CALL OK(ans(1) .AND. .NOT. ans(2), "==: elemental on arrays")
  ans = (a /= b)
  CALL OK(ans(2) .AND. .NOT. ans(1), "/=: elemental on arrays")
END BLOCK

END PROGRAM main
