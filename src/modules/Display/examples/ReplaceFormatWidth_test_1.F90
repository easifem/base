!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: ReplaceFormatWidth changes the width and keeps the scale factor

PROGRAM main
USE DisplayBoxUtility, ONLY: ReplaceFormatWidth
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL Check("(SS,F0.3)", 9_I4B, "(SS,F9.3)", "no scale factor")
CALL Check("(SS,I0)", 12_I4B, "(SS,I12)", "integer format")
CALL Check("(SS,F0.3)", 1000_I4B, "(SS,F999.3)", "width above 999")
CALL Check("(SS,1PF0.3)", 9_I4B, "(SS,1PF9.3)", "scale factor 1P")
CALL Check("(SS,10PF0.3)", 9_I4B, "(SS,10PF9.3)", "scale factor 10P")
CALL Check("(SS,1P,F0.3)", 9_I4B, "(SS,1P,F9.3)", "comma after 1P")
CALL Check("(SS,SP,1P,G0.11E3)", 20_I4B, "(SS,SP,1P,G20.11E3)", &
           "SP before 1P")

CONTAINS

! Tests that the width w changes fmt into expected
SUBROUTINE Check(fmt, w, expected, msg)
  CHARACTER(*), INTENT(IN) :: fmt, expected, msg
  INTEGER(I4B), INTENT(IN) :: w
  CHARACTER(30) :: f

  f = fmt
  CALL ReplaceFormatWidth(f, w)
  CALL OK(f .EQ. expected, msg)
END SUBROUTINE Check

END PROGRAM main
