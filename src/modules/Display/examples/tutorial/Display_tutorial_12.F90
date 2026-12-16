!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Aligned entries, and colors that depend on the value
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_QUIET_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: SetDisplayProfile
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B) :: ii
REAL(DFP) :: big(10, 12), small(2, 2)

big = RESHAPE([(REAL(ii, DFP), ii=1, 120)], [10, 12])
! Entry (9, 11) needs fewer digits than the others
big(9, 11) = 1.0E-3_DFP

small(1, 1) = -1.0_DFP
small(2, 1) = 0.0_DFP
small(1, 2) = 2.0_DFP
small(2, 2) = IEEE_VALUE(1.0_DFP, IEEE_QUIET_NAN)

PRINT "(/,A)", "## A shortened matrix without colors"
CALL SetDisplayProfile(DisplayProfileTerminal, color="NEVER")
CALL Display(val=big, msg="big")

PRINT "(/,A)", "## Negative, zero and NaN entries have their own colors"
CALL SetDisplayProfile(DisplayProfileTerminal, color="ALWAYS")
CALL Display(val=small, msg="small")

PRINT "(/,A)", "## The same colors without a card"
CALL SetDisplayProfile(DisplayProfileTerminal, color="ALWAYS", &
                       layout="PLAIN")
CALL Display(val=small, msg="small")

CALL SetDisplayProfile(DisplayProfileTerminal)

END PROGRAM main
