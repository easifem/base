!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: The argument advance for logicals and strings
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: SetDisplayProfile
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRINT "(/,A)", "## A logical with advance no stays on the line"
CALL Display(val=.TRUE._LGT, msg="a:", advance="no")
CALL Display(val=1_I4B, msg="b=")

PRINT "(/,A)", "## A logical with advance double adds an empty line"
CALL Display(val=.FALSE._LGT, msg="c:", advance="double")
CALL Display(msg="next item")

PRINT "(/,A)", "## A string without advance uses the advance of the profile"
CALL SetDisplayProfile(DisplayProfileTerminal, advance="NO")
CALL Display(msg="x")
CALL Display(msg="y", advance=.TRUE.)
CALL SetDisplayProfile(DisplayProfileTerminal)

END PROGRAM main
