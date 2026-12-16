!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Values side by side
!
! `color="ALWAYS"` shows the cards even if the output is not a terminal.
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: SetDisplayProfile
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B) :: v(3), w(3), k(3, 2)

v = [2, 3, 1]
w = [3, 1, 2]
k = RESHAPE([1, 2, 3, 4, 5, 6], [3, 2])

CALL SetDisplayProfile(DisplayProfileTerminal, color="ALWAYS")

PRINT "(/,A)", "## A vector beside a vector"
CALL Display(val=v, msg="vfirst = ", advance="NO")
CALL Display(val=w, msg="wsecond = ")

PRINT "(/,A)", "## A matrix beside a vector"
CALL Display(val=v, msg="vfirst = ", advance="NO")
CALL Display(val=k, msg="ksecond = ", advance="DOUBLE")

PRINT "(/,A)", "## After the line has ended, the next value is a card"
CALL Display(val=v, msg="vfirst = ", advance="NO")
CALL Display("")
CALL Display(val=w, msg="wsecond = ")

CALL SetDisplayProfile(DisplayProfileTerminal)

END PROGRAM main
