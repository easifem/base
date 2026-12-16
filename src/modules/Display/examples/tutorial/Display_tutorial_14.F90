!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Vectors and matrices as cards
!
! `color="ALWAYS"` shows the cards even if the output is not a terminal.
! The shape `ROUND` needs a Nerd Font in the terminal.
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: SetDisplayProfile
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B) :: ii
REAL(DFP) :: a(12, 15), v(20)
REAL(DFP) :: k(3, 3)

a = RESHAPE([(REAL(ii, DFP), ii=1, 180)], [12, 15])
v = [(REAL(ii, DFP), ii=1, 20)]
k = 1.0_DFP

CALL SetDisplayProfile(DisplayProfileTerminal, color="ALWAYS", &
                       shape="SQUARE")

PRINT "(/,A)", "## A shortened matrix, shape SQUARE"
CALL Display(val=a, msg="a = ")

PRINT "(/,A)", "## A short matrix has no summary"
CALL Display(val=k, msg="k = ")

PRINT "(/,A)", "## The same matrix with stats=.TRUE."
CALL Display(val=k, msg="k = ", stats=.TRUE.)

PRINT "(/,A)", "## A shortened vector"
CALL Display(val=v, msg="v = ")

PRINT "(/,A)", "## The shape ROUND"
CALL SetDisplayProfile(DisplayProfileTerminal, color="ALWAYS", &
                       shape="ROUND")
CALL Display(val=a, msg="a = ")

PRINT "(/,A)", "## The layout PLAIN has colors but no card"
CALL SetDisplayProfile(DisplayProfileTerminal, color="ALWAYS", &
                       layout="PLAIN")
CALL Display(val=a, msg="a = ")

PRINT "(/,A)", "## advance NO gives no card"
CALL SetDisplayProfile(DisplayProfileTerminal, color="ALWAYS")
CALL Display(val=a, msg="a = ", advance="NO")
CALL Display("")

PRINT "(/,A)", "## Without colors there is no card"
CALL SetDisplayProfile(DisplayProfileTerminal, color="NEVER")
CALL Display(val=a, msg="a = ")

CALL SetDisplayProfile(DisplayProfileTerminal)

END PROGRAM main
