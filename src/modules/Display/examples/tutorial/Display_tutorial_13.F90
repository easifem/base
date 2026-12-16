!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Shape, type and real indices of shortened arrays
!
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
INTEGER(I4B) :: k(3, 3)

a = RESHAPE([(REAL(ii, DFP), ii=1, 180)], [12, 15])
v = [(REAL(ii, DFP), ii=1, 20)]
k = 1

CALL SetDisplayProfile(DisplayProfileTerminal, color="NEVER")

PRINT "(/,A)", "## The title of a shortened matrix has its shape and type"
CALL Display(val=a, msg="a = ")

PRINT "(/,A)", "## The title of a shortened vector has its length and type"
CALL Display(val=v, msg="v = ")

PRINT "(/,A)", "## A short matrix keeps its title"
CALL Display(val=k, msg="k = ")

PRINT "(/,A)", "## The style NUMBER shows the real row and column numbers"
CALL SetDisplayProfile(DisplayProfileTerminal, color="NEVER", &
                       style="UNDERLINE & NUMBER")
CALL Display(val=a, msg="a = ")

CALL SetDisplayProfile(DisplayProfileTerminal)

END PROGRAM main
