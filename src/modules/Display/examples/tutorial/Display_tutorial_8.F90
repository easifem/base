!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Blanks in the message and in a string value
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRINT "(/,A)", "## Blanks at the end of msg are kept"
CALL Display(val="beam", msg="name = ")
CALL Display(val=42_I4B, msg="n = ")

PRINT "(/,A)", "## Blanks at the end of val are dropped"
CALL Display(val="beam  ", msg="name=")

END PROGRAM main
