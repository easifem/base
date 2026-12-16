!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Strings and logical scalars
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
IMPLICIT NONE

PRINT "(/,A)", "## A message"
CALL Display(msg="hello world")

PRINT "(/,A)", "## A message and a string value"
CALL Display(val="beam", msg="name=")

PRINT "(/,A)", "## advance=.FALSE. keeps the next item on the same line"
CALL Display(msg="first", advance=.FALSE.)
CALL Display(msg="second", advance=.TRUE.)
CALL Display(msg="third")

PRINT "(/,A)", "## Logical scalars"
CALL Display(val=.TRUE., msg="flag:")
CALL Display(val=.FALSE., msg="flag:")

PRINT "(/,A)", "## Logical scalars with advance NO"
CALL Display(val=.TRUE., msg="a:", advance="NO")
CALL Display(val=.FALSE., msg="b:", advance="YES")

END PROGRAM main
