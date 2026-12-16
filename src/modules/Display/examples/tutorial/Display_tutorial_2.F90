!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Real, integer and complex scalars
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRINT "(/,A)", "## Real scalars, six significant digits"
CALL Display(val=1.5_DFP, msg="x=")
CALL Display(val=-2.25_DFP, msg="x=")
CALL Display(val=0.0_DFP, msg="x=")
CALL Display(val=1234567.0_DFP, msg="x=")

PRINT "(/,A)", "## Integer scalars"
CALL Display(val=42_I4B, msg="n=")
CALL Display(val=-7_I4B, msg="n=")
CALL Display(val=0_I4B, msg="n=")
CALL Display(val=2147483647_I4B, msg="n=")

PRINT "(/,A)", "## Complex scalars"
CALL Display(val=CMPLX(1.5, -2.25, KIND=DFPC), msg="z=")
CALL Display(val=CMPLX(1.5, 2.25, KIND=DFPC), msg="z=")

PRINT "(/,A)", "## Blanks at the end of msg are kept"
CALL Display(val=42_I4B, msg="n = ")

PRINT "(/,A)", "## advance NO keeps the next item on the same line"
CALL Display(val=1_I4B, msg="a=", advance="NO")
CALL Display(val=1.5_DFP, msg="b=", advance="no")
CALL Display(val=2_I4B, msg="c=", advance="YES")

PRINT "(/,A)", "## advance DOUBLE adds an empty line"
CALL Display(val=1_I4B, msg="a=", advance="DOUBLE")
CALL Display(val=2_I4B, msg="b=")

END PROGRAM main
