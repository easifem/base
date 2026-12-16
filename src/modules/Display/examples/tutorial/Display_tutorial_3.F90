!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Vectors as a column or as a row
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

INTEGER(I4B) :: ii, ivec(3), longvec(20), empty(0)
REAL(DFP) :: rvec(2)
COMPLEX(DFPC) :: zvec(2)
LOGICAL(LGT) :: lvec(3)

ivec = [10, 20, 30]
longvec = [(ii, ii=11, 30)]
rvec = [1.5_DFP, -2.25_DFP]
zvec(1) = CMPLX(1.0, 2.0, KIND=DFPC)
zvec(2) = CMPLX(3.0, -4.0, KIND=DFPC)
lvec = [.TRUE., .FALSE., .TRUE.]

PRINT "(/,A)", "## Integer vector, as a column by default"
CALL Display(val=ivec, msg="ivec")

PRINT "(/,A)", "## The same vector with orient=row"
CALL Display(val=ivec, msg="ivec", orient="row")

PRINT "(/,A)", "## Real vector"
CALL Display(val=rvec, msg="rvec", orient="col")

PRINT "(/,A)", "## Complex vector"
CALL Display(val=zvec, msg="zvec")

PRINT "(/,A)", "## Logical vector, as a row"
CALL Display(val=lvec, msg="lvec", orient="row")

PRINT "(/,A)", "## A long vector is shortened on the screen"
CALL Display(val=longvec, msg="longvec")

PRINT "(/,A)", "## full=.TRUE. shows every entry"
CALL Display(val=longvec, msg="longvec", full=.TRUE.)

PRINT "(/,A)", "## advance NO puts the next vector on the right"
CALL Display(val=ivec, msg="aa", advance="NO")
CALL Display(val=ivec + 1_I4B, msg="bb", advance="YES")

PRINT "(/,A)", "## An empty vector"
CALL Display(val=empty, msg="empty")

END PROGRAM main
