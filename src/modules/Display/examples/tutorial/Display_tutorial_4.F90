!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Matrices
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

INTEGER(I4B) :: ii, imat(2, 2), big(10, 10)
REAL(DFP) :: rmat(2, 2)
COMPLEX(DFPC) :: zmat(1, 2)
LOGICAL(LGT) :: lmat(2, 2)

imat = RESHAPE([1, 2, 3, 4], [2, 2])
big = RESHAPE([(ii, ii=1, 100)], [10, 10])
rmat = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
zmat(1, 1) = CMPLX(1.0, 2.0, KIND=DFPC)
zmat(1, 2) = CMPLX(3.0, -4.0, KIND=DFPC)
lmat = RESHAPE([.TRUE., .FALSE., .FALSE., .TRUE.], [2, 2])

PRINT "(/,A)", "## Integer matrix"
CALL Display(val=imat, msg="imat")

PRINT "(/,A)", "## Real matrix"
CALL Display(val=rmat, msg="rmat")

PRINT "(/,A)", "## Complex matrix"
CALL Display(val=zmat, msg="zmat")

PRINT "(/,A)", "## Logical matrix"
CALL Display(val=lmat, msg="lmat")

PRINT "(/,A)", "## A large matrix is shortened on the screen"
CALL Display(val=big, msg="big")

PRINT "(/,A)", "## full=.TRUE. shows every entry"
CALL Display(val=big, msg="big", full=.TRUE.)

PRINT "(/,A)", "## advance NO puts the next matrix on the right"
CALL Display(val=imat, msg="a", advance="NO")
CALL Display(val=imat + 4_I4B, msg="b", advance="YES")

END PROGRAM main
