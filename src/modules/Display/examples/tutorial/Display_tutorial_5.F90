!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Rank 3 and rank 4 arrays, slice by slice
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B) :: i3(2, 2, 2), i4(1, 2, 2, 2), noslice(2, 2, 0)
REAL(DFP) :: r3(1, 2, 1), r4(1, 2, 1, 1)
COMPLEX(DFPC) :: z3(1, 1, 1), z4(1, 1, 1, 1)

i3 = RESHAPE([1, 2, 3, 4, 5, 6, 7, 8], [2, 2, 2])
i4 = RESHAPE([1, 2, 3, 4, 5, 6, 7, 8], [1, 2, 2, 2])
r3(1, 1:2, 1) = [1.5_DFP, 2.5_DFP]
r4(1, 1:2, 1, 1) = [1.5_DFP, 2.5_DFP]
z3 = CMPLX(1.5, -2.5, KIND=DFPC)
z4 = CMPLX(1.5, 2.5, KIND=DFPC)

PRINT "(/,A)", "## Integer rank 3 array, one matrix for each third index"
CALL Display(val=i3, msg="i3")

PRINT "(/,A)", "## Real and complex rank 3 arrays"
CALL Display(val=r3, msg="r3")
CALL Display(val=z3, msg="z3")

PRINT "(/,A)", "## An array without slices writes nothing"
CALL Display(val=noslice, msg="noslice")

PRINT "(/,A)", "## Integer rank 4 array, the third index changes first"
CALL Display(val=i4, msg="i4")

PRINT "(/,A)", "## Real and complex rank 4 arrays"
CALL Display(val=r4, msg="r4", full=.TRUE.)
CALL Display(val=z4, msg="z4", full=.TRUE.)

END PROGRAM main
