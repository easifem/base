!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: VoigtSymEigen does not overflow for a tiny off-diagonal entry

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE, INTRINSIC :: IEEE_EXCEPTIONS, ONLY: IEEE_GET_FLAG
USE, INTRINSIC :: IEEE_EXCEPTIONS, ONLY: IEEE_OVERFLOW
USE, INTRINSIC :: IEEE_EXCEPTIONS, ONLY: IEEE_SET_FLAG
USE Test_Method, ONLY: OK
USE VoigtUtility, ONLY: VoigtSymEigen
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-5_DFP
REAL(DFP) :: v(6), vals(3), vecs(3, 3), w(6), wvals(3), wvecs(3, 3)
LOGICAL(LGT) :: overflow

! A(1, 2) is just above TINY, and A(2, 2) - A(1, 1) = 1.
! The old code computed theta = 1 / (2 * A(1, 2)), and theta**2
! overflowed.
v = [1.0_DFP, 2.0_DFP, 3.0_DFP, 100.0_DFP * TINY(1.0_DFP), &
     0.5_DFP, 0.2_DFP]

CALL IEEE_SET_FLAG(IEEE_OVERFLOW, .FALSE.)
CALL VoigtSymEigen(v=v, vals=vals, vecs=vecs)
CALL IEEE_GET_FLAG(IEEE_OVERFLOW, overflow)
CALL OK(.NOT. overflow, "no overflow for a tiny off-diagonal entry")

! the tiny entry does not change the eigenvalues
w = v
w(4) = 0.0_DFP
CALL VoigtSymEigen(v=w, vals=wvals, vecs=wvecs)
CALL OK(MAXVAL(ABS(vals - wvals)) .LT. tol, "same as with a zero entry")

END PROGRAM main
