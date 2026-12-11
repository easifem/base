!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Vector product of a short or long Fortran vector and a Vector3D_
!
! In val .X. obj the missing entries of val count as zero, and the
! entries after the third one are not used.

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: OPERATOR(.X.)
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj, ans
REAL(DFP) :: val(4)

val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 100.0_DFP]
obj = Vector3D([4.0_DFP, 5.0_DFP, 6.0_DFP])

! Test 1: one entry, [1, 0, 0] x [4, 5, 6]
BLOCK
  ans = val(1:1) .X.obj
  CALL OK(ALL(ABS(ans%val - [0.0_DFP, -6.0_DFP, 5.0_DFP]) .LT. tol), &
          "one entry")
END BLOCK

! Test 2: two entries, [1, 2, 0] x [4, 5, 6]
BLOCK
  ans = val(1:2) .X.obj
  CALL OK(ALL(ABS(ans%val - [12.0_DFP, -6.0_DFP, -3.0_DFP]) .LT. tol), &
          "two entries")
END BLOCK

! Test 3: four entries, [1, 2, 3] x [4, 5, 6]
BLOCK
  ans = val.X.obj
  CALL OK(ALL(ABS(ans%val - [-3.0_DFP, 6.0_DFP, -3.0_DFP]) .LT. tol), &
          "four entries")
END BLOCK

! Test 4: val .X. obj is -(obj .X. val)
BLOCK
  TYPE(Vector3D_) :: ans2

  ans = val.X.obj
  ans2 = obj.X.val
  CALL OK(ALL(ABS(ans%val + ans2%val) .LT. tol), &
          "val .X. obj is -(obj .X. val)")
END BLOCK

END PROGRAM main
