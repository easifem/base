!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: ProjectionVector(u, v), projection of u on v as a vector

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: OPERATOR(.PARALLEL.)
USE Vector3D_Method, ONLY: OPERATOR(.PROJECTIONVECTOR.)
USE Vector3D_Method, ONLY: ProjectionVector
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: u, v, ans

u = Vector3D([4.0_DFP, 2.0_DFP, 3.0_DFP])
v = Vector3D([2.0_DFP, 0.0_DFP, 0.0_DFP])

! Test 1: the function and the two operators give the same result
BLOCK
  ans = ProjectionVector(u, v)
  CALL OK(ALL(ABS(ans%val - [4.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "ProjectionVector")
  ans = u.PROJECTIONVECTOR.v
  CALL OK(ALL(ABS(ans%val - [4.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          ".PROJECTIONVECTOR.")
  ans = u.PARALLEL.v
  CALL OK(ALL(ABS(ans%val - [4.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          ".PARALLEL.")
END BLOCK

! Test 2: the direction of v does not matter, orthogonal vectors give 0
BLOCK
  v = Vector3D([-5.0_DFP, 0.0_DFP, 0.0_DFP])
  ans = ProjectionVector(u, v)
  CALL OK(ALL(ABS(ans%val - [4.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "opposite v")
  v = Vector3D([1.0_DFP, -2.0_DFP, 0.0_DFP])
  ans = ProjectionVector(u, v)
  CALL OK(ALL(ABS(ans%val) .LT. tol), "orthogonal: 0")
END BLOCK

END PROGRAM main
