!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Initiate and Copy a Vector3D_ from another Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: COPY
USE Vector3D_Method, ONLY: Initiate
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj1

CALL Initiate(obj1, [1.0_DFP, 2.0_DFP, 3.0_DFP])

! Test 1: Initiate copies the components
BLOCK
  TYPE(Vector3D_) :: obj2

  CALL Initiate(obj=obj2, anotherobj=obj1)
  CALL OK(ALL(ABS(obj2%val - obj1%val) .LT. tol), "Initiate")
END BLOCK

! Test 2: COPY does the same, the copy is independent
BLOCK
  TYPE(Vector3D_) :: obj2

  CALL COPY(obj2, obj1)
  CALL OK(ALL(ABS(obj2%val - obj1%val) .LT. tol), "COPY")
  obj2%val = 0.0_DFP
  CALL OK(ALL(ABS(obj1%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "COPY: source is not changed")
END BLOCK

END PROGRAM main
