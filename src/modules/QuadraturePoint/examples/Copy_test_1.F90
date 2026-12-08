!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Copy, Initiate from an object and the assignment

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: ASSIGNMENT(=)
USE QuadraturePoint_Method, ONLY: Copy
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadraturePoint_) :: obj2
REAL(DFP) :: points(3, 2)

points(:, 1) = [0.1_DFP, 0.2_DFP, 0.5_DFP]
points(:, 2) = [0.3_DFP, 0.4_DFP, 1.5_DFP]
CALL Initiate(obj=obj2, points=points)

! Test 1: Copy into an empty object
BLOCK
  TYPE(QuadraturePoint_) :: obj

  CALL Copy(obj=obj, obj2=obj2)

  CALL OK(obj%txi .EQ. 2_I4B, "Copy: txi")
  CALL OK(ALL(ABS(obj%points - points) .LT. tol), "Copy: values")
END BLOCK

! Test 2: Initiate from another object
BLOCK
  TYPE(QuadraturePoint_) :: obj

  CALL Initiate(obj=obj, obj2=obj2)

  CALL OK(ALL(ABS(obj%points - points) .LT. tol), &
          "Initiate from obj2: values")
END BLOCK

! Test 3: assignment into an object of another shape
BLOCK
  TYPE(QuadraturePoint_) :: obj

  CALL Initiate(obj=obj, tXi=1_I4B, tpoints=5_I4B)
  obj = obj2

  CALL OK(obj%txi .EQ. 2_I4B, "Assignment: txi")
  CALL OK(ALL(SHAPE(obj%points) .EQ. [3, 2]), "Assignment: shape")
  CALL OK(ALL(ABS(obj%points - points) .LT. tol), "Assignment: values")
END BLOCK

! Test 4: copy an empty object into a filled object
! The result must be empty, like the source.
BLOCK
  TYPE(QuadraturePoint_) :: obj, empty

  CALL Initiate(obj=obj, points=points)
  CALL Copy(obj=obj, obj2=empty)

  CALL OK(obj%txi .EQ. empty%txi, "Copy of empty object: txi")
  CALL OK(.NOT. ALLOCATED(obj%points), &
          "Copy of empty object: points are not allocated")
END BLOCK

END PROGRAM main
