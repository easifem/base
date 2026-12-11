!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing Copy, Initiate and assignment from an empty object

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE QuadraturePoint_Method, ONLY: ASSIGNMENT(=)
USE QuadraturePoint_Method, ONLY: Copy
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: points(3, 2) = 1.0_DFP
TYPE(QuadraturePoint_) :: empty

! Test 1: Copy
BLOCK
  TYPE(QuadraturePoint_) :: obj

  CALL Initiate(obj=obj, points=points)
  CALL Copy(obj=obj, obj2=empty)

  CALL OK(.NOT. ALLOCATED(obj%points), "Copy: points not allocated")
  CALL OK(obj%txi .EQ. empty%txi, "Copy: txi")
END BLOCK

! Test 2: Initiate
BLOCK
  TYPE(QuadraturePoint_) :: obj

  CALL Initiate(obj=obj, points=points)
  CALL Initiate(obj=obj, obj2=empty)

  CALL OK(.NOT. ALLOCATED(obj%points), "Initiate: points not allocated")
  CALL OK(obj%txi .EQ. empty%txi, "Initiate: txi")
END BLOCK

! Test 3: assignment
BLOCK
  TYPE(QuadraturePoint_) :: obj

  CALL Initiate(obj=obj, points=points)
  obj = empty

  CALL OK(.NOT. ALLOCATED(obj%points), "assignment: points not allocated")
  CALL OK(obj%txi .EQ. empty%txi, "assignment: txi")
END BLOCK

END PROGRAM main
