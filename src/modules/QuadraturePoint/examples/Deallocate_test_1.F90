!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Deallocate of quadrature points

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: DEALLOCATE
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadraturePoint_) :: obj

! Test 1: Deallocate a filled object
BLOCK
  CALL Initiate(obj=obj, tXi=2_I4B, tpoints=4_I4B)
  CALL DEALLOCATE(obj)

  CALL OK(.NOT. ALLOCATED(obj%points), "Deallocate: points freed")
  CALL OK(obj%txi .EQ. -1_I4B, "Deallocate: txi is -1")
END BLOCK

! Test 2: Deallocate an empty object does nothing harmful
BLOCK
  TYPE(QuadraturePoint_) :: empty

  CALL DEALLOCATE(empty)

  CALL OK(.NOT. ALLOCATED(empty%points), &
          "Deallocate: empty object stays empty")
END BLOCK

END PROGRAM main
