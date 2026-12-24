!> author: Vikas Sharma, Ph. D.
! date: 2026-12-25
! summary: Testing SIZE and GetTotalQuadraturePoints of a reused object
!
! Description:
!   The same object gets more points, and then fewer points. It keeps its
!   memory, so `obj%points` can be larger than the data. The results must
!   be the size of the data.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: DEALLOCATE
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: Initiate
USE QuadraturePoint_Method, ONLY: SIZE
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadraturePoint_) :: obj

CALL Check(0_I4B, 0_I4B, "empty object")

CALL Initiate(obj=obj, tXi=1_I4B, tpoints=2_I4B)
CALL Check(2_I4B, 2_I4B, "first size")

CALL Initiate(obj=obj, tXi=3_I4B, tpoints=7_I4B)
CALL Check(4_I4B, 7_I4B, "larger")

CALL Initiate(obj=obj, tXi=2_I4B, tpoints=3_I4B)
CALL Check(3_I4B, 3_I4B, "smaller")
CALL OK(SIZE(obj%points) .GT. 9, "smaller: the memory is still there")

CALL DEALLOCATE (obj)
CALL Check(0_I4B, 0_I4B, "after DEALLOCATE")

CONTAINS

!> Compares the two sizes and the number of points
SUBROUTINE Check(nrow, ncol, msg)
  INTEGER(I4B), INTENT(IN) :: nrow, ncol
  !! expected sizes
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the case

  CALL OK(SIZE(obj, 1_I4B) .EQ. nrow, msg//": rows")
  CALL OK(SIZE(obj, 2_I4B) .EQ. ncol, msg//": columns")
  CALL OK(GetTotalQuadraturePoints(obj) .EQ. ncol, msg//": total")
END SUBROUTINE Check

END PROGRAM main
