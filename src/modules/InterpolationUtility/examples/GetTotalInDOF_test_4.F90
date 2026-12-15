!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: GetTotalInDOF returns 0 for order 0 for every known element

PROGRAM main
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Triangle3
USE InterpolationUtility, ONLY: GetTotalInDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 0 gives 0 for all topologies
BLOCK
  INTEGER(I4B), PARAMETER :: elems(7) = [Line2, Triangle3, Quadrangle4, &
                                         Tetrahedron4, Hexahedron8, &
                                         Prism6, Pyramid5]
  CHARACTER(12), PARAMETER :: names(7) = [CHARACTER(12) :: "Line", &
                                          "Triangle", "Quadrangle", &
                                          "Tetrahedron", "Hexahedron", &
                                          "Prism", "Pyramid"]
  INTEGER(I4B) :: ii, n

  DO ii = 1, SIZE(elems)
    n = GetTotalInDOF(elemType=elems(ii), order=0_I4B, &
                      baseContinuity="H1", baseInterpolation="Lagrange")
    CALL OK(n .EQ. 0_I4B, TRIM(names(ii))//": order 0 gives 0")
  END DO
END BLOCK

! Test 2: an unknown element type still gives -1 for order 0
BLOCK
  INTEGER(I4B) :: n
  n = GetTotalInDOF(elemType=-100_I4B, order=0_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange")
  CALL OK(n .EQ. -1_I4B, "unknown element type gives -1")
END BLOCK

! Test 3: order 2 is not affected, a triangle has no interior DOF
BLOCK
  INTEGER(I4B) :: n
  n = GetTotalInDOF(elemType=Triangle3, order=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange")
  CALL OK(n .EQ. 0_I4B, "Triangle: order 2 gives 0")
  n = GetTotalInDOF(elemType=Quadrangle4, order=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange")
  CALL OK(n .EQ. 1_I4B, "Quadrangle: order 2 gives 1")
END BLOCK

END PROGRAM main
