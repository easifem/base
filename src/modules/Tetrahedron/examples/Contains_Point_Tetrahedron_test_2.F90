!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Tetrahedron for special cases
!
! Description:
!   Covers zero volume, reversed vertex order, the size of the
!   tetrahedron and a high-order element.

PROGRAM main
USE BaseType, ONLY: ReferenceTetrahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTetrahedron_Method, ONLY: Contains_Point_Tetrahedron
USE ReferenceTetrahedron_Method, ONLY: RefCoord_Tetrahedron
USE ReferenceTetrahedron_Method, ONLY: ReferenceTetrahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: inside(3) = [0.2_DFP, 0.3_DFP, 0.4_DFP]
REAL(DFP), PARAMETER :: outside(3) = [0.4_DFP, 0.4_DFP, 0.4_DFP]

TYPE(ReferenceTetrahedron_) :: ref
REAL(DFP) :: xij(3, 4)

ref = ReferenceTetrahedron(nsd=3_I4B)
xij = RefCoord_Tetrahedron("UNIT")

! Test 1: a tetrahedron of zero volume contains no point
BLOCK
  REAL(DFP) :: flat(3, 4)

  flat = xij
  flat(:, 4) = [0.5_DFP, 0.5_DFP, 0.0_DFP]
  CALL OK(.NOT. Contains_Point_Tetrahedron(ref, flat, &
                                           [0.25_DFP, 0.25_DFP, 0.0_DFP]), &
          "zero volume: flat")

  ! the volume is zero only up to the rounding error
  flat(:, 1) = [0.1_DFP, 0.2_DFP, 0.3_DFP]
  flat(:, 2) = [1.3_DFP, 0.7_DFP, 0.9_DFP]
  flat(:, 3) = [0.4_DFP, 1.9_DFP, 0.6_DFP]
  flat(:, 4) = 0.3_DFP * flat(:, 1) + 0.6_DFP * flat(:, 2) &
               + 0.1_DFP * flat(:, 3)
  CALL OK(.NOT. Contains_Point_Tetrahedron(ref, flat, &
                                           SUM(flat, dim=2) / 4.0_DFP), &
          "zero volume: inclined plane")

  flat = 1.0_DFP
  CALL OK(.NOT. Contains_Point_Tetrahedron(ref, flat, flat(:, 1)), &
          "zero volume: all vertices are the same")
END BLOCK

! Test 2: the vertex order does not matter
BLOCK
  INTEGER(I4B), PARAMETER :: order(4) = [2, 1, 3, 4]
  CALL OK(Contains_Point_Tetrahedron(ref, xij(:, order), inside), &
          "reversed: inside")
  CALL OK(.NOT. Contains_Point_Tetrahedron(ref, xij(:, order), outside), &
          "reversed: outside")
END BLOCK

! Test 3: the size of the tetrahedron does not matter
BLOCK
  REAL(DFP), PARAMETER :: scales(2) = [1.0E-6_DFP, 1.0E+6_DFP]
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(scales)
    CALL OK(Contains_Point_Tetrahedron(ref, scales(ii) * xij, &
                                       scales(ii) * inside), &
            "scaled: inside")
    CALL OK(.NOT. Contains_Point_Tetrahedron(ref, scales(ii) * xij, &
                                             scales(ii) * outside), &
            "scaled: outside")
  END DO
END BLOCK

! Test 4: only the first four columns matter
BLOCK
  REAL(DFP) :: high(3, 10)
  high = 100.0_DFP
  high(:, 1:4) = xij
  CALL OK(Contains_Point_Tetrahedron(ref, high, inside), &
          "more nodes: inside")
  CALL OK(.NOT. Contains_Point_Tetrahedron(ref, high, outside), &
          "more nodes: outside")
END BLOCK

END PROGRAM main
