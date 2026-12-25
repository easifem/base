!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Hexahedron for special cases
!
! Description:
!   Covers zero volume, reversed orientation, the size of the hexahedron,
!   a thin hexahedron and a high-order element.

PROGRAM main
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: Contains_Point_Hexahedron
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: inside(3) = [0.2_DFP, 0.9_DFP, 0.4_DFP]
REAL(DFP), PARAMETER :: outside(3) = [0.2_DFP, 0.9_DFP, 1.1_DFP]

TYPE(ReferenceHexahedron_) :: ref
REAL(DFP) :: xij(3, 8)

ref = ReferenceHexahedron(nsd=3_I4B)
xij = RefCoord_Hexahedron("UNIT")

! Test 1: a hexahedron of zero volume contains no point
BLOCK
  REAL(DFP) :: flat(3, 8)

  flat = xij
  flat(3, :) = 0.0_DFP
  CALL OK(.NOT. Contains_Point_Hexahedron(ref, flat, &
                                          [0.5_DFP, 0.5_DFP, 0.0_DFP]), &
          "zero volume: flat")

  ! all vertices are in an inclined plane
  flat(3, :) = 0.1_DFP + 0.3_DFP * xij(1, :) + 0.7_DFP * xij(2, :)
  CALL OK(.NOT. Contains_Point_Hexahedron(ref, flat, &
                                          SUM(flat, dim=2) / 8.0_DFP), &
          "zero volume: inclined plane")

  flat = 1.0_DFP
  CALL OK(.NOT. Contains_Point_Hexahedron(ref, flat, flat(:, 1)), &
          "zero volume: all vertices are the same")
END BLOCK

! Test 2: reversed orientation, the bottom and the top face change places
BLOCK
  INTEGER(I4B), PARAMETER :: order(8) = [5, 6, 7, 8, 1, 2, 3, 4]
  CALL OK(Contains_Point_Hexahedron(ref, xij(:, order), inside), &
          "reversed: inside")
  CALL OK(.NOT. Contains_Point_Hexahedron(ref, xij(:, order), outside), &
          "reversed: outside")
END BLOCK

! Test 3: the size of the hexahedron does not matter
BLOCK
  REAL(DFP), PARAMETER :: scales(2) = [1.0E-6_DFP, 1.0E+6_DFP]
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(scales)
    CALL OK(Contains_Point_Hexahedron(ref, scales(ii) * xij, &
                                      scales(ii) * inside), &
            "scaled: inside")
    CALL OK(.NOT. Contains_Point_Hexahedron(ref, scales(ii) * xij, &
                                            scales(ii) * outside), &
            "scaled: outside")
  END DO
END BLOCK

! Test 4: a thin hexahedron
BLOCK
  REAL(DFP), PARAMETER :: thickness(3) = [1.0_DFP, 1.0_DFP, 1.0E-4_DFP]
  REAL(DFP) :: thin(3, 8)
  INTEGER(I4B) :: ii
  DO ii = 1, 8
    thin(:, ii) = thickness * xij(:, ii)
  END DO
  CALL OK(Contains_Point_Hexahedron(ref, thin, thickness * inside), &
          "thin: inside")
  CALL OK(.NOT. Contains_Point_Hexahedron(ref, thin, &
                                          thickness * outside), &
          "thin: outside")
END BLOCK

! Test 5: only the first eight columns matter
BLOCK
  REAL(DFP) :: high(3, 27)
  high = 100.0_DFP
  high(:, 1:8) = xij
  CALL OK(Contains_Point_Hexahedron(ref, high, inside), &
          "more nodes: inside")
  CALL OK(.NOT. Contains_Point_Hexahedron(ref, high, outside), &
          "more nodes: outside")
END BLOCK

END PROGRAM main
