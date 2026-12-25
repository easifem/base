!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Tetrahedron for points inside, outside and on
! the boundary
!
! Description:
!   Uses the unit tetrahedron and a general one. The points come from
!   barycentric coordinates, so the expected result is known.

PROGRAM main
USE BaseType, ONLY: ReferenceTetrahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTetrahedron_Method, ONLY: Contains_Point_Tetrahedron
USE ReferenceTetrahedron_Method, ONLY: RefCoord_Tetrahedron
USE ReferenceTetrahedron_Method, ONLY: ReferenceTetrahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTetrahedron_) :: ref
REAL(DFP) :: unit(3, 4), general(3, 4)

ref = ReferenceTetrahedron(nsd=3_I4B)
unit = RefCoord_Tetrahedron("UNIT")
general(:, 1) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
general(:, 2) = [4.0_DFP, 2.5_DFP, 0.0_DFP]
general(:, 3) = [1.5_DFP, 6.0_DFP, -0.5_DFP]
general(:, 4) = [2.0_DFP, 3.0_DFP, 5.0_DFP]

! Test 1: simple points in the unit tetrahedron
CALL OK(Contains_Point_Tetrahedron(ref, unit, &
                                   [0.2_DFP, 0.3_DFP, 0.4_DFP]), &
        "unit: inside")
CALL OK(.NOT. Contains_Point_Tetrahedron(ref, unit, &
                                         [0.4_DFP, 0.4_DFP, 0.4_DFP]), &
        "unit: beyond the inclined face")
CALL OK(.NOT. Contains_Point_Tetrahedron(ref, unit, &
                                         [0.2_DFP, 0.3_DFP, -0.1_DFP]), &
        "unit: below the bottom face")

! Test 2: vertices, edges, faces and outside points
CALL CheckAll(unit, "unit")
CALL CheckAll(general, "general")

CONTAINS

! Checks one point per vertex, edge and face, and one outside each face
SUBROUTINE CheckAll(xij, msg)
  REAL(DFP), INTENT(IN) :: xij(3, 4)
  !! vertex coordinates
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the tetrahedron
  REAL(DFP) :: xi(4)
  INTEGER(I4B) :: ii, jj

  DO ii = 1, 4
    CALL OK(Contains_Point_Tetrahedron(ref, xij, xij(:, ii)), &
            msg//": vertex")

    DO jj = ii + 1, 4
      xi = 0.0_DFP
      xi(ii) = 0.3_DFP
      xi(jj) = 0.7_DFP
      CALL OK(Contains_Point_Tetrahedron(ref, xij, MATMUL(xij, xi)), &
              msg//": edge")
    END DO

    ! the face opposite to vertex ii
    xi = 1.0_DFP / 3.0_DFP
    xi(ii) = 0.0_DFP
    CALL OK(Contains_Point_Tetrahedron(ref, xij, MATMUL(xij, xi)), &
            msg//": face")

    ! just outside this face
    xi = (1.0_DFP + 1.0E-3_DFP) / 3.0_DFP
    xi(ii) = -1.0E-3_DFP
    CALL OK(.NOT. Contains_Point_Tetrahedron(ref, xij, MATMUL(xij, xi)), &
            msg//": outside a face")
  END DO

  CALL OK(Contains_Point_Tetrahedron(ref, xij, &
                                     SUM(xij, dim=2) / 4.0_DFP), &
          msg//": centroid")
END SUBROUTINE CheckAll

END PROGRAM main
