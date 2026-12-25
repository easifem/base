!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Quadrangle for special cases
!
! Description:
!   Covers quadrangles that are not convex, crossing edges, zero area, two
!   equal vertices, the size of the quadrangle, a warped quadrangle and
!   `xij` with fewer rows than `nsd`.

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceQuadrangle_Method, ONLY: Contains_Point_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceQuadrangle_) :: ref2, ref3

ref2 = ReferenceQuadrangle(nsd=2_I4B)
ref3 = ReferenceQuadrangle(nsd=3_I4B)

! Test 1: not convex, the inner corner is at (1, 1). The loop puts this
! corner at each of the four vertex numbers.
BLOCK
  REAL(DFP), PARAMETER :: arrow(2, 4) = RESHAPE( &
    [0.0_DFP, 0.0_DFP, 4.0_DFP, 0.0_DFP, &
     1.0_DFP, 1.0_DFP, 0.0_DFP, 4.0_DFP], [2, 4])
  REAL(DFP) :: xij(2, 4), scales(3)
  INTEGER(I4B) :: ii, jj

  scales = [1.0E-6_DFP, 1.0_DFP, 1.0E+6_DFP]
  DO jj = 1, SIZE(scales)
    DO ii = 0, 3
      xij = scales(jj) * CSHIFT(arrow, ii, dim=2)
      CALL OK(Contains_Point_Quadrangle(ref2, xij, &
                                        scales(jj) * [0.5_DFP, 0.5_DFP]), &
              "not convex: middle")
      CALL OK(Contains_Point_Quadrangle(ref2, xij, &
                                        scales(jj) * [2.0_DFP, 0.3_DFP]), &
              "not convex: first arm")
      CALL OK(Contains_Point_Quadrangle(ref2, xij, &
                                        scales(jj) * [0.3_DFP, 2.0_DFP]), &
              "not convex: second arm")
      CALL OK(Contains_Point_Quadrangle(ref2, xij, &
                                        scales(jj) * [1.0_DFP, 1.0_DFP]), &
              "not convex: inner corner")
      CALL OK(.NOT. Contains_Point_Quadrangle(ref2, xij, &
                                        scales(jj) * [1.2_DFP, 1.2_DFP]), &
              "not convex: between the arms")
      CALL OK(.NOT. Contains_Point_Quadrangle(ref2, xij, &
                                        scales(jj) * [-0.1_DFP, 0.5_DFP]), &
              "not convex: outside")
    END DO
  END DO
END BLOCK

! Test 2: crossing edges
BLOCK
  REAL(DFP) :: xij(2, 4)
  xij(1, :) = [0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP]
  xij(2, :) = [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP]
  CALL OK(.NOT. Contains_Point_Quadrangle(ref2, xij, &
                                          [0.5_DFP, 0.1_DFP]), &
          "crossing edges")
END BLOCK

! Test 3: zero area, vertices on the line y = 3x
BLOCK
  REAL(DFP), PARAMETER :: s(4) = [0.1_DFP, 0.7_DFP, 0.5_DFP, 0.3_DFP]
  REAL(DFP) :: xij(2, 4)
  xij(1, :) = s
  xij(2, :) = 3.0_DFP * s
  CALL OK(.NOT. Contains_Point_Quadrangle(ref2, xij, &
                                          [0.25_DFP, 0.75_DFP]), &
          "zero area")
END BLOCK

! Test 4: vertices 3 and 4 are the same, so the shape is a triangle
BLOCK
  REAL(DFP) :: xij(2, 4)
  xij(1, :) = [0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP]
  xij(2, :) = [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP]
  CALL OK(Contains_Point_Quadrangle(ref2, xij, [0.3_DFP, 0.3_DFP]), &
          "triangle shape: inside")
  CALL OK(.NOT. Contains_Point_Quadrangle(ref2, xij, &
                                          [0.6_DFP, 0.6_DFP]), &
          "triangle shape: outside")
END BLOCK

! Test 5: a warped quadrangle is the triangles 1-2-3 and 1-3-4
BLOCK
  REAL(DFP) :: xij(3, 4)
  xij(1, :) = [0.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP]
  xij(2, :) = [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP]
  xij(3, :) = [0.0_DFP, 0.0_DFP, 0.3_DFP, 0.0_DFP]
  CALL OK(Contains_Point_Quadrangle(ref3, xij, &
                                    SUM(xij(:, [1, 2, 3]), dim=2) &
                                    / 3.0_DFP), "warped: triangle 1-2-3")
  CALL OK(Contains_Point_Quadrangle(ref3, xij, &
                                    SUM(xij(:, [1, 3, 4]), dim=2) &
                                    / 3.0_DFP), "warped: triangle 1-3-4")
  CALL OK(.NOT. Contains_Point_Quadrangle(ref3, xij, &
                                          SUM(xij, dim=2) / 4.0_DFP), &
          "warped: mean of the vertices")
END BLOCK

! Test 6: the coordinates of a reference quadrangle have 2 rows, also for
! nsd = 3
BLOCK
  CALL OK(SIZE(ref3%xij, 1) .EQ. 2, "reference quadrangle: 2 rows")
  CALL OK(Contains_Point_Quadrangle(ref3, ref3%xij, &
                                    [0.5_DFP, -0.5_DFP, 0.0_DFP]), &
          "reference quadrangle: inside")
  CALL OK(.NOT. Contains_Point_Quadrangle(ref3, ref3%xij, &
                                          [0.5_DFP, -0.5_DFP, 0.1_DFP]), &
          "reference quadrangle: off the plane")
END BLOCK

END PROGRAM main
