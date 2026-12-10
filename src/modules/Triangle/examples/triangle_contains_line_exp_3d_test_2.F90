!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing triangle_contains_line_exp_3d for degenerate input

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE Triangle_Method, ONLY: triangle_contains_line_exp_3d
IMPLICIT NONE

! Test 1: the two points of the line are equal
BLOCK
  REAL(DFP) :: t(3, 3), p(3), pint(3)
  LOGICAL(LGT) :: inside

  t(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  t(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  t(:, 3) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  p = [0.25_DFP, 0.25_DFP, 1.0_DFP]

  ! values that the routine must overwrite
  inside = .TRUE.
  pint = 5.0_DFP
  CALL triangle_contains_line_exp_3d(t, p, p, inside, pint)
  CALL OK(.NOT. inside, "degenerate line: inside is false")
  CALL OK(ALL(pint .EQ. 0.0_DFP), "degenerate line: pint is zero")
END BLOCK

! Test 2: two vertices of the triangle are equal
BLOCK
  REAL(DFP) :: t(3, 3), p1(3), p2(3), pint(3)
  LOGICAL(LGT) :: inside

  t(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  t(:, 2) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  t(:, 3) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  p1 = [0.5_DFP, 0.0_DFP, -1.0_DFP]
  p2 = [0.5_DFP, 0.0_DFP, 1.0_DFP]

  inside = .TRUE.
  pint = 5.0_DFP
  CALL triangle_contains_line_exp_3d(t, p1, p2, inside, pint)
  CALL OK(.NOT. inside, "degenerate triangle: inside is false")
  CALL OK(ALL(pint .EQ. 0.0_DFP), "degenerate triangle: pint is zero")
END BLOCK

! Test 3: the vertices are different but collinear
BLOCK
  REAL(DFP) :: t(3, 3), p1(3), p2(3), pint(3)
  LOGICAL(LGT) :: inside

  t(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  t(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  t(:, 3) = [2.0_DFP, 0.0_DFP, 0.0_DFP]
  p1 = [0.5_DFP, 0.0_DFP, -1.0_DFP]
  p2 = [0.5_DFP, 0.0_DFP, 1.0_DFP]

  inside = .TRUE.
  pint = 5.0_DFP
  CALL triangle_contains_line_exp_3d(t, p1, p2, inside, pint)
  CALL OK(.NOT. inside, "collinear vertices: inside is false")
  CALL OK(ALL(pint .EQ. 0.0_DFP), "collinear vertices: pint is zero")
END BLOCK

END PROGRAM main
