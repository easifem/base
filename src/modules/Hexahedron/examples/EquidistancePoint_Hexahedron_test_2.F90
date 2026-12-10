!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing EquidistancePoint_Hexahedron with order 0 in some or all
! directions, where the only point is the centre of that direction

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: p=2, q=0, r=0 puts three points on the x axis
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: expected(3, 3)

  expected = RESHAPE([-1, 0, 0, 0, 0, 0, 1, 0, 0], [3, 3])
  x = EquidistancePoint_Hexahedron(p=2_I4B, q=0_I4B, r=0_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 3]), "p=2,q=0,r=0: shape is (3, 3)")
  CALL OK(MAXVAL(ABS(x - expected)) .LT. tol, &
          "p=2,q=0,r=0: points on the x axis")
END BLOCK

! Test 2: p=0, q=1, r=0 puts two points on the y axis
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: expected(3, 2)

  expected = RESHAPE([0, -1, 0, 0, 1, 0], [3, 2])
  x = EquidistancePoint_Hexahedron(p=0_I4B, q=1_I4B, r=0_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 2]), "p=0,q=1,r=0: shape is (3, 2)")
  CALL OK(MAXVAL(ABS(x - expected)) .LT. tol, &
          "p=0,q=1,r=0: points on the y axis")
END BLOCK

! Test 3: p=1, q=1, r=0 puts four points on the plane z=0
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = EquidistancePoint_Hexahedron(p=1_I4B, q=1_I4B, r=0_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 4]), "p=1,q=1,r=0: shape is (3, 4)")
  CALL OK(MAXVAL(ABS(x(3, :))) .LT. tol, "p=1,q=1,r=0: z is 0")
  CALL OK(MAXVAL(ABS(ABS(x(1:2, :)) - 1.0_DFP)) .LT. tol, &
          "p=1,q=1,r=0: x and y are -1 or 1")
END BLOCK

! Test 4: order 0 with xij gives the centre of the box [0,2]x[0,1]x[0,3]
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: xij(3, 8)

  xij = RESHAPE([0, 0, 0, 2, 0, 0, 2, 1, 0, 0, 1, 0, &
                 0, 0, 3, 2, 0, 3, 2, 1, 3, 0, 1, 3], [3, 8])
  x = EquidistancePoint_Hexahedron(order=0_I4B, xij=xij)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 1]), "order 0, box: shape is (3, 1)")
  CALL OK(MAXVAL(ABS(x(:, 1) - [1.0_DFP, 0.5_DFP, 1.5_DFP])) .LT. tol, &
          "order 0, box: the box centre")
END BLOCK

END PROGRAM main
