!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty matrix of a slanted face and of a face of a tetrahedron
!
! - Test 1: the triangle (0,0), (1,0), (0,1) with linear shape functions
!   N = [1-x-y, x, y]. The face is the hypotenuse, with length sqrt(2).
!   The thickness is t = 0.5. For alpha = 4, the block of nodes 2 and 3 is
!   alpha t sqrt(2) [1/3, 1/6; 1/6, 1/3]. The rest is zero.
! - Test 2: the same face with alpha = 1 + x at the face points. The block
!   is t sqrt(2) [7/12, 1/4; 1/4, 5/12].
! - Test 3: the tetrahedron (0,0,0), (1,0,0), (0,1,0), (0,0,1) with linear
!   shape functions. The face is z = 0 with area 1/2. For alpha = 3, the
!   block of nodes 1, 2, 3 has 1/4 on the diagonal and 1/8 elsewhere. Row
!   and column 4 are zero.

PROGRAM main
USE BaseType, ONLY: FaceFEWorkData_
USE DiffusionNitscheMatrix_Method, ONLY: DiffusionNitscheMatrix3_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: ans(4, 4)
INTEGER(I4B) :: nrow, ncol

! Test 1: slanted face, constant alpha
BLOCK
  TYPE(FaceFEWorkData_) :: face
  REAL(DFP) :: xq(2), ref(3, 3)

  CALL MakeTriangleFace(face, xq)
  CALL DiffusionNitscheMatrix3_(obj=face, alpha=4.0_DFP, ans=ans, &
                                nrow=nrow, ncol=ncol)
  ref = 0.0_DFP
  ref(2, 2:3) = SQRT(2.0_DFP) * [2.0_DFP, 1.0_DFP] / 3.0_DFP
  ref(3, 2:3) = SQRT(2.0_DFP) * [1.0_DFP, 2.0_DFP] / 3.0_DFP

  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "triangle: nrow and ncol")
  CALL OK(ALL(ABS(ans(1:3, 1:3) - ref) .LE. tol), &
          "triangle: slanted face, constant alpha")
END BLOCK

! Test 2: slanted face, alpha = 1 + x at the face points
BLOCK
  TYPE(FaceFEWorkData_) :: face
  REAL(DFP) :: xq(2), ref(3, 3)

  CALL MakeTriangleFace(face, xq)
  CALL DiffusionNitscheMatrix3_(obj=face, alpha=1.0_DFP + xq, ans=ans, &
                                nrow=nrow, ncol=ncol)
  ref = 0.0_DFP
  ref(2, 2:3) = SQRT(2.0_DFP) * [7.0_DFP, 3.0_DFP] / 24.0_DFP
  ref(3, 2:3) = SQRT(2.0_DFP) * [3.0_DFP, 5.0_DFP] / 24.0_DFP

  CALL OK(ALL(ABS(ans(1:3, 1:3) - ref) .LE. tol), &
          "triangle: slanted face, alpha = 1 + x")
END BLOCK

! Test 3: face of a tetrahedron
BLOCK
  TYPE(FaceFEWorkData_) :: face
  REAL(DFP) :: ref(4, 4)
  INTEGER(I4B) :: ii

  CALL MakeTetrahedronFace(face)
  CALL DiffusionNitscheMatrix3_(obj=face, alpha=3.0_DFP, ans=ans, &
                                nrow=nrow, ncol=ncol)
  ref = 0.0_DFP
  DO ii = 1, 3
    ref(ii, 1:3) = 0.125_DFP
    ref(ii, ii) = 0.25_DFP
  END DO

  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "tetrahedron: nrow and ncol")
  CALL OK(ALL(ABS(ans - ref) .LE. tol), "tetrahedron: constant alpha")

  CALL DiffusionNitscheMatrix3_( &
    obj=face, alpha=[3.0_DFP, 3.0_DFP, 3.0_DFP], ans=ans, nrow=nrow, &
    ncol=ncol)
  CALL OK(ALL(ABS(ans - ref) .LE. tol), &
          "tetrahedron: alpha at the face points")
END BLOCK

CONTAINS

SUBROUTINE MakeTriangleFace(obj, x)
  TYPE(FaceFEWorkData_), INTENT(INOUT) :: obj
  !! hypotenuse of the triangle
  REAL(DFP), INTENT(OUT) :: x(2)
  !! x coordinates of the quadrature points on the face

  REAL(DFP) :: c
  INTEGER(I4B) :: ips

  x = 0.5_DFP + [-0.5_DFP, 0.5_DFP] / SQRT(3.0_DFP)
  c = 1.0_DFP / SQRT(2.0_DFP)

  obj%elemsd%nsd = 2
  obj%elemsd%nns = 3
  obj%elemsd%nips = 2
  ALLOCATE (obj%elemsd%N(3, 2))
  DO ips = 1, 2
    ! shape functions at (x, 1 - x)
    obj%elemsd%N(:, ips) = [0.0_DFP, x(ips), 1.0_DFP - x(ips)]
  END DO

  obj%facetElemsd%nsd = 2
  obj%facetElemsd%nips = 2
  obj%facetElemsd%ws = [1.0_DFP, 1.0_DFP]
  ! half of the length of the face
  obj%facetElemsd%js = [c, c]
  obj%facetElemsd%thickness = [0.5_DFP, 0.5_DFP]
END SUBROUTINE MakeTriangleFace

SUBROUTINE MakeTetrahedronFace(obj)
  TYPE(FaceFEWorkData_), INTENT(INOUT) :: obj
  !! face z = 0 of the tetrahedron

  REAL(DFP), PARAMETER :: h = 0.5_DFP
  REAL(DFP), PARAMETER :: z = 0.0_DFP

  ! the midpoints of the edges are exact for quadratic functions
  obj%elemsd%nsd = 3
  obj%elemsd%nns = 4
  obj%elemsd%nips = 3
  obj%elemsd%N = RESHAPE([h, h, z, z, z, h, h, z, h, z, h, z], [4, 3])

  obj%facetElemsd%nsd = 3
  obj%facetElemsd%nips = 3
  obj%facetElemsd%ws = [1.0_DFP, 1.0_DFP, 1.0_DFP] / 6.0_DFP
  obj%facetElemsd%js = [1.0_DFP, 1.0_DFP, 1.0_DFP]
  obj%facetElemsd%thickness = [1.0_DFP, 1.0_DFP, 1.0_DFP]
END SUBROUTINE MakeTetrahedronFace

END PROGRAM main
