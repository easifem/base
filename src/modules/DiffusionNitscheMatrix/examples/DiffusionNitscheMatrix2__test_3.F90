!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Consistency matrix of a slanted face and of a face of a tetrahedron
!
! - Test 1: the triangle (0,0), (1,0), (0,1) with linear shape functions
!   N = [1-x-y, x, y]. The face is the hypotenuse, with length sqrt(2) and
!   n = (1, 1)/sqrt(2). Both components of the normal contribute. The
!   fluxes are g = [-2, 1, 1]/sqrt(2). The thickness is t = 0.5.
!   For k = 4, M(:,1) = 0 and M(:,2) = M(:,3) = k t [-1, 1/2, 1/2].
! - Test 2: the same face with k = 1 + x at the face points.
!   M(:,2) = t 5/6 [-2, 1, 1], M(:,3) = t 2/3 [-2, 1, 1].
! - Test 3: the tetrahedron (0,0,0), (1,0,0), (0,1,0), (0,0,1) with linear
!   shape functions. The face is z = 0 with n = (0, 0, -1) and area 1/2.
!   The fluxes are g = [1, 0, 0, -1]. For k = 3,
!   M(:,a) = k/6 [1, 0, 0, -1] for a = 1, 2, 3, and M(:,4) = 0.

PROGRAM main
USE BaseType, ONLY: FaceFEWorkData_
USE DiffusionNitscheMatrix_Method, ONLY: DiffusionNitscheMatrix2_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: ans(4, 4)
INTEGER(I4B) :: nrow, ncol

! Test 1: slanted face, constant k
BLOCK
  TYPE(FaceFEWorkData_) :: face
  REAL(DFP) :: xq(2), ref(3, 3)

  CALL MakeTriangleFace(face, xq)
  CALL DiffusionNitscheMatrix2_(obj=face, k=4.0_DFP, ans=ans, &
                                nrow=nrow, ncol=ncol)
  ref(:, 1) = 0.0_DFP
  ref(:, 2) = [-2.0_DFP, 1.0_DFP, 1.0_DFP]
  ref(:, 3) = ref(:, 2)

  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "triangle: nrow and ncol")
  CALL OK(ALL(ABS(ans(1:3, 1:3) - ref) .LE. tol), &
          "triangle: slanted face, constant k")
END BLOCK

! Test 2: slanted face, k = 1 + x at the face points
BLOCK
  TYPE(FaceFEWorkData_) :: face
  REAL(DFP) :: xq(2), ref(3, 3)

  CALL MakeTriangleFace(face, xq)
  CALL DiffusionNitscheMatrix2_(obj=face, k=1.0_DFP + xq, ans=ans, &
                                nrow=nrow, ncol=ncol)
  ref(:, 1) = 0.0_DFP
  ref(:, 2) = [-10.0_DFP, 5.0_DFP, 5.0_DFP] / 12.0_DFP
  ref(:, 3) = [-2.0_DFP, 1.0_DFP, 1.0_DFP] / 3.0_DFP

  CALL OK(ALL(ABS(ans(1:3, 1:3) - ref) .LE. tol), &
          "triangle: slanted face, k = 1 + x")
END BLOCK

! Test 3: face of a tetrahedron
BLOCK
  TYPE(FaceFEWorkData_) :: face
  REAL(DFP) :: ref(4, 4)
  INTEGER(I4B) :: ii

  CALL MakeTetrahedronFace(face)
  CALL DiffusionNitscheMatrix2_(obj=face, k=3.0_DFP, ans=ans, &
                                nrow=nrow, ncol=ncol)
  ref = 0.0_DFP
  DO ii = 1, 3
    ref(:, ii) = [0.5_DFP, 0.0_DFP, 0.0_DFP, -0.5_DFP]
  END DO

  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "tetrahedron: nrow and ncol")
  CALL OK(ALL(ABS(ans - ref) .LE. tol), "tetrahedron: constant k")

  CALL DiffusionNitscheMatrix2_(obj=face, k=[3.0_DFP], ans=ans, &
                                nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(ans - ref) .LE. tol), "tetrahedron: k at the face point")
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
  ALLOCATE (obj%elemsd%N(3, 2), obj%elemsd%dNdXt(3, 2, 2))
  DO ips = 1, 2
    ! shape functions at (x, 1 - x)
    obj%elemsd%N(:, ips) = [0.0_DFP, x(ips), 1.0_DFP - x(ips)]
    obj%elemsd%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
    obj%elemsd%dNdXt(:, 2, ips) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
  END DO

  obj%facetElemsd%nsd = 2
  obj%facetElemsd%nips = 2
  obj%facetElemsd%ws = [1.0_DFP, 1.0_DFP]
  ! half of the length of the face
  obj%facetElemsd%js = [c, c]
  obj%facetElemsd%thickness = [0.5_DFP, 0.5_DFP]
  obj%facetElemsd%normal = RESHAPE([c, c, 0.0_DFP, c, c, 0.0_DFP], [3, 2])
END SUBROUTINE MakeTriangleFace

SUBROUTINE MakeTetrahedronFace(obj)
  TYPE(FaceFEWorkData_), INTENT(INOUT) :: obj
  !! face z = 0 of the tetrahedron

  REAL(DFP), PARAMETER :: third = 1.0_DFP / 3.0_DFP

  ! one point at the centroid is exact for linear functions
  obj%elemsd%nsd = 3
  obj%elemsd%nns = 4
  obj%elemsd%nips = 1
  ALLOCATE (obj%elemsd%N(4, 1), obj%elemsd%dNdXt(4, 3, 1))
  obj%elemsd%N(:, 1) = [third, third, third, 0.0_DFP]
  obj%elemsd%dNdXt(:, 1, 1) = [-1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP]
  obj%elemsd%dNdXt(:, 2, 1) = [-1.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP]
  obj%elemsd%dNdXt(:, 3, 1) = [-1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP]

  obj%facetElemsd%nsd = 3
  obj%facetElemsd%nips = 1
  obj%facetElemsd%ws = [0.5_DFP]
  obj%facetElemsd%js = [1.0_DFP]
  obj%facetElemsd%thickness = [1.0_DFP]
  obj%facetElemsd%normal = RESHAPE([0.0_DFP, 0.0_DFP, -1.0_DFP], [3, 1])
END SUBROUTINE MakeTetrahedronFace

END PROGRAM main
