!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Flux matrix of the bottom face of a unit square
!
! The cell is the unit square with bilinear shape functions
! N1 = (1-x)(1-y), N2 = x(1-y), N3 = xy, N4 = (1-x)y. The face is y = 0
! with the outward normal n = (0, -1). Two Gauss points integrate the
! matrix exactly. On the face N1 = 1-x, N2 = x, N3 = N4 = 0, and the
! fluxes grad N.n of N1..N4 are 1-x, x, -x, -(1-x).
!
! - Test 1: k = 2. M(1,:) = k [1/3, 1/6, -1/6, -1/3],
!   M(2,:) = k [1/6, 1/3, -1/3, -1/6], rows 3 and 4 are zero.
! - Test 2: k = 1 + x. M(1,1) = 5/12, M(1,2) = 1/4, M(2,2) = 7/12.
! - Test 3: a constant u has no flux, so every row of M sums to zero.
! - Test 4: the overload with a constant k = 2 gives the matrix of test 1.

PROGRAM main
USE BaseType, ONLY: FaceFEWorkData_
USE DiffusionNitscheMatrix_Method, ONLY: DiffusionNitscheMatrix1_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FaceFEWorkData_) :: face
REAL(DFP) :: ans(6, 6), xq(2), ref(4, 4)
INTEGER(I4B) :: nrow, ncol
LOGICAL(LGT) :: isok

CALL MakeFace(face, xq)

! Test 1: constant k
CALL DiffusionNitscheMatrix1_(obj=face, k=[2.0_DFP, 2.0_DFP], ans=ans, &
                              nrow=nrow, ncol=ncol)
ref = 0.0_DFP
ref(1, :) = 2.0_DFP * [1.0_DFP / 3.0_DFP, 1.0_DFP / 6.0_DFP, &
                       -1.0_DFP / 6.0_DFP, -1.0_DFP / 3.0_DFP]
ref(2, :) = 2.0_DFP * [1.0_DFP / 6.0_DFP, 1.0_DFP / 3.0_DFP, &
                       -1.0_DFP / 3.0_DFP, -1.0_DFP / 6.0_DFP]
CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "nrow and ncol are nns")
CALL OK(ALL(ABS(ans(1:4, 1:4) - ref) .LE. tol), "k = 2: exact matrix")

! Test 2: k = 1 + x at the face points
CALL DiffusionNitscheMatrix1_(obj=face, k=1.0_DFP + xq, ans=ans, &
                              nrow=nrow, ncol=ncol)
isok = ABS(ans(1, 1) - 5.0_DFP / 12.0_DFP) .LE. tol .AND. &
       ABS(ans(1, 2) - 0.25_DFP) .LE. tol .AND. &
       ABS(ans(2, 2) - 7.0_DFP / 12.0_DFP) .LE. tol
CALL OK(isok, "k = 1 + x: M(1,1), M(1,2), M(2,2)")

! Test 3: no flux of a constant
CALL OK(ALL(ABS(SUM(ans(1:4, 1:4), DIM=2)) .LE. tol), &
        "row sums are zero")

! Test 4: constant k
CALL DiffusionNitscheMatrix1_(obj=face, k=2.0_DFP, ans=ans, nrow=nrow, &
                              ncol=ncol)
CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4 .AND. &
        ALL(ABS(ans(1:4, 1:4) - ref) .LE. tol), "constant k = 2")

CONTAINS

SUBROUTINE MakeFace(obj, x)
  TYPE(FaceFEWorkData_), INTENT(INOUT) :: obj
  !! face data, set by hand
  REAL(DFP), INTENT(OUT) :: x(2)
  !! x coordinates of the quadrature points on the face

  INTEGER(I4B) :: ips

  x = 0.5_DFP + [-0.5_DFP, 0.5_DFP] / SQRT(3.0_DFP)

  obj%elemsd%nsd = 2
  obj%elemsd%nns = 4
  obj%elemsd%nips = 2
  ALLOCATE (obj%elemsd%N(4, 2), obj%elemsd%dNdXt(4, 2, 2))
  DO ips = 1, 2
    ! shape functions at (x, 0)
    obj%elemsd%N(:, ips) = [1.0_DFP - x(ips), x(ips), 0.0_DFP, 0.0_DFP]
    ! dN/dx at (x, 0)
    obj%elemsd%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP]
    ! dN/dy at (x, 0)
    obj%elemsd%dNdXt(:, 2, ips) = [-(1.0_DFP - x(ips)), -x(ips), x(ips), &
                                   1.0_DFP - x(ips)]
  END DO

  obj%facetElemsd%nsd = 2
  obj%facetElemsd%nips = 2
  obj%facetElemsd%ws = [1.0_DFP, 1.0_DFP]
  obj%facetElemsd%js = [0.5_DFP, 0.5_DFP]
  obj%facetElemsd%thickness = [1.0_DFP, 1.0_DFP]
  obj%facetElemsd%normal = RESHAPE([0.0_DFP, -1.0_DFP, 0.0_DFP, &
                                    0.0_DFP, -1.0_DFP, 0.0_DFP], [3, 2])
END SUBROUTINE MakeFace

END PROGRAM main
