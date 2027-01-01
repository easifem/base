!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty vector of a face of a square and of a triangle
!
! Square: the unit square with bilinear shape functions. The face is
! y = 0 with n = (0, -1).
! The shape functions on the face are [1-x, x, 0, 0].
!
! - alpha = 2, g = x: V = [1/3, 2/3, 0, 0]
! - alpha = 1 + x, g = x: V = [1/4, 7/12, 0, 0]
!
! Triangle: (0,0), (1,0), (0,1) with N = [1-x-y, x, y]. The face is the
! hypotenuse, with length sqrt(2), n = (1, 1)/sqrt(2) and thickness 0.5.
! The shape functions on the face are [0, x, 1-x].
!
! - alpha = 4, g = 1: V = sqrt(2) [0, 1, 1]
! - alpha = 1 + x, g = x: V = sqrt(2)/2 [0, 7/12, 1/4]
!
! Two Gauss points on each face integrate these vectors exactly.
!
! - Test 1: square, all four overloads.
! - Test 2: square, only the first 2 test functions. The values of `ans`
!   after `tsize` do not change.
! - Test 3: triangle, constant alpha and alpha at the face points.
! - Test 4: square, g from nodal values. The vector is the matrix of
!   DiffusionNitscheMatrix3_ times the nodal values.

PROGRAM main
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: FaceFEWorkData_
USE DiffusionNitscheMatrix_Method, ONLY: DiffusionNitscheMatrix3_
USE DiffusionNitscheVector_Method, ONLY: DiffusionNitscheVector2_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: old = 99.0_DFP
REAL(DFP), PARAMETER :: one(2) = 1.0_DFP
TYPE(FaceFEWorkData_) :: square, triangle
REAL(DFP) :: ans(6), xq(2), refConst(4), refVar(4)
INTEGER(I4B) :: tsize

! quadrature points on the face, x coordinate
xq = 0.5_DFP + [-0.5_DFP, 0.5_DFP] / SQRT(3.0_DFP)

CALL MakeSquareFace(square, xq)
CALL MakeTriangleFace(triangle, xq)

refConst = [1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP] / 3.0_DFP
refVar = [3.0_DFP, 7.0_DFP, 0.0_DFP, 0.0_DFP] / 12.0_DFP

! Test 1: all overloads on the square
ans = old
CALL DiffusionNitscheVector2_(obj=square, alpha=1.0_DFP + xq, g=xq, ans=ans, &
                              tsize=tsize)
CALL OK(IsExact(refVar, 4_I4B), "square: obj, alpha = 1 + x")

ans = old
CALL DiffusionNitscheVector2_(obj=square, alpha=2.0_DFP, g=xq, ans=ans, &
                              tsize=tsize)
CALL OK(IsExact(refConst, 4_I4B), "square: obj, constant alpha")

ans = old
CALL DiffusionNitscheVector2_( &
  testCellElemsd=square%elemsd, facetElemsd=square%facetElemsd, &
  alpha=1.0_DFP + xq, g=xq, ans=ans, tsize=tsize)
CALL OK(IsExact(refVar, 4_I4B), "square: elemsd, alpha = 1 + x")

ans = old
CALL DiffusionNitscheVector2_( &
  testCellElemsd=square%elemsd, facetElemsd=square%facetElemsd, &
  alpha=2.0_DFP, g=xq, ans=ans, tsize=tsize)
CALL OK(IsExact(refConst, 4_I4B), "square: elemsd, constant alpha")

! Test 2: only the first 2 test functions
BLOCK
  TYPE(ElemshapeData_) :: test

  test%nsd = 2
  test%nns = 2
  test%nips = 2
  test%N = square%elemsd%N(1:2, :)
  test%dNdXt = square%elemsd%dNdXt(1:2, :, :)

  ans = old
  CALL DiffusionNitscheVector2_( &
    testCellElemsd=test, facetElemsd=square%facetElemsd, &
    alpha=1.0_DFP + xq, g=xq, ans=ans, tsize=tsize)
  CALL OK(IsExact(refVar, 2_I4B), "2 test functions, alpha = 1 + x")

  ans = old
  CALL DiffusionNitscheVector2_( &
    testCellElemsd=test, facetElemsd=square%facetElemsd, &
    alpha=2.0_DFP, g=xq, ans=ans, tsize=tsize)
  CALL OK(IsExact(refConst, 2_I4B), "2 test functions, constant alpha")
END BLOCK

! Test 3: slanted face of the triangle
BLOCK
  REAL(DFP) :: ref(3)

  ref = SQRT(2.0_DFP) * [0.0_DFP, 1.0_DFP, 1.0_DFP]
  ans = old
  CALL DiffusionNitscheVector2_(obj=triangle, alpha=4.0_DFP, g=one, &
                                ans=ans, tsize=tsize)
  CALL OK(IsExact(ref, 3_I4B), "triangle: constant alpha, g = 1")

  ref = SQRT(2.0_DFP) * [0.0_DFP, 7.0_DFP, 3.0_DFP] / 24.0_DFP
  ans = old
  CALL DiffusionNitscheVector2_(obj=triangle, alpha=1.0_DFP + xq, g=xq, &
                                ans=ans, tsize=tsize)
  CALL OK(IsExact(ref, 3_I4B), "triangle: alpha = 1 + x, g = x")
END BLOCK

! Test 4: the vector is the matrix times the nodal values of g
BLOCK
  REAL(DFP) :: mat(4, 4), gNodal(4), gFace(2), ref(4)
  INTEGER(I4B) :: nrow, ncol

  gNodal = [1.0_DFP, 3.0_DFP, -2.0_DFP, 5.0_DFP]
  gFace = MATMUL(TRANSPOSE(square%elemsd%N), gNodal)

  CALL DiffusionNitscheMatrix3_(obj=square, alpha=1.0_DFP + xq, ans=mat, &
                                nrow=nrow, ncol=ncol)
  ref = MATMUL(mat, gNodal)

  ans = old
  CALL DiffusionNitscheVector2_(obj=square, alpha=1.0_DFP + xq, g=gFace, &
                                ans=ans, tsize=tsize)
  CALL OK(IsExact(ref, 4_I4B), "vector is matrix times nodal values")
END BLOCK

CONTAINS

FUNCTION IsExact(ref, n) RESULT(isok)
  REAL(DFP), INTENT(IN) :: ref(:)
  !! exact vector, at least n values
  INTEGER(I4B), INTENT(IN) :: n
  !! expected tsize
  LOGICAL(LGT) :: isok
  !! true if tsize and the values are exact and the rest of ans is
  !! unchanged

  isok = tsize .EQ. n .AND. ALL(ABS(ans(1:n) - ref(1:n)) .LE. tol) &
         .AND. ALL(ans(n + 1:) .EQ. old)
END FUNCTION IsExact

SUBROUTINE MakeSquareFace(obj, x)
  TYPE(FaceFEWorkData_), INTENT(INOUT) :: obj
  !! face y = 0 of the unit square
  REAL(DFP), INTENT(IN) :: x(2)
  !! x coordinates of the quadrature points on the face

  INTEGER(I4B) :: ips

  obj%elemsd%nsd = 2
  obj%elemsd%nns = 4
  obj%elemsd%nips = 2
  ALLOCATE (obj%elemsd%N(4, 2), obj%elemsd%dNdXt(4, 2, 2))
  DO ips = 1, 2
    obj%elemsd%N(:, ips) = [1.0_DFP - x(ips), x(ips), 0.0_DFP, 0.0_DFP]
    ! dN/dx at (x, 0)
    obj%elemsd%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP]
    ! dN/dy at (x, 0)
    obj%elemsd%dNdXt(:, 2, ips) = [x(ips) - 1.0_DFP, -x(ips), x(ips), &
                                   1.0_DFP - x(ips)]
  END DO

  obj%facetElemsd%nsd = 2
  obj%facetElemsd%nips = 2
  obj%facetElemsd%ws = [1.0_DFP, 1.0_DFP]
  obj%facetElemsd%js = [0.5_DFP, 0.5_DFP]
  obj%facetElemsd%thickness = [1.0_DFP, 1.0_DFP]
  obj%facetElemsd%normal = RESHAPE([0.0_DFP, -1.0_DFP, 0.0_DFP, &
                                    0.0_DFP, -1.0_DFP, 0.0_DFP], [3, 2])
END SUBROUTINE MakeSquareFace

SUBROUTINE MakeTriangleFace(obj, x)
  TYPE(FaceFEWorkData_), INTENT(INOUT) :: obj
  !! hypotenuse of the triangle
  REAL(DFP), INTENT(IN) :: x(2)
  !! x coordinates of the quadrature points on the face

  REAL(DFP) :: c
  INTEGER(I4B) :: ips

  c = 1.0_DFP / SQRT(2.0_DFP)

  obj%elemsd%nsd = 2
  obj%elemsd%nns = 3
  obj%elemsd%nips = 2
  ALLOCATE (obj%elemsd%N(3, 2), obj%elemsd%dNdXt(3, 2, 2))
  DO ips = 1, 2
    obj%elemsd%N(:, ips) = [0.0_DFP, x(ips), 1.0_DFP - x(ips)]
    obj%elemsd%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
    obj%elemsd%dNdXt(:, 2, ips) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
  END DO

  obj%facetElemsd%nsd = 2
  obj%facetElemsd%nips = 2
  obj%facetElemsd%ws = [1.0_DFP, 1.0_DFP]
  obj%facetElemsd%js = [c, c]
  obj%facetElemsd%thickness = [0.5_DFP, 0.5_DFP]
  obj%facetElemsd%normal = RESHAPE([c, c, 0.0_DFP, c, c, 0.0_DFP], [3, 2])
END SUBROUTINE MakeTriangleFace

END PROGRAM main
