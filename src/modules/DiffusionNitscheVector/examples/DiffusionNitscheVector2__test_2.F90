!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale the penalty vector of a face and add it to ans
!
! The cell is the unit square with bilinear shape functions. The face is
! y = 0 with n = (0, -1). The prescribed value is g = x. Two Gauss points
! integrate the penalty vector V exactly.
!
! - alpha = 2: V = [1/3, 2/3, 0, 0]
! - alpha = 1 + x: V = [1/4, 7/12, 0, 0]
!
! Each test uses alpha at the face points and a constant alpha. The old value
! of ans(i) is 10 i.
!
! - Test 1: face data, addContribution is true, ans = 3 ans - 0.5 V.
! - Test 2: face data, addContribution is false, ans = -0.5 V. The old
!   values of ans and ansCoeff have no effect.
! - Test 3: face data, two calls with ansCoeff = 1 add 2 V to ans.
! - Test 4: cell and facet shape data with only the first 2 test
!   functions, addContribution is true and false.
!
! All tests check that the values of ans after tsize do not change.

PROGRAM main
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: FaceFEWorkData_
USE BaseType, ONLY: math => TypeMathOpt
USE DiffusionNitscheVector_Method, ONLY: DiffusionNitscheVector2_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FaceFEWorkData_) :: square
REAL(DFP) :: ans(6), old(6), xq(2), refConst(4), refVar(4)
INTEGER(I4B) :: tsize, ii

! quadrature points on the face, x coordinate
xq = 0.5_DFP + [-0.5_DFP, 0.5_DFP] / SQRT(3.0_DFP)

CALL MakeSquareFace(square, xq)

old = [(10.0_DFP * ii, ii=1, 6)]
refConst = [1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP] / 3.0_DFP
refVar = [3.0_DFP, 7.0_DFP, 0.0_DFP, 0.0_DFP] / 12.0_DFP

! Test 1: scale ans and add the scaled vector
ans = old
CALL DiffusionNitscheVector2_( &
  obj=square, &
  alpha=1.0_DFP + xq, g=xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
  addContribution=math%yes, ans=ans, tsize=tsize)
CALL OK(IsExact(3.0_DFP, -0.5_DFP, refVar, 4_I4B), "add, alpha = 1 + x")

ans = old
CALL DiffusionNitscheVector2_( &
  obj=square, &
  alpha=2.0_DFP, g=xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
  addContribution=math%yes, ans=ans, tsize=tsize)
CALL OK(IsExact(3.0_DFP, -0.5_DFP, refConst, 4_I4B), "add, constant alpha")

! Test 2: overwrite ans with the scaled vector
ans = old
CALL DiffusionNitscheVector2_( &
  obj=square, &
  alpha=1.0_DFP + xq, g=xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
  addContribution=math%no, ans=ans, tsize=tsize)
CALL OK(IsExact(0.0_DFP, -0.5_DFP, refVar, 4_I4B), "set, alpha = 1 + x")

ans = old
CALL DiffusionNitscheVector2_( &
  obj=square, &
  alpha=2.0_DFP, g=xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
  addContribution=math%no, ans=ans, tsize=tsize)
CALL OK(IsExact(0.0_DFP, -0.5_DFP, refConst, 4_I4B), "set, constant alpha")

! Test 3: accumulate two calls
ans = old
DO ii = 1, 2
  CALL DiffusionNitscheVector2_( &
    obj=square, &
    alpha=1.0_DFP + xq, g=xq, ansCoeff=1.0_DFP, scale=1.0_DFP, &
    addContribution=math%yes, ans=ans, tsize=tsize)
END DO
CALL OK(IsExact(1.0_DFP, 2.0_DFP, refVar, 4_I4B), "two calls, alpha = 1 + x")

ans = old
DO ii = 1, 2
  CALL DiffusionNitscheVector2_( &
    obj=square, &
    alpha=2.0_DFP, g=xq, ansCoeff=1.0_DFP, scale=1.0_DFP, &
    addContribution=math%yes, ans=ans, tsize=tsize)
END DO
CALL OK(IsExact(1.0_DFP, 2.0_DFP, refConst, 4_I4B), &
        "two calls, constant alpha")

! Test 4: cell and facet shape data, only the first 2 test functions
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
    alpha=1.0_DFP + xq, g=xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=math%yes, ans=ans, tsize=tsize)
  CALL OK(IsExact(3.0_DFP, -0.5_DFP, refVar, 2_I4B), &
          "2 test functions, add, alpha = 1 + x")

  ans = old
  CALL DiffusionNitscheVector2_( &
    testCellElemsd=test, facetElemsd=square%facetElemsd, &
    alpha=2.0_DFP, g=xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=math%yes, ans=ans, tsize=tsize)
  CALL OK(IsExact(3.0_DFP, -0.5_DFP, refConst, 2_I4B), &
          "2 test functions, add, constant alpha")

  ans = old
  CALL DiffusionNitscheVector2_( &
    testCellElemsd=test, facetElemsd=square%facetElemsd, &
    alpha=1.0_DFP + xq, g=xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=math%no, ans=ans, tsize=tsize)
  CALL OK(IsExact(0.0_DFP, -0.5_DFP, refVar, 2_I4B), &
          "2 test functions, set, alpha = 1 + x")

  ans = old
  CALL DiffusionNitscheVector2_( &
    testCellElemsd=test, facetElemsd=square%facetElemsd, &
    alpha=2.0_DFP, g=xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=math%no, ans=ans, tsize=tsize)
  CALL OK(IsExact(0.0_DFP, -0.5_DFP, refConst, 2_I4B), &
          "2 test functions, set, constant alpha")
END BLOCK

CONTAINS

FUNCTION IsExact(c, s, ref, n) RESULT(isok)
  REAL(DFP), INTENT(IN) :: c
  !! expected coefficient of the old values
  REAL(DFP), INTENT(IN) :: s
  !! expected factor of the exact vector
  REAL(DFP), INTENT(IN) :: ref(:)
  !! exact vector, at least n values
  INTEGER(I4B), INTENT(IN) :: n
  !! expected tsize
  LOGICAL(LGT) :: isok
  !! true if tsize and the values are exact and the rest of ans is
  !! unchanged

  isok = tsize .EQ. n .AND. &
         ALL(ABS(ans(1:n) - c * old(1:n) - s * ref(1:n)) .LE. tol) .AND. &
         ALL(ans(n + 1:) .EQ. old(n + 1:))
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

END PROGRAM main
