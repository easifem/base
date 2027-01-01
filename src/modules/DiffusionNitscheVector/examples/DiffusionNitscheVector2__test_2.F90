!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Add the scaled penalty vector of a face to an existing vector
!
! The cell is the unit square with bilinear shape functions. The face is
! y = 0. Two Gauss points integrate the vectors exactly.
! The exact penalty vectors V are
!
! - alpha = 2, g = x: V = [1/3, 2/3, 0, 0]
! - alpha = 1 + x, g = x: V = [1/4, 7/12, 0, 0]
!
! The old values of ans are all different. Each test uses alpha = 1 + x at the
! face points and a constant alpha = 2. It calls the overloads with the face
! data and those with the shape data. It also uses only the first 2 test
! functions, and checks that the values of ans after tsize do not change.
!
! - Test 1: addContribution is true, ans = 0.5 * ans - 3 * V.
! - Test 2: addContribution is true, ansCoeff = 1, scale = 1,
!   ans = ans + V.
! - Test 3: addContribution is false, ans = -3 * V. The value of ansCoeff
!   has no effect.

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

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: old(6) = &
                        [11.0_DFP, 12.0_DFP, 13.0_DFP, &
                         14.0_DFP, 15.0_DFP, 16.0_DFP]
TYPE(FaceFEWorkData_) :: square
TYPE(ElemshapeData_) :: test
REAL(DFP) :: ans(6), xq(2), refConst(4), refVar(4)
INTEGER(I4B) :: tsize

! quadrature points on the face, x coordinate
xq = 0.5_DFP + [-0.5_DFP, 0.5_DFP] / SQRT(3.0_DFP)

CALL MakeSquareFace(square, xq)

! only the first 2 test functions
test%nsd = 2
test%nns = 2
test%nips = 2
test%N = square%elemsd%N(1:2, :)
test%dNdXt = square%elemsd%dNdXt(1:2, :, :)

refConst = [1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP] / 3.0_DFP
refVar = [3.0_DFP, 7.0_DFP, 0.0_DFP, 0.0_DFP] / 12.0_DFP

! Test 1: scale the old values and add the scaled vector
CALL Check(0.5_DFP, -3.0_DFP, math%yes, 0.5_DFP, "0.5 * ans - 3 * V")

! Test 2: add the vector to the old values
CALL Check(1.0_DFP, 1.0_DFP, math%yes, 1.0_DFP, "ans + V")

! Test 3: overwrite the old values
CALL Check(0.5_DFP, -3.0_DFP, math%no, 0.0_DFP, "overwrite, -3 * V")

CONTAINS

SUBROUTINE Check(ansCoeff, scale, addContribution, oldCoeff, label)
  REAL(DFP), INTENT(IN) :: ansCoeff, scale
  !! coefficients given to the method
  LOGICAL(LGT), INTENT(IN) :: addContribution
  !! given to the method
  REAL(DFP), INTENT(IN) :: oldCoeff
  !! expected coefficient of the old values
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks

  ans = old
  CALL DiffusionNitscheVector2_( &
    obj=square, &
    alpha=1.0_DFP + xq, g=xq, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, tsize=tsize)
  CALL OK(IsExact(oldCoeff * old(1:4) + scale * refVar, 4_I4B), &
          label//": obj, alpha = 1 + x")

  ans = old
  CALL DiffusionNitscheVector2_( &
    obj=square, &
    alpha=2.0_DFP, g=xq, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, tsize=tsize)
  CALL OK(IsExact(oldCoeff * old(1:4) + scale * refConst, 4_I4B), &
          label//": obj, constant alpha")

  ans = old
  CALL DiffusionNitscheVector2_( &
    testCellElemsd=square%elemsd, facetElemsd=square%facetElemsd, &
    alpha=1.0_DFP + xq, g=xq, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, tsize=tsize)
  CALL OK(IsExact(oldCoeff * old(1:4) + scale * refVar, 4_I4B), &
          label//": elemsd, alpha = 1 + x")

  ans = old
  CALL DiffusionNitscheVector2_( &
    testCellElemsd=square%elemsd, facetElemsd=square%facetElemsd, &
    alpha=2.0_DFP, g=xq, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, tsize=tsize)
  CALL OK(IsExact(oldCoeff * old(1:4) + scale * refConst, 4_I4B), &
          label//": elemsd, constant alpha")

  ans = old
  CALL DiffusionNitscheVector2_( &
    testCellElemsd=test, facetElemsd=square%facetElemsd, &
    alpha=1.0_DFP + xq, g=xq, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, tsize=tsize)
  CALL OK(IsExact(oldCoeff * old(1:4) + scale * refVar, 2_I4B), &
          label//": 2 test functions, alpha = 1 + x")

  ans = old
  CALL DiffusionNitscheVector2_( &
    testCellElemsd=test, facetElemsd=square%facetElemsd, &
    alpha=2.0_DFP, g=xq, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, tsize=tsize)
  CALL OK(IsExact(oldCoeff * old(1:4) + scale * refConst, 2_I4B), &
          label//": 2 test functions, constant alpha")
END SUBROUTINE Check

FUNCTION IsExact(ref, n) RESULT(isok)
  REAL(DFP), INTENT(IN) :: ref(4)
  !! exact vector, the first n values are used
  INTEGER(I4B), INTENT(IN) :: n
  !! expected tsize
  LOGICAL(LGT) :: isok
  !! true if tsize and the values are exact and the rest of ans is
  !! unchanged

  isok = tsize .EQ. n .AND. ALL(ABS(ans(1:n) - ref(1:n)) .LE. tol) &
         .AND. ALL(ans(n + 1:) .EQ. old(n + 1:))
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
