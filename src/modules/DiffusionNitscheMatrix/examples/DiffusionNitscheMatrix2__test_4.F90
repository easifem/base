!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale the consistency matrix of a face and add it to ans
!
! The cell is the unit square with bilinear shape functions. The face is
! y = 0 with the outward normal n = (0, -1). Two Gauss points integrate the
! matrix exactly. The consistency matrix M is the transpose of the flux
! matrix. Its columns 3 and 4 are zero. Its first two columns are
!
! - k = 2: [2/3, 1/3, -1/3, -2/3], [1/3, 2/3, -2/3, -1/3]
! - k = 1 + x: [5/12, 1/4, -1/4, -5/12], [1/4, 7/12, -7/12, -1/4]
!
! Each test uses k at the face points and a constant k. The old value of
! ans(i, j) is i + 10 j.
!
! - Test 1: addContribution is true, ans = 3 ans - 0.5 M.
! - Test 2: addContribution is false, ans = -0.5 M. The old values of ans
!   and ansCoeff have no effect.
! - Test 3: two calls with ansCoeff = 1 add 2 M to ans.
!
! All tests check that the values outside nrow and ncol do not change.

PROGRAM main
USE BaseType, ONLY: FaceFEWorkData_
USE BaseType, ONLY: math => TypeMathOpt
USE DiffusionNitscheMatrix_Method, ONLY: DiffusionNitscheMatrix2_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FaceFEWorkData_) :: face
REAL(DFP) :: ans(6, 6), old(6, 6), xq(2), refConst(4, 4), refVar(4, 4)
INTEGER(I4B) :: nrow, ncol, ii, jj

CALL MakeFace(face, xq)

DO jj = 1, 6
  DO ii = 1, 6
    old(ii, jj) = REAL(ii + 10 * jj, kind=DFP)
  END DO
END DO

refConst = 0.0_DFP
refConst(:, 1) = [2.0_DFP, 1.0_DFP, -1.0_DFP, -2.0_DFP] / 3.0_DFP
refConst(:, 2) = [1.0_DFP, 2.0_DFP, -2.0_DFP, -1.0_DFP] / 3.0_DFP

refVar = 0.0_DFP
refVar(:, 1) = [5.0_DFP, 3.0_DFP, -3.0_DFP, -5.0_DFP] / 12.0_DFP
refVar(:, 2) = [3.0_DFP, 7.0_DFP, -7.0_DFP, -3.0_DFP] / 12.0_DFP

! Test 1: scale ans and add the scaled matrix
ans = old
CALL DiffusionNitscheMatrix2_( &
  obj=face, k=1.0_DFP + xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
  addContribution=math%yes, ans=ans, nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "add, k = 1 + x: nrow and ncol")
CALL OK(IsExact(3.0_DFP * old(1:4, 1:4) - 0.5_DFP * refVar), &
        "add, k = 1 + x: matrix")

ans = old
CALL DiffusionNitscheMatrix2_( &
  obj=face, k=2.0_DFP, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
  addContribution=math%yes, ans=ans, nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "add, constant k: nrow and ncol")
CALL OK(IsExact(3.0_DFP * old(1:4, 1:4) - 0.5_DFP * refConst), &
        "add, constant k: matrix")

! Test 2: overwrite ans with the scaled matrix
ans = old
CALL DiffusionNitscheMatrix2_( &
  obj=face, k=1.0_DFP + xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
  addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
CALL OK(IsExact(-0.5_DFP * refVar), "set, k = 1 + x: matrix")

ans = old
CALL DiffusionNitscheMatrix2_( &
  obj=face, k=2.0_DFP, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
  addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
CALL OK(IsExact(-0.5_DFP * refConst), "set, constant k: matrix")

! Test 3: accumulate two calls
ans = old
DO ii = 1, 2
  CALL DiffusionNitscheMatrix2_( &
    obj=face, k=1.0_DFP + xq, ansCoeff=1.0_DFP, scale=1.0_DFP, &
    addContribution=math%yes, ans=ans, nrow=nrow, ncol=ncol)
END DO
CALL OK(IsExact(old(1:4, 1:4) + 2.0_DFP * refVar), &
        "two calls, k = 1 + x: matrix")

ans = old
DO ii = 1, 2
  CALL DiffusionNitscheMatrix2_( &
    obj=face, k=2.0_DFP, ansCoeff=1.0_DFP, scale=1.0_DFP, &
    addContribution=math%yes, ans=ans, nrow=nrow, ncol=ncol)
END DO
CALL OK(IsExact(old(1:4, 1:4) + 2.0_DFP * refConst), &
        "two calls, constant k: matrix")

CONTAINS

FUNCTION IsExact(ref) RESULT(isok)
  REAL(DFP), INTENT(IN) :: ref(4, 4)
  !! exact value of ans(1:4, 1:4)
  LOGICAL(LGT) :: isok
  !! true if the block is exact and the rest of ans is unchanged

  isok = ALL(ABS(ans(1:4, 1:4) - ref) .LE. tol) .AND. &
         ALL(ans(5:, :) .EQ. old(5:, :)) .AND. &
         ALL(ans(:, 5:) .EQ. old(:, 5:))
END FUNCTION IsExact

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
