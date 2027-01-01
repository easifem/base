!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Add the scaled consistency matrix of a face to an existing matrix
!
! The cell is the unit square with bilinear shape functions. The face is
! y = 0 with the outward normal n = (0, -1). Two Gauss points integrate
! the matrix exactly. The exact consistency matrix M is zero in
! columns 3 and 4. Columns 1 and 2 are
!
! - k = 2: [2/3, 1/3, -1/3, -2/3], [1/3, 2/3, -2/3, -1/3]
! - k = 1 + x: [5/12, 1/4, -1/4, -5/12], [1/4, 7/12, -7/12, -1/4]
!
! The old values of ans are all different. Each test uses k = 1 + x at the
! face points and a constant k = 2. Each test also checks nrow, ncol and
! that the values outside nrow and ncol do not change.
!
! - Test 1: addContribution is true, ans = 0.5 * ans - 3 * M.
! - Test 2: addContribution is true, ansCoeff = 1, scale = 1,
!   ans = ans + M.
! - Test 3: addContribution is false, ans = -3 * M. The value of ansCoeff
!   has no effect.

PROGRAM main
USE BaseType, ONLY: FaceFEWorkData_
USE BaseType, ONLY: math => TypeMathOpt
USE DiffusionNitscheMatrix_Method, ONLY: DiffusionNitscheMatrix2_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FaceFEWorkData_) :: face
REAL(DFP) :: ans(6, 6), old(6, 6), xq(2), refConst(4, 4), refVar(4, 4)
INTEGER(I4B) :: nrow, ncol, ii, jj

CALL MakeFace(face, xq)

refConst = 0.0_DFP
refConst(:, 1) = [2.0_DFP, 1.0_DFP, -1.0_DFP, -2.0_DFP] / 3.0_DFP
refConst(:, 2) = [1.0_DFP, 2.0_DFP, -2.0_DFP, -1.0_DFP] / 3.0_DFP

refVar = 0.0_DFP
refVar(:, 1) = [5.0_DFP, 3.0_DFP, -3.0_DFP, -5.0_DFP] / 12.0_DFP
refVar(:, 2) = [3.0_DFP, 7.0_DFP, -7.0_DFP, -3.0_DFP] / 12.0_DFP

DO jj = 1, 6
  DO ii = 1, 6
    old(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO

! Test 1: scale the old values and add the scaled consistency matrix
CALL Check(0.5_DFP, -3.0_DFP, math%yes, 0.5_DFP, "0.5 * ans - 3 * M")

! Test 2: add the consistency matrix to the old values
CALL Check(1.0_DFP, 1.0_DFP, math%yes, 1.0_DFP, "ans + M")

! Test 3: overwrite the old values
CALL Check(0.5_DFP, -3.0_DFP, math%no, 0.0_DFP, "overwrite, -3 * M")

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
  CALL DiffusionNitscheMatrix2_( &
    obj=face, k=1.0_DFP + xq, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(IsExact(oldCoeff * old(1:4, 1:4) + scale * refVar), &
          label//", k = 1 + x")

  ans = old
  CALL DiffusionNitscheMatrix2_( &
    obj=face, k=2.0_DFP, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(IsExact(oldCoeff * old(1:4, 1:4) + scale * refConst), &
          label//", constant k")
END SUBROUTINE Check

FUNCTION IsExact(ref) RESULT(isok)
  REAL(DFP), INTENT(IN) :: ref(4, 4)
  !! exact values of the updated block
  LOGICAL(LGT) :: isok
  !! true if nrow, ncol and the block are exact and the rest of ans is
  !! unchanged

  isok = nrow .EQ. 4 .AND. ncol .EQ. 4 .AND. &
         ALL(ABS(ans(1:4, 1:4) - ref) .LE. tol) .AND. &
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
