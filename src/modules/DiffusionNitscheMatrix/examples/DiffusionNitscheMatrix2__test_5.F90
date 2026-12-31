!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale the consistency matrix and add it, unequal test and trial
!   functions
!
! The test functions are the 4 bilinear functions of the unit square. The
! face is y = 0 with the outward normal n = (0, -1). Two Gauss points
! integrate the matrix exactly. The columns of the consistency matrix M for
! the trial functions 1, x and 1-x on the face are
!
! - k = 2: [1, 1, -1, -1], [1/3, 2/3, -2/3, -1/3], [2/3, 1/3, -1/3, -2/3]
! - k = 1 + x: [2/3, 5/6, -5/6, -2/3], [1/4, 7/12, -7/12, -1/4],
!   [5/12, 1/4, -1/4, -5/12]
!
! - Test 1: 2 trial functions, 1 and x. The matrix is 4 x 2.
! - Test 2: 5 trial functions, 1, x, 1-x, 0 and 1. The matrix is 4 x 5.
!
! Each test uses k at the face points and a constant k. The old value of
! ans(i, j) is i + 10 j. With addContribution true the result is
! 3 ans - 0.5 M. With addContribution false it is -0.5 M. The tests also
! check that the values outside nrow and ncol do not change.

PROGRAM main
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE DiffusionNitscheMatrix_Method, ONLY: DiffusionNitscheMatrix2_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(ElemshapeData_) :: test, facet
REAL(DFP) :: ans(6, 6), old(6, 6), xq(2), refConst(4, 5), refVar(4, 5)
INTEGER(I4B) :: nrow, ncol, ii, jj

CALL MakeData(test, facet, xq)

DO jj = 1, 6
  DO ii = 1, 6
    old(ii, jj) = REAL(ii + 10 * jj, kind=DFP)
  END DO
END DO

! exact columns for the trial functions 1, x, 1-x, 0, 1
refConst = 0.0_DFP
refConst(:, 1) = [3.0_DFP, 3.0_DFP, -3.0_DFP, -3.0_DFP] / 3.0_DFP
refConst(:, 2) = [1.0_DFP, 2.0_DFP, -2.0_DFP, -1.0_DFP] / 3.0_DFP
refConst(:, 3) = [2.0_DFP, 1.0_DFP, -1.0_DFP, -2.0_DFP] / 3.0_DFP
refConst(:, 5) = refConst(:, 1)

refVar = 0.0_DFP
refVar(:, 1) = [8.0_DFP, 10.0_DFP, -10.0_DFP, -8.0_DFP] / 12.0_DFP
refVar(:, 2) = [3.0_DFP, 7.0_DFP, -7.0_DFP, -3.0_DFP] / 12.0_DFP
refVar(:, 3) = [5.0_DFP, 3.0_DFP, -3.0_DFP, -5.0_DFP] / 12.0_DFP
refVar(:, 5) = refVar(:, 1)

! Test 1: fewer trial functions than test functions
CALL Check(2_I4B, "4 test, 2 trial")

! Test 2: more trial functions than test functions
CALL Check(5_I4B, "4 test, 5 trial")

CONTAINS

SUBROUTINE Check(n, label)
  INTEGER(I4B), INTENT(IN) :: n
  !! number of trial functions, at most 5
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks

  TYPE(ElemshapeData_) :: trial
  REAL(DFP) :: allN(5)
  INTEGER(I4B) :: ips

  trial%nsd = 2
  trial%nns = n
  trial%nips = 2
  ALLOCATE (trial%N(n, 2))
  DO ips = 1, 2
    allN = [1.0_DFP, xq(ips), 1.0_DFP - xq(ips), 0.0_DFP, 1.0_DFP]
    trial%N(:, ips) = allN(1:n)
  END DO

  ans = old
  CALL DiffusionNitscheMatrix2_( &
    testCellElemsd=test, trialCellElemsd=trial, facetElemsd=facet, &
    k=1.0_DFP + xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=math%yes, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. n, &
          label//", add, k = 1 + x: nrow and ncol")
  CALL OK(IsExact(3.0_DFP, refVar, n), label//", add, k = 1 + x: matrix")

  ans = old
  CALL DiffusionNitscheMatrix2_( &
    testCellElemsd=test, trialCellElemsd=trial, facetElemsd=facet, &
    k=2.0_DFP, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=math%yes, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. n, &
          label//", add, constant k: nrow and ncol")
  CALL OK(IsExact(3.0_DFP, refConst, n), label//", add, constant k: matrix")

  ans = old
  CALL DiffusionNitscheMatrix2_( &
    testCellElemsd=test, trialCellElemsd=trial, facetElemsd=facet, &
    k=1.0_DFP + xq, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. n, &
          label//", set, k = 1 + x: nrow and ncol")
  CALL OK(IsExact(0.0_DFP, refVar, n), label//", set, k = 1 + x: matrix")

  ans = old
  CALL DiffusionNitscheMatrix2_( &
    testCellElemsd=test, trialCellElemsd=trial, facetElemsd=facet, &
    k=2.0_DFP, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. n, &
          label//", set, constant k: nrow and ncol")
  CALL OK(IsExact(0.0_DFP, refConst, n), label//", set, constant k: matrix")
END SUBROUTINE Check

FUNCTION IsExact(c, ref, n) RESULT(isok)
  REAL(DFP), INTENT(IN) :: c
  !! expected coefficient of the old values
  REAL(DFP), INTENT(IN) :: ref(:, :)
  !! exact flux matrix, at least 4 rows and n columns
  INTEGER(I4B), INTENT(IN) :: n
  !! number of columns to compare
  LOGICAL(LGT) :: isok
  !! true if the block is exact and the rest of ans is unchanged

  isok = ALL(ABS(ans(1:4, 1:n) - c * old(1:4, 1:n) &
                 + 0.5_DFP * ref(1:4, 1:n)) .LE. tol) .AND. &
         ALL(ans(5:, :) .EQ. old(5:, :)) .AND. &
         ALL(ans(:, n + 1:) .EQ. old(:, n + 1:))
END FUNCTION IsExact

SUBROUTINE MakeData(testObj, facetObj, x)
  TYPE(ElemshapeData_), INTENT(INOUT) :: testObj
  !! test functions, only the gradients
  TYPE(ElemshapeData_), INTENT(INOUT) :: facetObj
  !! face data
  REAL(DFP), INTENT(OUT) :: x(2)
  !! x coordinates of the quadrature points on the face

  INTEGER(I4B) :: ips

  x = 0.5_DFP + [-0.5_DFP, 0.5_DFP] / SQRT(3.0_DFP)

  testObj%nsd = 2
  testObj%nns = 4
  testObj%nips = 2
  ALLOCATE (testObj%dNdXt(4, 2, 2))
  DO ips = 1, 2
    ! dN/dx at (x, 0)
    testObj%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP]
    ! dN/dy at (x, 0)
    testObj%dNdXt(:, 2, ips) = [x(ips) - 1.0_DFP, -x(ips), x(ips), &
                                 1.0_DFP - x(ips)]
  END DO

  facetObj%nsd = 2
  facetObj%nips = 2
  facetObj%ws = [1.0_DFP, 1.0_DFP]
  facetObj%js = [0.5_DFP, 0.5_DFP]
  facetObj%thickness = [1.0_DFP, 1.0_DFP]
  facetObj%normal = RESHAPE([0.0_DFP, -1.0_DFP, 0.0_DFP, &
                             0.0_DFP, -1.0_DFP, 0.0_DFP], [3, 2])
END SUBROUTINE MakeData

END PROGRAM main
