!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing HeirarchicalBasisGradient_Triangle_ against central
! differences of HeirarchicalBasis_Triangle_ for all face orientations

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: HeirarchicalBasis_Triangle_
USE TriangleInterpolationUtility, ONLY: HeirarchicalBasisGradient_Triangle_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: order = 5, n = 21, np = 3
REAL(DFP), PARAMETER :: h = 1.0E-6_DFP, tol = 1.0E-6_DFP
REAL(DFP) :: x(2, np)
INTEGER(I4B) :: rot

x(:, 1) = [0.2_DFP, 0.3_DFP]
x(:, 2) = [0.5_DFP, 0.2_DFP]
x(:, 3) = [0.1_DFP, 0.6_DFP]

! Test 1: rotations of the face
DO rot = 0, 2
  CALL check([rot, 1_I4B], "face not reflected")
END DO

! Test 2: rotations of the reflected face
DO rot = 0, 2
  CALL check([rot, -1_I4B], "face reflected")
END DO

CONTAINS

SUBROUTINE check(faceOrient, label)
  INTEGER(I4B), INTENT(IN) :: faceOrient(2)
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP) :: g(np, n, 2), fp(np, n), fm(np, n), xp(2, np), xm(2, np)
  REAL(DFP) :: error
  INTEGER(I4B) :: dim, s(3), nrow, ncol

  CALL HeirarchicalBasisGradient_Triangle_(order=order, pe1=order, &
                          pe2=order, pe3=order, xij=x, edgeOrient1=1_I4B, &
                          edgeOrient2=1_I4B, edgeOrient3=1_I4B, &
                          faceOrient=faceOrient, refTriangle="UNIT", &
                          ans=g, tsize1=s(1), tsize2=s(2), tsize3=s(3))

  error = 0.0_DFP
  DO dim = 1, 2
    xp = x
    xm = x
    xp(dim, :) = xp(dim, :) + h
    xm(dim, :) = xm(dim, :) - h

    CALL HeirarchicalBasis_Triangle_(order=order, pe1=order, pe2=order, &
                                     pe3=order, xij=xp, refTriangle="UNIT", &
                                     edgeOrient1=1_I4B, edgeOrient2=1_I4B, &
                                     edgeOrient3=1_I4B, &
                                     faceOrient=faceOrient, ans=fp, &
                                     nrow=nrow, ncol=ncol)
    CALL HeirarchicalBasis_Triangle_(order=order, pe1=order, pe2=order, &
                                     pe3=order, xij=xm, refTriangle="UNIT", &
                                     edgeOrient1=1_I4B, edgeOrient2=1_I4B, &
                                     edgeOrient3=1_I4B, &
                                     faceOrient=faceOrient, ans=fm, &
                                     nrow=nrow, ncol=ncol)

    error = MAX(error, &
                MAXVAL(ABS(g(:, :, dim) - (fp - fm) / (2.0_DFP * h))))
  END DO

  CALL OK(error .LT. tol, label//": all modes match differences")
END SUBROUTINE check

END PROGRAM main
