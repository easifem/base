!> author: Vikas Sharma, Ph.D.
! date: 2026-12-22
! summary: QuadraturePoint_Line_ maps the points to a segment in 1D, 2D
! and 3D.
!
! The routine must not overwrite the biunit points while it maps them.
! Each mapped point is compared with x1 + (1 + xi) / 2 * (x2 - x1), where
! xi is the point of the same rule on [-1, 1].

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LineInterpolationUtility, ONLY: QuadraturePoint_Line_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! End points of the segment, no component is the same or symmetric
REAL(DFP), PARAMETER :: xij(3, 2) = RESHAPE([ &
                        1.0_DFP, -2.0_DFP, 0.5_DFP, &
                        4.0_DFP, 3.0_DFP, 7.0_DFP], [3, 2])
! The first component is constant, so it cannot give xi back
REAL(DFP), PARAMETER :: vertical(2, 2) = RESHAPE([ &
                        5.0_DFP, 0.0_DFP, 5.0_DFP, 2.0_DFP], [2, 2])

! Test 1: a segment in 1D, 2D and 3D
CALL Check(xij(1:1, :), qpopt%GaussLegendre, "INCREASING", "1D Gauss")
CALL Check(xij(1:2, :), qpopt%GaussLegendre, "INCREASING", "2D Gauss")
CALL Check(xij(1:3, :), qpopt%GaussLegendre, "INCREASING", "3D Gauss")

! Test 2: the end points come first
CALL Check(xij(1:2, :), qpopt%GaussLegendreLobatto, "VEFC", &
           "2D Lobatto VEFC")
CALL Check(xij(1:3, :), qpopt%GaussLegendreLobatto, "VEFC", &
           "3D Lobatto VEFC")

! Test 3: a segment along the second axis
CALL Check(vertical, qpopt%GaussLegendre, "INCREASING", "vertical Gauss")

CONTAINS

SUBROUTINE Check(xij, quadType, layout, aname)
  REAL(DFP), INTENT(IN) :: xij(:, :)
  !! end points of the segment
  INTEGER(I4B), INTENT(IN) :: quadType
  !! quadrature type
  CHARACTER(*), INTENT(IN) :: layout
  !! order of the points
  CHARACTER(*), INTENT(IN) :: aname
  !! name of the case, for the messages

  INTEGER(I4B), PARAMETER :: maxNips = 9
  REAL(DFP) :: ref(2, maxNips), ans(4, maxNips), want(3), half, &
               errPoint, errWeight
  INTEGER(I4B) :: nsd, n, ip, nrow, ncol
  LOGICAL(LGT) :: isok

  nsd = SIZE(xij, 1)
  half = 0.5_DFP * NORM2(xij(:, 2) - xij(:, 1))
  isok = .TRUE.
  errPoint = 0.0_DFP
  errWeight = 0.0_DFP

  DO n = 2, maxNips
    CALL QuadraturePoint_Line_(nips=[n], quadType=quadType, &
                               layout=layout, ans=ref, nrow=nrow, ncol=ncol)
    ans = 0.0_DFP
    CALL QuadraturePoint_Line_(nips=[n], quadType=quadType, &
                               layout=layout, xij=xij, ans=ans, nrow=nrow, &
                               ncol=ncol)
    isok = isok .AND. (nrow .EQ. nsd + 1) .AND. (ncol .EQ. n)

    DO ip = 1, n
      want(1:nsd) = xij(:, 1) + 0.5_DFP * (1.0_DFP + ref(1, ip)) &
                    * (xij(:, 2) - xij(:, 1))
      errPoint = MAX(errPoint, MAXVAL(ABS(ans(1:nsd, ip) - want(1:nsd))))
      errWeight = MAX(errWeight, ABS(ans(nsd + 1, ip) - half * ref(2, ip)))
    END DO
  END DO

  CALL OK(isok, aname//": size of the result")
  CALL OK(errPoint .LT. tol, aname//": points on the segment, error = " &
          //ToString(errPoint))
  CALL OK(errWeight .LT. tol, aname//": weights, error = " &
          //ToString(errWeight))
END SUBROUTINE Check

END PROGRAM main
