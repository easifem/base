! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(RecursiveNodesUtility) Methods
USE ErrorHandling, ONLY: ErrorMsg

USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussChebyshev
USE GlobalData, ONLY: GaussChebyshevLobatto
USE GlobalData, ONLY: GaussJacobi
USE GlobalData, ONLY: GaussJacobiLobatto
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: GaussUltraspherical
USE GlobalData, ONLY: GaussUltrasphericalLobatto
USE GlobalData, ONLY: stderr

USE IntegerUtility, ONLY: GetMultiIndices_, Size

USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_

USE PushPopUtility, ONLY: Pop, Push

USE StringUtility, ONLY: UpperCase

IMPLICIT NONE

CHARACTER(2), PARAMETER :: unknownDomain = "  "
!! domain code of an unknown or too short domain name

CONTAINS

!----------------------------------------------------------------------------
!                                                                DomainCode
!----------------------------------------------------------------------------

!> Returns the two letter code of a domain name: "UN", "BI", "BA" or
! "EQ". Only the first two letters count, and case does not matter.
! An absent name gives "BA". An unknown or too short name gives
! `unknownDomain`.

PURE FUNCTION DomainCode(domain) RESULT(ans)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: domain
  !! domain name
  CHARACTER(2) :: ans
  !! domain code

  ans = "BA"
  IF (.NOT. PRESENT(domain)) RETURN

  ans = unknownDomain
  IF (LEN(domain) .LT. 2) RETURN

  ans = UpperCase(domain(1:2))

  SELECT CASE (ans)
  CASE ("UN", "BI", "BA", "EQ")
  CASE DEFAULT
    ans = unknownDomain
  END SELECT
END FUNCTION DomainCode

!----------------------------------------------------------------------------
!                                                             IsKnownDomain
!----------------------------------------------------------------------------

!> Returns true if `domain` is absent or a known domain name. Otherwise
! it prints an error and returns false.

FUNCTION IsKnownDomain(domain, routine) RESULT(ans)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: domain
  !! domain name
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  LOGICAL(LGT) :: ans
  !! true if the domain is known

  ans = DomainCode(domain) .NE. unknownDomain
  IF (ans) RETURN

  CALL ErrorMsg(msg="Unknown domain: '"//domain//"'. Use BARYCENTRIC, "// &
                "UNIT, BIUNIT or EQUILATERAL.", routine=routine, &
                unitno=stderr, line=__LINE__, file=__FILE__)
END FUNCTION IsKnownDomain

!----------------------------------------------------------------------------
!                                                             IsKnownIpType
!----------------------------------------------------------------------------

!> Returns true if `ipType` is a supported family of 1D points and the
! parameters it needs are present: `alpha` and `beta` for the Jacobi
! families, `lambda` for the ultraspherical families. Otherwise it
! prints an error and returns false.

FUNCTION IsKnownIpType(ipType, alpha, beta, lambda, routine) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ipType
  !! type of the 1D points
  REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
  !! Jacobi parameter
  REAL(DFP), OPTIONAL, INTENT(IN) :: beta
  !! Jacobi parameter
  REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
  !! ultraspherical parameter
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  LOGICAL(LGT) :: ans
  !! true if the points can be computed

  SELECT CASE (ipType)
  CASE (Equidistance, GaussLegendre, GaussLegendreLobatto, &
        GaussChebyshev, GaussChebyshevLobatto)
    ans = .TRUE.

  CASE (GaussJacobi, GaussJacobiLobatto)
    ans = PRESENT(alpha) .AND. PRESENT(beta)
    IF (ans) RETURN
    CALL ErrorMsg(msg="ipType GaussJacobi and GaussJacobiLobatto "// &
                  "need alpha and beta.", routine=routine, &
                  unitno=stderr, line=__LINE__, file=__FILE__)

  CASE (GaussUltraspherical, GaussUltrasphericalLobatto)
    ans = PRESENT(lambda)
    IF (ans) RETURN
    CALL ErrorMsg(msg="ipType GaussUltraspherical and "// &
                  "GaussUltrasphericalLobatto need lambda.", &
                  routine=routine, unitno=stderr, line=__LINE__, &
                  file=__FILE__)

  CASE DEFAULT
    ans = .FALSE.
    CALL ErrorMsg(msg="Unsupported ipType. Use Equidistance, "// &
                  "GaussLegendre(Lobatto), GaussChebyshev(Lobatto), "// &
                  "GaussJacobi(Lobatto) or GaussUltraspherical(Lobatto).", &
                  routine=routine, unitno=stderr, line=__LINE__, &
                  file=__FILE__)
  END SELECT
END FUNCTION IsKnownIpType

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

PURE FUNCTION NumberofRows(d, domain) RESULT(nrow)
  INTEGER(I4B), INTENT(IN) :: d
  !! dimension of the simplex
  CHARACTER(LEN=*), INTENT(IN), OPTIONAL :: domain
  !! domain name
  INTEGER(I4B) :: nrow
  !! number of rows of the nodes in `domain`

  IF (DomainCode(domain) .EQ. "BA") THEN
    nrow = d + 1
  ELSE
    nrow = d
  END IF
END FUNCTION NumberofRows

!----------------------------------------------------------------------------
!                                               RecursiveNode1D
!----------------------------------------------------------------------------

MODULE PROCEDURE RecursiveNode1D
INTEGER(I4B) :: nrow, ncol

IF (.NOT. IsKnownDomain(domain, "RecursiveNode1D()")) THEN
  ALLOCATE (ans(0, 0))
  RETURN
END IF

IF (.NOT. IsKnownIpType(ipType, alpha, beta, lambda, &
                        "RecursiveNode1D()")) THEN
  ALLOCATE (ans(0, 0))
  RETURN
END IF

nrow = NumberofRows(d=1_I4B, domain=domain)
ncol = SIZE(n=order, d=1_I4B)

ALLOCATE (ans(nrow, ncol))

CALL RecursiveNode1D_(order=order, ipType=ipType, ans=ans, nrow=nrow, &
              ncol=ncol, alpha=alpha, beta=beta, lambda=lambda, domain=domain)

END PROCEDURE RecursiveNode1D

!----------------------------------------------------------------------------
!                                                            RecursiveNode1D
!----------------------------------------------------------------------------

MODULE PROCEDURE RecursiveNode1D_
INTEGER(I4B), PARAMETER :: d = 1_I4B
INTEGER(I4B) :: jj, tsize, i1, i2, aint, bint
REAL(DFP) :: avar, xij(2, 1)
CHARACTER(2) :: mydomain

INTEGER(I4B), ALLOCATABLE :: indices(:, :)
REAL(DFP), ALLOCATABLE :: x(:)

IF (.NOT. IsKnownDomain(domain, "RecursiveNode1D_()")) THEN
  nrow = 0
  ncol = 0
  RETURN
END IF

IF (.NOT. IsKnownIpType(ipType, alpha, beta, lambda, &
                        "RecursiveNode1D_()")) THEN
  nrow = 0
  ncol = 0
  RETURN
END IF

mydomain = DomainCode(domain)

! The work array grows with order, so there is no upper limit.
ALLOCATE (x(order + 1))

xij(1, 1) = 0.0_DFP
xij(2, 1) = 1.0_DFP

CALL InterpolationPoint_Line_(order=order, ipType=ipType, xij=xij(:, 1), &
          ans=x, layout="INCREASING", alpha=alpha, beta=beta, lambda=lambda, &
                              tsize=tsize)

nrow = d + 1
ncol = SIZE(n=order, d=d)

ALLOCATE (indices(nrow, ncol))

CALL GetMultiIndices_(n=order, d=d, ans=indices, nrow=nrow, ncol=ncol)

SELECT CASE (mydomain)
CASE ("BA")
  DO jj = 1, ncol
    i1 = indices(1, jj) + 1
    i2 = indices(2, jj) + 1

    avar = x(i1) + x(i2)

    ans(1, jj) = x(i1) / avar
    ans(2, jj) = x(i2) / avar
  END DO

CASE default
  nrow = nrow - 1

  DO jj = 1, ncol
    i1 = indices(1, jj) + 1
    i2 = indices(2, jj) + 1

    avar = x(i1) + x(i2)

    xij(1, 1) = x(i1) / avar
    xij(2, 1) = x(i2) / avar

    CALL Coord_Map_(x=xij, from="BARYCENTRIC", to=mydomain, &
                    ans=ans(:, jj:), nrow=aint, ncol=bint)
  END DO

END SELECT

DEALLOCATE (indices, x)

END PROCEDURE RecursiveNode1D_

!----------------------------------------------------------------------------
!                                               RecursiveNode2D
!----------------------------------------------------------------------------

MODULE PROCEDURE RecursiveNode2D
INTEGER(I4B) :: nrow, ncol
IF (.NOT. IsKnownDomain(domain, "RecursiveNode2D()")) THEN
  ALLOCATE (ans(0, 0))
  RETURN
END IF
IF (.NOT. IsKnownIpType(ipType, alpha, beta, lambda, &
                        "RecursiveNode2D()")) THEN
  ALLOCATE (ans(0, 0))
  RETURN
END IF
nrow = NumberofRows(d=2_I4B, domain=domain)
ncol = SIZE(n=order, d=2_I4B)
ALLOCATE (ans(nrow, ncol))
CALL RecursiveNode2D_(order=order, iptype=iptype, ans=ans, nrow=nrow, &
              ncol=ncol, domain=domain, alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE RecursiveNode2D

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE RecursiveNode2D_
INTEGER(I4B), PARAMETER :: d = 2_I4B, dp1 = 3_I4B

INTEGER(I4B) :: aindx(dp1), indx(d), aint, bint, jj, ii

REAL(DFP) :: xi, xt, b(dp1), bs(d), xij(dp1, 1)

INTEGER(I4B), ALLOCATABLE :: indices(:, :)
REAL(DFP), ALLOCATABLE :: Xn(:), BX(:, :, :), bxn(:, :)

CHARACTER(2) :: mydomain

IF (.NOT. IsKnownDomain(domain, "RecursiveNode2D_()")) THEN
  nrow = 0
  ncol = 0
  RETURN
END IF

IF (.NOT. IsKnownIpType(ipType, alpha, beta, lambda, &
                        "RecursiveNode2D_()")) THEN
  nrow = 0
  ncol = 0
  RETURN
END IF

mydomain = DomainCode(domain)

nrow = d + 1
ncol = SIZE(n=order, d=d)
ALLOCATE (indices(nrow, ncol))

! The work arrays grow with order, so there is no upper limit.
ALLOCATE (Xn(order + 1), BX(d, order + 1, order + 1), bxn(d, order + 1))

CALL BarycentericNodeFamily1D(order=order, ipType=ipType, ans=BX, &
                              Xn=Xn, alpha=alpha, beta=beta, lambda=lambda, &
                              indices=indices, bxn=bxn)

CALL GetMultiIndices_(n=order, d=d, ans=indices, nrow=nrow, ncol=ncol)

IF (mydomain .NE. "BA") nrow = d

DO jj = 1, ncol
  aindx = indices(:, jj)

  xt = 0.0_DFP
  xij = 0.0_DFP

  DO ii = 1, d + 1
    indx = Pop(aindx, ii)
    bs = BX(:, indx(1) + 1, indx(2) + 1)
    b = Push(vec=bs, VALUE=0.0_DFP, pos=ii)
    xi = Xn(SUM(indx) + 1)
    xt = xt + xi
    xij(:, 1) = xij(:, 1) + xi * b
  END DO

  xij = xij / xt

  CALL Coord_Map_(x=xij, from="BARYCENTRIC", to=mydomain, &
                  ans=ans(:, jj:), nrow=aint, ncol=bint)

END DO

DEALLOCATE (indices, Xn, BX, bxn)
END PROCEDURE RecursiveNode2D_

!----------------------------------------------------------------------------
!                                                          RecursiveNode3D
!----------------------------------------------------------------------------

MODULE PROCEDURE RecursiveNode3D
INTEGER(I4B) :: nrow, ncol
IF (.NOT. IsKnownDomain(domain, "RecursiveNode3D()")) THEN
  ALLOCATE (ans(0, 0))
  RETURN
END IF
IF (.NOT. IsKnownIpType(ipType, alpha, beta, lambda, &
                        "RecursiveNode3D()")) THEN
  ALLOCATE (ans(0, 0))
  RETURN
END IF
nrow = NumberofRows(d=3_I4B, domain=domain)
ncol = SIZE(n=order, d=3_I4B)
ALLOCATE (ans(nrow, ncol))
CALL RecursiveNode3D_(order=order, iptype=iptype, ans=ans, nrow=nrow, &
              ncol=ncol, domain=domain, alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE RecursiveNode3D

!----------------------------------------------------------------------------
!                                                           RecursiveNode3D_
!----------------------------------------------------------------------------

MODULE PROCEDURE RecursiveNode3D_
INTEGER(I4B), PARAMETER :: d = 3_I4B, dp1 = 4_I4B

INTEGER(I4B) :: jj, ii, aint, bint, aindx(dp1), indx(d)

REAL(DFP) :: xi, xt, b(dp1), bs(d), xij(dp1, 1)

INTEGER(I4B), ALLOCATABLE :: indices(:, :)
REAL(DFP), ALLOCATABLE :: bxn(:, :), xn(:), bx(:, :, :, :)

CHARACTER(2) :: mydomain

IF (.NOT. IsKnownDomain(domain, "RecursiveNode3D_()")) THEN
  nrow = 0
  ncol = 0
  RETURN
END IF

IF (.NOT. IsKnownIpType(ipType, alpha, beta, lambda, &
                        "RecursiveNode3D_()")) THEN
  nrow = 0
  ncol = 0
  RETURN
END IF

mydomain = DomainCode(domain)

nrow = d + 1
ncol = SIZE(n=order, d=d)
ALLOCATE (indices(nrow, ncol), bxn(d, ncol))

! The work arrays grow with order, so there is no upper limit.
ALLOCATE (xn(order + 1), bx(d, order + 1, order + 1, order + 1))

CALL BarycentericNodeFamily2D(order=order, ipType=ipType, ans=bx, Xn=Xn, &
              alpha=alpha, beta=beta, lambda=lambda, indices=indices, bxn=bxn)

CALL GetMultiIndices_(n=order, d=d, ans=indices, nrow=nrow, ncol=ncol)

IF (mydomain .NE. "BA") nrow = d

DO jj = 1, ncol

  aindx = indices(:, jj)
  xt = 0.0_DFP
  xij = 0.0_DFP

  DO ii = 1, dp1

    indx = Pop(aindx, ii)
    bs = bx(:, indx(1) + 1, indx(2) + 1, indx(3) + 1)
    b = Push(vec=bs, VALUE=0.0_DFP, pos=ii)
    xi = xn(SUM(indx) + 1)
    xt = xt + xi
    xij(:, 1) = xij(:, 1) + xi * b

  END DO

  xij = xij / xt

  CALL Coord_Map_(x=xij, from="BARYCENTRIC", to=mydomain, &
                  ans=ans(:, jj:), nrow=aint, ncol=bint)

END DO

DEALLOCATE (indices, bxn, xn, bx)

END PROCEDURE RecursiveNode3D_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE BarycentericNodeFamily1D(order, ipType, ans, Xn, indices, bxn, &
                                    alpha, beta, lambda)
  INTEGER(I4B), INTENT(IN) :: order
  INTEGER(I4B), INTENT(IN) :: ipType
  REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
  !! ans(2, order + 1, order + 1)
  REAL(DFP), INTENT(INOUT) :: Xn(:)
  !! Xn(order + 1)
  INTEGER(I4B), INTENT(INOUT) :: indices(:, :)
  !!
  REAL(DFP), INTENT(INOUT) :: bxn(:, :)
  !!
  REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
  !! Jacobi polynomial parameter
  REAL(DFP), OPTIONAL, INTENT(IN) :: beta
  !! Jacobi polynomial parameter
  REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
  !! Ultraspherical polynomial parameter

  INTEGER(I4B), PARAMETER :: d = 1_I4B, dp1 = 2_I4B
  INTEGER(I4B) :: ii, jj, nrow, ncol

  DO ii = 0, order
    ! indices = GetMultiIndices(n=ii, d=d)
    CALL GetMultiIndices_(n=ii, d=d, ans=indices, nrow=nrow, ncol=ncol)

    CALL RecursiveNode1D_(order=ii, ipType=ipType, ans=bxn, nrow=nrow, &
                          ncol=ncol, alpha=alpha, beta=beta, lambda=lambda)

    DO jj = 1, ii + 1
      ans(1:dp1, indices(1, jj) + 1, indices(2, jj) + 1) = bxn(1:dp1, jj)
    END DO

  END DO

  Xn(1:order + 1) = bxn(1, 1:order + 1)

END SUBROUTINE BarycentericNodeFamily1D

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE BarycentericNodeFamily2D(order, ipType, ans, Xn, alpha, beta, &
                                    lambda, indices, bxn)

  INTEGER(I4B), INTENT(IN) :: order
  INTEGER(I4B), INTENT(IN) :: ipType
  REAL(DFP), INTENT(inout) :: ans(:, :, :, :)
  !! ans(3, order + 1, order + 1, order + 1)
  REAL(DFP), INTENT(OUT) :: xn(:)
  !! Xn(order + 1)
  INTEGER(I4B), INTENT(INOUT) :: indices(:, :)
  !!
  REAL(DFP), INTENT(INOUT) :: bxn(:, :)
  !!
  REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
  !! Jacobi polynomial parameter
  REAL(DFP), OPTIONAL, INTENT(IN) :: beta
  !! Jacobi polynomial parameter
  REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
  !! Ultraspherical polynomial parameter

  !! Internal varible

  INTEGER(I4B), PARAMETER :: d = 2_I4B
  INTEGER(I4B) :: ii, jj, nrow, ncol

  DO ii = 0, order
    CALL GetMultiIndices_(n=ii, d=d, ans=indices, nrow=nrow, ncol=ncol)

    CALL RecursiveNode2D_(order=ii, ipType=ipType, alpha=alpha, &
                      beta=beta, lambda=lambda, ans=bxn, nrow=nrow, ncol=ncol)

    DO jj = 1, ncol
      ans(1:3, indices(1, jj) + 1, indices(2, jj) + 1, indices(3, jj) + 1) = &
        bxn(1:3, jj)
    END DO

  END DO

  ! The weights are the first barycentric coordinate of the 1D recursive
  ! nodes, xn(k) = x(k) / (x(k) + x(order + 2 - k)), as in
  ! BarycentericNodeFamily1D. So triangles and tetrahedra use one
  ! definition, also for asymmetric families (GaussJacobi, alpha /= beta).
  ! bxn has 3 rows and at least order + 1 columns.
  CALL RecursiveNode1D_(order=order, ipType=ipType, ans=bxn, nrow=nrow, &
                        ncol=ncol, alpha=alpha, beta=beta, lambda=lambda)

  xn(1:order + 1) = bxn(1, 1:order + 1)

END SUBROUTINE BarycentericNodeFamily2D

!----------------------------------------------------------------------------
!                                                          Unit2Equilateral
!----------------------------------------------------------------------------

MODULE PROCEDURE Unit2Equilateral
INTEGER(I4B) :: ii

IF (d .GT. 1_I4B) THEN
  ! Move the top vertex over the centroid
  DO ii = 1, d - 1
    x(ii, :) = x(ii, :) + x(d, :) / d
  END DO
  ! Make the projection onto the lesser dimensions equilateral
  CALL Unit2Equilateral(d - 1, x(1:d - 1, :))
  ! scale the vertical dimension
  x(d, :) = x(d, :) * SQRT((d + 1.0_DFP) / (2.0_DFP * d))
END IF
END PROCEDURE Unit2Equilateral

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Equilateral2Unit
INTEGER(I4B) :: ii

IF (d .GT. 1_I4B) THEN
  x(d, :) = x(d, :) / SQRT((d + 1.0_DFP) / (2.0_DFP * d))
  CALL Equilateral2Unit(d=d - 1, x=x(1:d - 1, :))
  DO ii = 1, d - 1
    x(ii, :) = x(ii, :) - x(d, :) / d
  END DO
END IF
END PROCEDURE Equilateral2Unit

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE ToUnit
INTEGER(I4B) :: nrow, ncol
CHARACTER(2) :: mydomain
mydomain = DomainCode(domain)
IF (mydomain .EQ. unknownDomain) THEN
  ALLOCATE (ans(0, 0))
  RETURN
END IF
nrow = SIZE(x, 1)
ncol = SIZE(x, 2)
IF (mydomain .EQ. "BA") nrow = nrow - 1
ALLOCATE (ans(nrow, ncol))
CALL ToUnit_(x=x, domain=mydomain, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE ToUnit

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE ToUnit_
nrow = SIZE(x, 1)
ncol = SIZE(x, 2)

SELECT CASE (DomainCode(domain))
CASE ("UN")
  ans(1:nrow, 1:ncol) = x

CASE ("BI")
  ans(1:nrow, 1:ncol) = 0.5_DFP * (x + 1.0_DFP)

CASE ("BA")
  nrow = nrow - 1
  ans(1:nrow, 1:ncol) = x(1:nrow, :)

CASE ("EQ")
  ans(1:nrow, 1:ncol) = x

  ans(1:nrow, 1:ncol) = ans(1:nrow, 1:ncol) * 0.5_DFP

  ! Pass only the active part, so other columns of ans stay unchanged.
  CALL Equilateral2Unit(d=nrow, x=ans(1:nrow, 1:ncol))

  ans(1:nrow, 1:ncol) = ans(1:nrow, 1:ncol) + 1.0_DFP / &
                        (REAL(nrow, kind=dfp) + 1.0_DFP)

CASE DEFAULT
  ! Unknown domain: nothing is written. PURE, so no message.
  nrow = 0
  ncol = 0

END SELECT
END PROCEDURE ToUnit_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnit
INTEGER(I4B) :: nrow, ncol
CHARACTER(2) :: mydomain
mydomain = DomainCode(domain)
IF (mydomain .EQ. unknownDomain) THEN
  ALLOCATE (ans(0, 0))
  RETURN
END IF
nrow = SIZE(x, 1)
ncol = SIZE(x, 2)
IF (mydomain .EQ. "BA") nrow = nrow + 1
ALLOCATE (ans(nrow, ncol))
CALL FromUnit_(x=x, domain=mydomain, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE FromUnit

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnit_
IF (DomainCode(domain) .EQ. unknownDomain) THEN
  ! Unknown domain: nothing is written. PURE, so no message.
  nrow = 0
  ncol = 0
  RETURN
END IF

nrow = SIZE(x, 1)
ncol = SIZE(x, 2)
ans(1:nrow, 1:ncol) = x
CALL FromUnitInPlace(domain=domain, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE FromUnit_

!----------------------------------------------------------------------------
!                                                           FromUnitInPlace
!----------------------------------------------------------------------------

!> Converts the unit coordinates in `ans(1:nrow, 1:ncol)` to `domain`,
! in place. On exit `nrow` and `ncol` give the block that holds the
! result. For `"BARYCENTRIC"` `nrow` grows by one, so `ans` needs one
! more row. For an unknown domain `nrow` and `ncol` become 0.
!
! Working in place lets Coord_Map_ convert without passing the same
! array as `x` and `ans` of FromUnit_.

PURE SUBROUTINE FromUnitInPlace(domain, ans, nrow, ncol)
  CHARACTER(*), INTENT(IN) :: domain
  !! domain of the result
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! on entry unit coordinates, on exit coordinates in `domain`
  INTEGER(I4B), INTENT(INOUT) :: nrow, ncol
  !! on entry the size of the unit block, on exit of the result

  SELECT CASE (DomainCode(domain))
  CASE ("UN")

  CASE ("BI")
    ans(1:nrow, 1:ncol) = 2.0_DFP * ans(1:nrow, 1:ncol) - 1.0_DFP

  CASE ("BA")
    ans(nrow + 1, 1:ncol) = 1.0_DFP - SUM(ans(1:nrow, 1:ncol), dim=1)
    nrow = nrow + 1

  CASE ("EQ")
    ans(1:nrow, 1:ncol) = ans(1:nrow, 1:ncol) - &
                          1.0_DFP / (REAL(nrow, kind=DFP) + 1.0_DFP)

    ! Pass only the active part, so other columns of ans stay unchanged.
    CALL Unit2Equilateral(d=nrow, x=ans(1:nrow, 1:ncol))

    ans(1:nrow, 1:ncol) = ans(1:nrow, 1:ncol) * 2.0_DFP

  CASE DEFAULT
    nrow = 0
    ncol = 0

  END SELECT
END SUBROUTINE FromUnitInPlace

!----------------------------------------------------------------------------
!                                                                 Coord_Map
!----------------------------------------------------------------------------

MODULE PROCEDURE Coord_Map
ans = FromUnit(x=(ToUnit(x=x, domain=from)), domain=to)
END PROCEDURE Coord_Map

!----------------------------------------------------------------------------
!                                                                 Coord_Map
!----------------------------------------------------------------------------

MODULE PROCEDURE Coord_Map_
! Convert to unit coordinates in ans, then to `to` in place. This avoids
! passing ans as both x and ans of FromUnit_.
CALL ToUnit_(x=x, domain=from, ans=ans, nrow=nrow, ncol=ncol)
! Unknown `from`: ToUnit_ wrote nothing and set nrow = ncol = 0
IF (DomainCode(from) .EQ. unknownDomain) RETURN
CALL FromUnitInPlace(domain=to, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE Coord_Map_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
