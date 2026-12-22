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

SUBMODULE(InterpolationUtility) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE HexahedronInterpolationUtility, ONLY: GetTotalDOF_Hexahedron
USE HexahedronInterpolationUtility, ONLY: GetTotalInDOF_Hexahedron
USE HexahedronInterpolationUtility, ONLY: RefElemDomain_Hexahedron
USE LineInterpolationUtility, ONLY: GetTotalDOF_Line
USE LineInterpolationUtility, ONLY: GetTotalInDOF_Line
USE LineInterpolationUtility, ONLY: RefElemDomain_Line
USE PrismInterpolationUtility, ONLY: GetTotalDOF_Prism
USE PrismInterpolationUtility, ONLY: GetTotalInDOF_Prism
USE PyramidInterpolationUtility, ONLY: GetTotalDOF_Pyramid
USE PyramidInterpolationUtility, ONLY: GetTotalInDOF_Pyramid
USE QuadrangleInterpolationUtility, ONLY: GetTotalDOF_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: GetTotalInDOF_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: RefElemDomain_Quadrangle
USE ReferenceElement_Method, ONLY: ElementTopology
USE StringUtility, ONLY: UpperCase
USE TetrahedronInterpolationUtility, ONLY: GetTotalDOF_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: GetTotalInDOF_Tetrahedron
USE TriangleInterpolationUtility, ONLY: GetTotalDOF_Triangle
USE TriangleInterpolationUtility, ONLY: GetTotalInDOF_Triangle
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                         VandermondeMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE VandermondeMatrix_Real32
INTEGER(I4B) :: ii
! A negative order gives a matrix without columns.
IF (order .LT. 0_I4B) RETURN
ans(:, 1) = 1.0_REAL32
DO ii = 2, order + 1
  ans(:, ii) = x**(ii - 1)
END DO
END PROCEDURE VandermondeMatrix_Real32

!----------------------------------------------------------------------------
!                                                         VandermondeMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE VandermondeMatrix_Real64
INTEGER(I4B) :: ii
! A negative order gives a matrix without columns.
IF (order .LT. 0_I4B) RETURN
ans(:, 1) = 1.0_REAL64
DO ii = 2, order + 1
  ans(:, ii) = x**(ii - 1)
END DO
END PROCEDURE VandermondeMatrix_Real64

!----------------------------------------------------------------------------
!                                                               GetTotalDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalDOF1
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ans = 1
CASE (Line)
  ans = GetTotalDOF_Line(order=order, baseContinuity=baseContinuity, &
                         baseInterpolation=baseInterpolation)

CASE (Triangle)
  ans = GetTotalDOF_Triangle(order=order, baseContinuity=baseContinuity, &
                             baseInterpolation=baseInterpolation)

CASE (Quadrangle)
  ans = GetTotalDOF_Quadrangle(order=order, baseContinuity=baseContinuity, &
                               baseInterpolation=baseInterpolation)

CASE (Tetrahedron)
  ans = GetTotalDOF_Tetrahedron(order=order, baseContinuity=baseContinuity, &
                                baseInterpolation=baseInterpolation)
CASE (Hexahedron)
  ans = GetTotalDOF_Hexahedron(order=order, baseContinuity=baseContinuity, &
                               baseInterpolation=baseInterpolation)

CASE (Prism)
  ans = GetTotalDOF_Prism(order=order, baseContinuity=baseContinuity, &
                          baseInterpolation=baseInterpolation)

CASE (Pyramid)
  ans = GetTotalDOF_Pyramid(order=order, baseContinuity=baseContinuity, &
                            baseInterpolation=baseInterpolation)
CASE DEFAULT
  ans = math%minus_one_i
END SELECT

END PROCEDURE GetTotalDOF1

!----------------------------------------------------------------------------
!                                                             GetTotalInDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalInDOF1
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

! The element formulas hold only for order >= 1. Below that, a known
! element has no interior DOF, as the line routine already returns.
IF (order .LT. 1_I4B) THEN
  SELECT CASE (topo)
  CASE (Point, Line, Triangle, Quadrangle, Tetrahedron, Hexahedron, &
        Prism, Pyramid)
    ans = 0
  CASE DEFAULT
    ans = math%minus_one_i
  END SELECT
  RETURN
END IF

SELECT CASE (topo)
CASE (Point)
  ans = 0
CASE (Line)
  ans = GetTotalInDOF_Line(order=order, baseContinuity=baseContinuity, &
                           baseInterpolation=baseInterpolation)

CASE (Triangle)
  ans = GetTotalInDOF_Triangle(order=order, baseContinuity=baseContinuity, &
                               baseInterpolation=baseInterpolation)

CASE (Quadrangle)
  ans = GetTotalInDOF_Quadrangle(order=order, baseContinuity=baseContinuity, &
                                 baseInterpolation=baseInterpolation)

CASE (Tetrahedron)
  ans = GetTotalInDOF_Tetrahedron(order=order, &
                                  baseContinuity=baseContinuity, &
                                  baseInterpolation=baseInterpolation)
CASE (Hexahedron)
  ans = GetTotalInDOF_Hexahedron(order=order, baseContinuity=baseContinuity, &
                                 baseInterpolation=baseInterpolation)

CASE (Prism)
  ans = GetTotalInDOF_Prism(order=order, baseContinuity=baseContinuity, &
                            baseInterpolation=baseInterpolation)

CASE (Pyramid)
  ans = GetTotalInDOF_Pyramid(order=order, baseContinuity=baseContinuity, &
                              baseInterpolation=baseInterpolation)
CASE DEFAULT
  ans = math%minus_one_i
END SELECT

END PROCEDURE GetTotalInDOF1

!----------------------------------------------------------------------------
!                                                             RefElemDomain
!----------------------------------------------------------------------------

MODULE PROCEDURE RefElemDomain
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ans = ""

CASE (Line)
  ans = RefElemDomain_Line(baseContinuity, baseInterpol)

CASE (Triangle, Tetrahedron)
  ! RefElemDomain_Triangle and RefElemDomain_Tetrahedron read the names
  ! with different rules, so both use one rule here.
  ans = SimplexDomain(baseContinuity, baseInterpol, hierDomain="UNIT")

CASE (Quadrangle)
  ans = RefElemDomain_Quadrangle(baseContinuity, baseInterpol)

CASE (Hexahedron)
  ans = RefElemDomain_Hexahedron(baseContinuity, baseInterpol)

CASE (Prism)
  ! A prism keeps the biunit domain for hierarchical and orthogonal bases.
  ans = SimplexDomain(baseContinuity, baseInterpol, hierDomain="BIUNIT")

CASE (Pyramid)
  ! RefElemDomain_Pyramid is a stub that does not set its result, so it
  ! is not called here.
  ans = ""
  CALL ErrorMsg(msg="Reference domain of Pyramid is not "// &
                "implemented, returning an empty name", &
                file=__FILE__, routine="RefElemDomain()", &
                line=__LINE__, unitno=stderr)

CASE DEFAULT
  ans = ""
  CALL ErrorMsg(msg="Unknown element type, returning an empty name", &
                file=__FILE__, routine="RefElemDomain()", &
                line=__LINE__, unitno=stderr)
END SELECT

END PROCEDURE RefElemDomain

!----------------------------------------------------------------------------
!                                                             SimplexDomain
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Reference domain of a triangle, a tetrahedron or a prism
!
! The case of the names does not matter. The continuity must be `"H1"`.
! Only the first four letters of the family name are read:
!
! - `LAGR`, `SERE` and `HERM` (Lagrange, Serendipity, Hermit) give
!   `"UNIT"`.
! - `HIER`, `HEIR` and `ORTH` (Hierarchy, Orthogonal) give `hierDomain`.
!   Triangles and tetrahedra pass `"UNIT"`, prisms pass `"BIUNIT"`.
!
! Other names print an error and give an empty string.

FUNCTION SimplexDomain(baseContinuity, baseInterpol, hierDomain) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: baseContinuity
  !! continuity of the basis functions, only `"H1"` is supported
  CHARACTER(*), INTENT(IN) :: baseInterpol
  !! basis family, for example `"Lagrange"` or `"Hierarchical"`
  CHARACTER(*), INTENT(IN) :: hierDomain
  !! domain for hierarchical and orthogonal bases
  CHARACTER(:), ALLOCATABLE :: ans
  !! `"UNIT"`, `"BIUNIT"` or an empty string

  CHARACTER(4) :: key

  ans = ""

  IF (UpperCase(TRIM(ADJUSTL(baseContinuity))) .NE. "H1") THEN
    CALL ErrorMsg(msg="No case found for baseContinuity="// &
                  TRIM(baseContinuity)//", returning an empty name", &
                  file=__FILE__, routine="RefElemDomain()", &
                  line=__LINE__, unitno=stderr)
    RETURN
  END IF

  ! Names shorter than four letters are padded with blanks, so they do
  ! not match any case below.
  key = UpperCase(ADJUSTL(baseInterpol))

  SELECT CASE (key)
  CASE ("LAGR", "SERE", "HERM")
    ans = "UNIT"
  CASE ("HIER", "HEIR", "ORTH")
    ans = hierDomain
  CASE DEFAULT
    CALL ErrorMsg(msg="No case found for baseInterpol="// &
                  TRIM(baseInterpol)//", returning an empty name", &
                  file=__FILE__, routine="RefElemDomain()", &
                  line=__LINE__, unitno=stderr)
  END SELECT
END FUNCTION SimplexDomain

END SUBMODULE Methods
