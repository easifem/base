! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Implementation of the methods of InteriorPenaltyUtility

SUBMODULE(InteriorPenaltyUtility) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInteriorPenaltyOpt
#ifdef DEBUG_VER
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
#endif
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                         MethodNameToInteger
!----------------------------------------------------------------------------

MODULE PROCEDURE MethodNameToInteger
SELECT CASE (UpperCase(TRIM(name)))
CASE ("SIPG")
  ans = TypeInteriorPenaltyOpt%sipgMethod
CASE ("IIPG")
  ans = TypeInteriorPenaltyOpt%iipgMethod
CASE ("NIPG")
  ans = TypeInteriorPenaltyOpt%nipgMethod
CASE DEFAULT
  ans = TypeInteriorPenaltyOpt%unknownMethod
END SELECT
END PROCEDURE MethodNameToInteger

!----------------------------------------------------------------------------
!                                                        PenaltyNameToInteger
!----------------------------------------------------------------------------

MODULE PROCEDURE PenaltyNameToInteger
SELECT CASE (UpperCase(TRIM(name)))
CASE ("ELEMENTMEASURE")
  ans = TypeInteriorPenaltyOpt%elementMeasurePenalty
CASE ("HP")
  ans = TypeInteriorPenaltyOpt%meshSizeOrderPenalty
CASE ("CLASSICAL")
  ans = TypeInteriorPenaltyOpt%classicalPenalty
CASE DEFAULT
  ans = TypeInteriorPenaltyOpt%unknownMethod
END SELECT
END PROCEDURE PenaltyNameToInteger

!----------------------------------------------------------------------------
!                                                                  IpgEpsilon
!----------------------------------------------------------------------------

MODULE PROCEDURE IpgEpsilon
SELECT CASE (method)
CASE (TypeInteriorPenaltyOpt%sipgMethod)
  ans = math%minus_one
CASE (TypeInteriorPenaltyOpt%iipgMethod)
  ans = math%zero
CASE (TypeInteriorPenaltyOpt%nipgMethod)
  ans = math%one
CASE DEFAULT
  ans = math%zero
#ifdef DEBUG_VER
  CALL ErrorMsg(msg="unknown interior penalty method", &
                routine="IpgEpsilon()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  ERROR STOP "unknown interior penalty method"
#endif
END SELECT
END PROCEDURE IpgEpsilon

!----------------------------------------------------------------------------
!                                                               TraceConstant
!----------------------------------------------------------------------------

MODULE PROCEDURE TraceConstant
REAL(DFP) :: p

#ifdef DEBUG_VER
IF (order .LT. 1) THEN
  CALL ErrorMsg(msg="order should be at least one", &
                routine="TraceConstant()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  ERROR STOP "order should be at least one"
END IF
#endif

p = REAL(order, DFP)

SELECT CASE (elemTopo)
CASE (TypeElemNameOpt%line, TypeElemNameOpt%quadrangle, &
      TypeElemNameOpt%hexahedron)
  ans = p**2

CASE (TypeElemNameOpt%triangle)
  ans = p * (p + 1.0_DFP) / 2.0_DFP

CASE (TypeElemNameOpt%tetrahedron)
  ans = p * (p + 2.0_DFP) / 3.0_DFP

CASE DEFAULT
  ans = math%zero
#ifdef DEBUG_VER
  CALL ErrorMsg(msg="no constant for this element topology", &
                routine="TraceConstant()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  ERROR STOP "no constant for this element topology"
#endif
END SELECT
END PROCEDURE TraceConstant

!----------------------------------------------------------------------------
!                                                                FaceConstant
!----------------------------------------------------------------------------

MODULE PROCEDURE FaceConstant
SELECT CASE (elemTopo)
CASE (TypeElemNameOpt%line, TypeElemNameOpt%quadrangle, &
      TypeElemNameOpt%hexahedron)
  ! Only two faces share the derivative in one direction
  ans = 2.0_DFP

CASE (TypeElemNameOpt%triangle)
  ans = 3.0_DFP

CASE (TypeElemNameOpt%tetrahedron)
  ans = 4.0_DFP

CASE DEFAULT
  ans = math%zero
#ifdef DEBUG_VER
  CALL ErrorMsg(msg="no constant for this element topology", &
                routine="FaceConstant()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  ERROR STOP "no constant for this element topology"
#endif
END SELECT
END PROCEDURE FaceConstant

!----------------------------------------------------------------------------
!                                                 PenaltyParamOnDirichletFace
!----------------------------------------------------------------------------

MODULE PROCEDURE PenaltyParamOnDirichletFace
REAL(DFP) :: h

#ifdef DEBUG_VER
IF (order .LT. 1) THEN
  CALL ErrorMsg(msg="order should be at least one", &
                routine="PenaltyParamOnDirichletFace()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  ERROR STOP "order should be at least one"
END IF
#endif

SELECT CASE (penaltyMethod)
CASE (TypeInteriorPenaltyOpt%elementMeasurePenalty)
  ans = penaltyFactor * FaceConstant(elemTopo=elemTopo, order=order) * &
        TraceConstant(elemTopo=elemTopo, order=order) * diffCoeff * &
        faceMeasure / cellMeasure

CASE (TypeInteriorPenaltyOpt%meshSizeOrderPenalty)
  h = FaceSize(elemTopo, faceMeasure, cellMeasure)
  ans = penaltyFactor * diffCoeff * REAL(order, DFP)**2 / h

CASE (TypeInteriorPenaltyOpt%classicalPenalty)
  h = FaceSize(elemTopo, faceMeasure, cellMeasure)
  ans = penaltyFactor / h

CASE DEFAULT
  ans = math%zero
#ifdef DEBUG_VER
  CALL ErrorMsg(msg="unknown penalty method", &
                routine="PenaltyParamOnDirichletFace()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  ERROR STOP "unknown penalty method"
#endif
END SELECT
END PROCEDURE PenaltyParamOnDirichletFace

!----------------------------------------------------------------------------
!                                                  PenaltyParamOnInternalFace
!----------------------------------------------------------------------------

MODULE PROCEDURE PenaltyParamOnInternalFace
REAL(DFP) :: masterAlpha, slaveAlpha

masterAlpha = PenaltyParamOnDirichletFace( &
              penaltyMethod=penaltyMethod, penaltyFactor=penaltyFactor, &
              elemTopo=masterElemTopo, order=masterOrder, &
              diffCoeff=masterDiffCoeff, faceMeasure=faceMeasure, &
              cellMeasure=masterCellMeasure)

slaveAlpha = PenaltyParamOnDirichletFace( &
             penaltyMethod=penaltyMethod, penaltyFactor=penaltyFactor, &
             elemTopo=slaveElemTopo, order=slaveOrder, &
             diffCoeff=slaveDiffCoeff, faceMeasure=faceMeasure, &
             cellMeasure=slaveCellMeasure)

SELECT CASE (penaltyMethod)
CASE (TypeInteriorPenaltyOpt%elementMeasurePenalty)
  ans = 0.25_DFP * (masterAlpha + slaveAlpha)
CASE DEFAULT
  ans = math%half * (masterAlpha + slaveAlpha)
END SELECT
END PROCEDURE PenaltyParamOnInternalFace

!----------------------------------------------------------------------------
!                                                                    FaceSize
!----------------------------------------------------------------------------

! Returns the cell length in 1D, the face length in 2D, and the square root
! of the face area in 3D.

PURE FUNCTION FaceSize(elemTopo, faceMeasure, cellMeasure) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elemTopo
  !! topology of the cell
  REAL(DFP), INTENT(IN) :: faceMeasure
  !! measure of the face
  REAL(DFP), INTENT(IN) :: cellMeasure
  !! measure of the cell
  REAL(DFP) :: ans
  !! size of the face

  SELECT CASE (elemTopo)
  CASE (TypeElemNameOpt%line)
    ans = cellMeasure
  CASE (TypeElemNameOpt%triangle, TypeElemNameOpt%quadrangle)
    ans = faceMeasure
  CASE DEFAULT
    ans = SQRT(faceMeasure)
  END SELECT
END FUNCTION FaceSize

END SUBMODULE Methods
