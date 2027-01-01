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
! summary: Penalty parameter of interior penalty methods
!
! This module converts the names of the interior penalty options to codes.
! It also computes the penalty parameter on a face.
! The codes are in `TypeInteriorPenaltyOpt` of `BaseType`.

MODULE InteriorPenaltyUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: FaceConstant
PUBLIC :: IpgEpsilon
PUBLIC :: MethodNameToInteger
PUBLIC :: PenaltyNameToInteger
PUBLIC :: PenaltyParamOnDirichletFace
PUBLIC :: PenaltyParamOnInternalFace
PUBLIC :: TraceConstant

!----------------------------------------------------------------------------
!                                                 MethodNameToInteger@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Convert the name of an interior penalty method to its code
!
! The names are `SIPG`, `IIPG` and `NIPG`. The case does not matter.
! The result is `TypeInteriorPenaltyOpt%unknownMethod` for any other name.
!
! Returns:
!   ans : INTEGER(I4B) - code of the method
!
! Examples
!
! - [test 1](|base|InteriorPenaltyUtility/examples/MethodNameToInteger_test_1.F90)
!
! See also: [[PenaltyNameToInteger]], [[IpgEpsilon]]

INTERFACE
  MODULE FUNCTION MethodNameToInteger(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the method
    INTEGER(I4B) :: ans
    !! code of the method
  END FUNCTION MethodNameToInteger
END INTERFACE

!----------------------------------------------------------------------------
!                                                PenaltyNameToInteger@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Convert the name of a penalty method to its code
!
! The names are `ElementMeasure`, `HP` and `Classical`.
! The case does not matter.
! The result is `TypeInteriorPenaltyOpt%unknownMethod` for any other name.
!
! Returns:
!   ans : INTEGER(I4B) - code of the penalty method
!
! Examples
!
! - [test 1](|base|InteriorPenaltyUtility/examples/PenaltyNameToInteger_test_1.F90)
!
! See also: [[MethodNameToInteger]], [[PenaltyParamOnDirichletFace]]

INTERFACE
  MODULE FUNCTION PenaltyNameToInteger(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the penalty method
    INTEGER(I4B) :: ans
    !! code of the penalty method
  END FUNCTION PenaltyNameToInteger
END INTERFACE

!----------------------------------------------------------------------------
!                                                          IpgEpsilon@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Get the value of epsilon of an interior penalty method
!
! Epsilon is -1 for SIPG, 0 for IIPG and 1 for NIPG.
! `method` must be one of these three codes.
! The debug build stops with an error message for any other input.
!
! Returns:
!   ans : REAL(DFP) - epsilon
!
! Examples
!
! - [test 1](|base|InteriorPenaltyUtility/examples/IpgEpsilon_test_1.F90)
!
! See also: [[MethodNameToInteger]]

INTERFACE
  MODULE FUNCTION IpgEpsilon(method) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: method
    !! code of the method, for example `TypeInteriorPenaltyOpt%sipgMethod`
    REAL(DFP) :: ans
    !! epsilon
  END FUNCTION IpgEpsilon
END INTERFACE

!----------------------------------------------------------------------------
!                                                       TraceConstant@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Get the constant of the trace inequality of a cell
!
! Use it with [[FaceConstant]] to get the penalty from the measure of the
! cell.
! The constant is valid for a scalar diffusion coefficient.
! Prisms and pyramids are not supported, and `order` must be at least one.
! The debug build stops with an error message for any other input.
!
! @note
! The values of quadrangles and hexahedra are for rectangles and bricks.
! For other shapes, the penalty factor should provide the margin.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - constant of the trace inequality
!
! Formula:
!   For order $p$,
!
!   $$ C_p = p^2 $$
!
!   for lines, quadrangles and hexahedra, and
!
!   $$ C_p = \frac{p (p + d - 1)}{d} $$
!
!   for triangles ($d = 2$) and tetrahedra ($d = 3$).
!
! Examples
!
! - [test 1](|base|InteriorPenaltyUtility/examples/TraceConstant_test_1.F90)
!
! See also: [[FaceConstant]], [[PenaltyParamOnDirichletFace]]

INTERFACE
  MODULE FUNCTION TraceConstant(elemTopo, order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemTopo
    !! topology of the cell, for example `TypeElemNameOpt%triangle`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the cell, at least one
    REAL(DFP) :: ans
    !! constant of the trace inequality
  END FUNCTION TraceConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                        FaceConstant@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Get the number of faces that share the gradient energy of a cell
!
! It is 3 for triangles and 4 for tetrahedra.
! It is 2 for lines, quadrangles and hexahedra, because only two faces
! share the derivative in one direction.
! Prisms and pyramids are not supported.
! The debug build stops with an error message for them.
!
! Returns:
!   ans : REAL(DFP) - number of faces
!
! Examples
!
! - [test 1](|base|InteriorPenaltyUtility/examples/FaceConstant_test_1.F90)
!
! See also: [[TraceConstant]], [[PenaltyParamOnDirichletFace]]

INTERFACE
  MODULE FUNCTION FaceConstant(elemTopo, order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemTopo
    !! topology of the cell, for example `TypeElemNameOpt%triangle`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the cell, the current constants do not depend on it
    REAL(DFP) :: ans
    !! number of faces that share the same part of the gradient energy
  END FUNCTION FaceConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                         PenaltyParamOnDirichletFace@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Get the penalty parameter on a Dirichlet face
!
! The value depends on `penaltyMethod`. Its codes are in
! `TypeInteriorPenaltyOpt`:
!
! - `elementMeasurePenalty` uses the trace inequality. Its penalty factor
!   has no dimension.
! - `meshSizeOrderPenalty` needs a penalty factor for the shape of the
!   cell.
! - `classicalPenalty` needs a penalty factor that also contains the
!   diffusion coefficient and the order.
!
! The size $h$ is the cell length in 1D and the face length in 2D.
! In 3D it is the square root of the face area.
!
! `penaltyMethod` must be one of these three codes, and `order` must be at
! least one.
! The debug build stops with an error message for any other input.
!
! Returns:
!   ans : REAL(DFP) - penalty parameter
!
! Formula:
!   For `elementMeasurePenalty`,
!
!   $$ \alpha_D = \sigma_0 N_F C_p k \frac{|\Gamma|}{|\Omega|} $$
!
!   For `meshSizeOrderPenalty`,
!
!   $$ \alpha_D = \sigma_0 k \frac{p^2}{h} $$
!
!   For `classicalPenalty`,
!
!   $$ \alpha_D = \frac{\sigma_0}{h} $$
!
! Examples
!
! - [test 1](|base|InteriorPenaltyUtility/examples/PenaltyParamOnDirichletFace_test_1.F90)
!
! See also: [[TraceConstant]], [[FaceConstant]],
! [[PenaltyParamOnInternalFace]]

INTERFACE
  MODULE FUNCTION PenaltyParamOnDirichletFace( &
    penaltyMethod, penaltyFactor, elemTopo, order, diffCoeff, faceMeasure, &
    cellMeasure) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: penaltyMethod
    !! code of the penalty method
    REAL(DFP), INTENT(IN) :: penaltyFactor
    !! penalty factor
    INTEGER(I4B), INTENT(IN) :: elemTopo
    !! topology of the cell, for example `TypeElemNameOpt%triangle`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the cell, at least one
    REAL(DFP), INTENT(IN) :: diffCoeff
    !! diffusion coefficient in the direction normal to the face
    REAL(DFP), INTENT(IN) :: faceMeasure
    !! length of the face in 2D, area in 3D
    REAL(DFP), INTENT(IN) :: cellMeasure
    !! area of the cell in 2D, volume in 3D
    REAL(DFP) :: ans
    !! penalty parameter
  END FUNCTION PenaltyParamOnDirichletFace
END INTERFACE

!----------------------------------------------------------------------------
!                                          PenaltyParamOnInternalFace@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Get the penalty parameter on an internal face
!
! The internal face is shared by a master cell and a slave cell.
! Each cell gives the penalty of a Dirichlet face, see
! [[PenaltyParamOnDirichletFace]]. This function combines the two values.
!
! - `elementMeasurePenalty` takes a quarter of their sum. The flux on an
!   internal face is the average of the two cells. So each cell needs a
!   quarter of the penalty of a Dirichlet face.
! - `meshSizeOrderPenalty` and `classicalPenalty` take the mean.
!
! Returns:
!   ans : REAL(DFP) - penalty parameter
!
! Formula:
!   For `elementMeasurePenalty`,
!
!   $$ \alpha = \frac{1}{4} ( \alpha_D^{+} + \alpha_D^{-} ) $$
!
!   For the other methods,
!
!   $$ \alpha = \frac{1}{2} ( \alpha_D^{+} + \alpha_D^{-} ) $$
!
! Examples
!
! - [test 1](|base|InteriorPenaltyUtility/examples/PenaltyParamOnInternalFace_test_1.F90)
!
! See also: [[PenaltyParamOnDirichletFace]]

INTERFACE
  MODULE FUNCTION PenaltyParamOnInternalFace( &
    penaltyMethod, penaltyFactor, masterElemTopo, slaveElemTopo, &
    masterOrder, slaveOrder, masterDiffCoeff, slaveDiffCoeff, faceMeasure, &
    masterCellMeasure, slaveCellMeasure) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: penaltyMethod
    !! code of the penalty method
    REAL(DFP), INTENT(IN) :: penaltyFactor
    !! penalty factor
    INTEGER(I4B), INTENT(IN) :: masterElemTopo
    !! topology of the master cell
    INTEGER(I4B), INTENT(IN) :: slaveElemTopo
    !! topology of the slave cell
    INTEGER(I4B), INTENT(IN) :: masterOrder
    !! order of the master cell, at least one
    INTEGER(I4B), INTENT(IN) :: slaveOrder
    !! order of the slave cell, at least one
    REAL(DFP), INTENT(IN) :: masterDiffCoeff
    !! diffusion coefficient of the master cell on the face
    REAL(DFP), INTENT(IN) :: slaveDiffCoeff
    !! diffusion coefficient of the slave cell on the face
    REAL(DFP), INTENT(IN) :: faceMeasure
    !! length of the face in 2D, area in 3D
    REAL(DFP), INTENT(IN) :: masterCellMeasure
    !! area (2D) or volume (3D) of the master cell
    REAL(DFP), INTENT(IN) :: slaveCellMeasure
    !! area (2D) or volume (3D) of the slave cell
    REAL(DFP) :: ans
    !! penalty parameter
  END FUNCTION PenaltyParamOnInternalFace
END INTERFACE

END MODULE InteriorPenaltyUtility
