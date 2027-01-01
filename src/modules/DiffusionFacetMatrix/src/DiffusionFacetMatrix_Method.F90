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

MODULE DiffusionFacetMatrix_Method
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: FEVariableScalar_
USE BaseType, ONLY: FEVariableMatrix_
USE BaseType, ONLY: JumpFEWorkData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: DiffusionFacetMatrix1_
PUBLIC :: DiffusionFacetMatrix2_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix1@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Calculate facet matrix for DGFEM for diffusion without any coefficients.
!
! Returns the jump-jump matrix of an internal face.
! A master cell and a slave cell share the face.
! The jump of `u` is the master value minus the slave value.
!
! The rows belong to the test functions.
! The master rows come first, then the slave rows.
! The columns belong to the trial functions, in the same order.
! The two off-diagonal blocks have a minus sign.
!
! The face weights come from `facetElemsd`.
! These are `ws`, `js` and `thickness`.
!
! @note
! The caller must give all shape data at the same points of the face.
! The points must be in the same order in the master and the slave.
! The routine does not check this.
! @endnote
!
! Formula:
!
!
!$$
!\left\langle [\![ \delta u ]\!], [\![ u ]\!]\right\rangle {}_{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 1](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix1__test_1.F90)
!
! See also: [[DiffusionFacetMatrix1_2]], [[DiffusionFacetMatrix1_3]]

INTERFACE DiffusionFacetMatrix1_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix1_1( &
    masterTest, slaveTest, masterTrial, slaveTrial, facetElemsd, ans, &
    nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: masterTest
    !!  test function on master cell
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
    !! test function on slave cell
    TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
    !! trial function on master cell
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
    !! trial function on slave cell
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! facetElemsd is used for extracting ws, js, thickness
    !! It can be geoFacetElemsd if ws, js, thickness are stored in it.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    !! It is `masterTest%nns + slaveTest%nns`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
    !! It is `masterTrial%nns + slaveTrial%nns`
  END SUBROUTINE DiffusionFacetMatrix1_1
END INTERFACE DiffusionFacetMatrix1_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix1@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Facet matrix for DGFEM with $\tau$ on quad points.
!
! Returns the jump-jump matrix of an internal face, weighted by `tau`.
! The array `tau` gives one value at each quadrature point of the face.
! With `tau` equal to the penalty, this is the penalty matrix.
!
! The layout and the signs are the same as in
! [[DiffusionFacetMatrix1_1]].
! The face weights come from `facetElemsd`.
!
! Formula:
!
!$$
!\left\langle [\![ \delta u ]\!], \tau [\![ u ]\!]\right\rangle _{\Gamma_{e}}
!$$
!
!
! Examples
!
! - [test 2](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix1__test_2.F90)
!
! See also: [[DiffusionFacetMatrix1_1]], [[DiffusionFacetMatrix1_3]],
! [[DiffusionFacetMatrix1_4]]

INTERFACE DiffusionFacetMatrix1_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix1_2( &
    masterTest, slaveTest, masterTrial, slaveTrial, facetElemsd, tau, ans, &
    nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: masterTest
    !! test function on master cell
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
    !! test function on slave cell
    TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
    !! trial function on master cell
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
    !! trial function on slave cell
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! facet shape data, gives ws, js and thickness of the face
    REAL(DFP), INTENT(IN) :: tau(:)
    !! scalar variable defined on space quadrature points on facet
    !! Length should be nips
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
  END SUBROUTINE DiffusionFacetMatrix1_2
END INTERFACE DiffusionFacetMatrix1_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix1@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Calculate facet matrix for DGFEM for diffusion.
!
! Returns the matrix of the jump of `tau * u` on an internal face.
! The master cell and the slave cell each have their own `tau`.
! The jump is `masterTau * u` on the master minus `slaveTau * u` on the
! slave.
!
! The columns of the master trial functions carry `masterTau`.
! The columns of the slave trial functions carry `slaveTau`.
! The matrix is not symmetric if the two values differ.
!
! A nodal `masterTau` uses the nodes of the master cell.
! The routine interpolates it with the master test functions.
! A nodal `slaveTau` uses the slave test functions in the same way.
!
! The layout and the signs are the same as in
! [[DiffusionFacetMatrix1_1]].
! The face weights come from `facetElemsd`.
!
! Formula:
!
!$$
!\left\langle [\![ \delta u ]\!], [\![ \tau u ]\!]\right\rangle _{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 3](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix1__test_3.F90)
!
! See also: [[DiffusionFacetMatrix1_2]]

INTERFACE DiffusionFacetMatrix1_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix1_3( &
    masterTest, slaveTest, masterTrial, slaveTrial, facetElemsd, &
    masterTau, masterTauRank, slaveTau, slaveTauRank, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: masterTest
    !! Master test function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
    !! slave test function
    TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
    !! master trial function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
    !! slave trial function
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! facet shape data, gives ws, js and thickness of the face
    TYPE(FEVariable_), INTENT(IN) :: masterTau
    !! scalar FE variable on master cell
    TYPE(FEVariableScalar_), INTENT(IN) :: masterTauRank
    !! Scalar FEVariable
    TYPE(FEVariable_), INTENT(IN) :: slaveTau
    !! scalar FE variable on slave cell
    TYPE(FEVariableScalar_), INTENT(IN) :: slaveTauRank
    !! Scalar FEVariable
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
  END SUBROUTINE DiffusionFacetMatrix1_3
END INTERFACE DiffusionFacetMatrix1_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix1@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty matrix of an internal face from `JumpFEWorkData_`
!
! Returns the jump-jump matrix of an internal face, weighted by `tau`.
! It is the matrix of [[DiffusionFacetMatrix1_2]] for the face in `obj`.
!
! The test and trial functions are the same.
! They are `obj%master%elemsd` and `obj%slave%elemsd`.
! The face data comes from `obj%master%facetElemsd`.
! The method does not use `obj%slave%facetElemsd`.
!
! Formula:
!$$
!\left\langle [\![ \delta u ]\!], \tau [\![ u ]\!]\right\rangle _{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 4](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix1__test_4.F90)
!   with face data set by hand
!
! See also: [[DiffusionFacetMatrix1_2]], [[DiffusionFacetMatrix2_6]]

INTERFACE DiffusionFacetMatrix1_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix1_4(obj, tau, ans, nrow, ncol)
    TYPE(JumpFEWorkData_), INTENT(IN) :: obj
    !! data of the internal face.
    !! `elemsd` of `obj%master` and `obj%slave` has the cell shape
    !! functions at the face points.
    !! `obj%master%facetElemsd` has `ws`, `js`, `thickness`
    REAL(DFP), INTENT(IN) :: tau(:)
    !! penalty at the quadrature points of the face,
    !! `SIZE(tau)` is at least `obj%master%facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    !! It is `obj%master%elemsd%nns + obj%slave%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
    !! It is `obj%master%elemsd%nns + obj%slave%elemsd%nns`
  END SUBROUTINE DiffusionFacetMatrix1_4
END INTERFACE DiffusionFacetMatrix1_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Calculate facet matrix for DGFEM for diffusion.
!
! Returns the jump-average matrix of an internal face.
! A master cell and a slave cell share the face.
! The jump of the test function is a vector.
! It is the master value minus the slave value, times the normal.
! The average of the gradient is half the sum of both sides.
!
! The rows belong to the test functions.
! The master rows come first, then the slave rows.
! The columns belong to the trial functions, in the same order.
! The two slave row blocks have a minus sign.
! The matrix is not symmetric.
!
! The face weights come from `facetElemsd`.
! These are `ws`, `js` and `thickness`.
! The normal is `facetElemsd%normal`.
! It must be the outward normal of the master cell.
!
! @note
! The caller must give all shape data at the same points of the face.
! The points must be in the same order in the master and the slave.
! The trial shape data must hold `dNdXt`, the gradient in physical
! coordinates, at these points.
! The routine does not check this.
! @endnote
!
! Formula:
!
!$$
!\left\langle [\![ \delta u ]\!],
! \{\!\{ \nabla u \}\!\}\right\rangle _{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 1](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix2__test_1.F90)
!
! See also: [[DiffusionFacetMatrix2_2]], [[DiffusionFacetMatrix2_3]],
! [[DiffusionFacetMatrix2_4]]

INTERFACE DiffusionFacetMatrix2_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix2_1( &
    masterTest, slaveTest, masterTrial, slaveTrial, facetElemsd, ans, &
    nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: masterTest
    !! Master test function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
    !! slave test function
    TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
    !! master trial function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
    !! slave trial function
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! facet shape data, gives ws, js, thickness and the master normal
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    !! It is `masterTest%nns + slaveTest%nns`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
    !! It is `masterTrial%nns + slaveTrial%nns`
  END SUBROUTINE DiffusionFacetMatrix2_1
END INTERFACE DiffusionFacetMatrix2_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Calculate facet matrix for DGFEM for diffusion.
!
! Returns the jump-average matrix of an internal face, weighted by `tau`.
! The array `tau` gives one value at each quadrature point of the face.
! Both sides use the same `tau`.
!
! The layout, the signs and the normal are the same as in
! [[DiffusionFacetMatrix2_1]].
! The face weights come from `facetElemsd`.
!
! Formula:
!$$
!\left\langle [\![ \delta u ]\!],
! \tau \{\!\{ \nabla u \}\!\}\right\rangle _{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 1](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix2__test_1.F90)
!
! See also: [[DiffusionFacetMatrix2_1]], [[DiffusionFacetMatrix2_3]]

INTERFACE DiffusionFacetMatrix2_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix2_2( &
    masterTest, slaveTest, masterTrial, slaveTrial, facetElemsd, tau, ans, &
    nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: masterTest
    !! Master test function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
    !! slave test function
    TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
    !! master trial function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
    !! slave trial function
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! facet shape data, gives ws, js, thickness and the master normal
    REAL(DFP), INTENT(IN) :: tau(:)
    !! scalar variable defined on space quadrature
    !! Length should be nips
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
  END SUBROUTINE DiffusionFacetMatrix2_2
END INTERFACE DiffusionFacetMatrix2_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Calculate facet matrix for DGFEM for diffusion.
!
! Returns the jump-average matrix of an internal face with a scalar `tau`
! on each side.
! The average is half of `masterTau` times the master gradient plus
! `slaveTau` times the slave gradient.
!
! A nodal `masterTau` uses the nodes of the master cell.
! The routine interpolates it with the master test functions.
! A nodal `slaveTau` uses the slave test functions in the same way.
!
! The layout, the signs and the normal are the same as in
! [[DiffusionFacetMatrix2_1]].
! The face weights come from `facetElemsd`.
!
! Formula:
!$$
!\left\langle [\![ \delta u ]\!],
! \{\!\{ \tau \nabla u \}\!\}\right\rangle _{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 2](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix2__test_2.F90)
!
! See also: [[DiffusionFacetMatrix2_2]], [[DiffusionFacetMatrix2_4]],
! [[DiffusionFacetMatrix2_5]]

INTERFACE DiffusionFacetMatrix2_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix2_3( &
    masterTest, slaveTest, masterTrial, slaveTrial, facetElemsd, &
    masterTau, masterTauRank, slaveTau, slaveTauRank, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: masterTest
    !! Master test function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
    !! slave test function
    TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
    !! master trial function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
    !! slave trial function
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! facet shape data, gives ws, js, thickness and the master normal
    TYPE(FEVariable_), INTENT(IN) :: masterTau
    !! scalar variable defined on master cell
    TYPE(FEVariableScalar_), INTENT(IN) :: masterTauRank
    !! Scalar FEVariable
    TYPE(FEVariable_), INTENT(IN) :: slaveTau
    !! scalar variable defined on slave cell
    TYPE(FEVariableScalar_), INTENT(IN) :: slaveTauRank
    !! Scalar FEVariable
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
  END SUBROUTINE DiffusionFacetMatrix2_3
END INTERFACE DiffusionFacetMatrix2_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Calculate facet matrix for DGFEM for diffusion.
!
! Returns the jump-average matrix of an internal face with a matrix `tau`
! on each side.
! With `tau` equal to the diffusion tensor, this is the flux matrix.
! The average is half of `masterTau` times the master gradient plus
! `slaveTau` times the slave gradient.
!
! For one shared `tau`, pass the same variable as `masterTau` and
! `slaveTau`.
!
! A nodal `masterTau` uses the nodes of the master cell.
! The routine interpolates it with the master test functions.
! A nodal `slaveTau` uses the slave test functions in the same way.
!
! The layout, the signs and the normal are the same as in
! [[DiffusionFacetMatrix2_1]].
! The face weights come from `facetElemsd`.
!
! Formula:
!$$
!\left\langle [\![ \delta u ]\!]_{i}, \{\!\{ \tau_{ij}
! \frac{\partial u}{\partial x_{j}} \}\!\}\right\rangle _{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 2](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix2__test_2.F90)
!
! See also: [[DiffusionFacetMatrix2_3]]

INTERFACE DiffusionFacetMatrix2_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix2_4( &
    masterTest, slaveTest, masterTrial, slaveTrial, facetElemsd, &
    masterTau, masterTauRank, slaveTau, slaveTauRank, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: masterTest
    !! Master test function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
    !! slave test function
    TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
    !! master trial function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
    !! slave trial function
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! facet shape data, gives ws, js, thickness and the master normal
    TYPE(FEVariable_), INTENT(IN) :: masterTau
    !! matrix variable defined on master cell
    TYPE(FEVariableMatrix_), INTENT(IN) :: masterTauRank
    !! Matrix FEVariable
    TYPE(FEVariable_), INTENT(IN) :: slaveTau
    !! matrix variable defined on slave cell
    TYPE(FEVariableMatrix_), INTENT(IN) :: slaveTauRank
    !! Matrix FEVariable
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
  END SUBROUTINE DiffusionFacetMatrix2_4
END INTERFACE DiffusionFacetMatrix2_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Flux matrix of an internal face, tau of each side at the points
!
! Returns the jump-average matrix of an internal face with a scalar `tau`
! on each side.
! The arrays give one value at each quadrature point of the face.
! The average is half of `masterTau` times the master gradient plus
! `slaveTau` times the slave gradient.
!
! It is the matrix of [[DiffusionFacetMatrix2_3]] without `FEVariable_`.
!
! The layout, the signs and the normal are the same as in
! [[DiffusionFacetMatrix2_1]].
! The face weights come from `facetElemsd`.
!
! Formula:
!$$
!\left\langle [\![ \delta u ]\!],
! \{\!\{ \tau \nabla u \}\!\}\right\rangle _{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 3](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix2__test_3.F90)
!   with a different `tau` on each side
!
! See also: [[DiffusionFacetMatrix2_2]], [[DiffusionFacetMatrix2_3]],
! [[DiffusionFacetMatrix2_6]], [[DiffusionFacetMatrix2_7]]

INTERFACE DiffusionFacetMatrix2_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix2_5( &
    masterTest, slaveTest, masterTrial, slaveTrial, facetElemsd, &
    masterTau, slaveTau, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: masterTest
    !! master test function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
    !! slave test function
    TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
    !! master trial function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
    !! slave trial function
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! facet shape data, gives ws, js, thickness and the master normal
    REAL(DFP), INTENT(IN) :: masterTau(:)
    !! scalar of the master cell at the quadrature points of the face,
    !! `SIZE(masterTau)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: slaveTau(:)
    !! scalar of the slave cell at the same points,
    !! `SIZE(slaveTau)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    !! It is `masterTest%nns + slaveTest%nns`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
    !! It is `masterTrial%nns + slaveTrial%nns`
  END SUBROUTINE DiffusionFacetMatrix2_5
END INTERFACE DiffusionFacetMatrix2_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Flux matrix of an internal face from `JumpFEWorkData_`
!
! Returns the jump-average matrix of an internal face with a scalar `tau`
! on each side.
! It is the matrix of [[DiffusionFacetMatrix2_5]] for the face in `obj`.
!
! The test and trial functions are the same.
! They are `obj%master%elemsd` and `obj%slave%elemsd`.
! The face data comes from `obj%master%facetElemsd`.
! The method does not use `obj%slave%facetElemsd`.
!
! Formula:
!
!$$
!\left\langle [\![ \delta u ]\!],
! \{\!\{ \tau \nabla u \}\!\}\right\rangle _{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 3](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix2__test_3.F90)
!   with face data set by hand
!
! See also: [[DiffusionFacetMatrix2_5]], [[DiffusionFacetMatrix1_4]]

INTERFACE DiffusionFacetMatrix2_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix2_6( &
    obj, masterTau, slaveTau, ans, nrow, ncol)
    TYPE(JumpFEWorkData_), INTENT(IN) :: obj
    !! data of the internal face.
    !! `elemsd` of `obj%master` and `obj%slave` has the cell shape
    !! functions at the face points.
    !! `obj%master%facetElemsd` has `ws`, `js`, `thickness` and
    !! the outward normal of the master
    REAL(DFP), INTENT(IN) :: masterTau(:)
    !! scalar of the master cell at the quadrature points of the face,
    !! `SIZE(masterTau)` is at least `obj%master%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: slaveTau(:)
    !! scalar of the slave cell at the same points,
    !! `SIZE(slaveTau)` is at least `obj%master%facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    !! It is `obj%master%elemsd%nns + obj%slave%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
    !! It is `obj%master%elemsd%nns + obj%slave%elemsd%nns`
  END SUBROUTINE DiffusionFacetMatrix2_6
END INTERFACE DiffusionFacetMatrix2_

!----------------------------------------------------------------------------
!                                              DiffusionFacetMatrix2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Flux matrix of an internal face, constant tau on each side
!
! Returns the jump-average matrix of an internal face with a constant
! scalar `tau` on each side.
! The average is half of `masterTau` times the master gradient plus
! `slaveTau` times the slave gradient.
!
! It is the matrix of [[DiffusionFacetMatrix2_5]] with the same `tau` at
! all quadrature points.
! For one shared `tau`, pass the same value as `masterTau` and `slaveTau`.
!
! The layout, the signs and the normal are the same as in
! [[DiffusionFacetMatrix2_1]].
! The face weights come from `facetElemsd`.
!
! Formula:
!$$
!\left\langle [\![ \delta u ]\!],
! \{\!\{ \tau \nabla u \}\!\}\right\rangle _{\Gamma_{e}}
!$$
!
! Examples
!
! - [test 4](|base|DiffusionFacetMatrix/examples/DiffusionFacetMatrix2__test_4.F90)
!   with a different constant `tau` on each side
!
! See also: [[DiffusionFacetMatrix2_2]], [[DiffusionFacetMatrix2_3]],
! [[DiffusionFacetMatrix2_5]], [[DiffusionFacetMatrix2_6]]

INTERFACE DiffusionFacetMatrix2_
  MODULE PURE SUBROUTINE DiffusionFacetMatrix2_7( &
    masterTest, slaveTest, masterTrial, slaveTrial, facetElemsd, &
    masterTau, slaveTau, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: masterTest
    !! master test function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
    !! slave test function
    TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
    !! master trial function
    TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
    !! slave trial function
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! facet shape data, gives ws, js, thickness and the master normal
    REAL(DFP), INTENT(IN) :: masterTau
    !! constant scalar of the master cell
    REAL(DFP), INTENT(IN) :: slaveTau
    !! constant scalar of the slave cell
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! facet matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to ans
    !! It is `masterTest%nns + slaveTest%nns`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to ans
    !! It is `masterTrial%nns + slaveTrial%nns`
  END SUBROUTINE DiffusionFacetMatrix2_7
END INTERFACE DiffusionFacetMatrix2_

END MODULE DiffusionFacetMatrix_Method
