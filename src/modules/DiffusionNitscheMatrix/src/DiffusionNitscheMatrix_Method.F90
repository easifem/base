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
! date: 2026-12-29
! summary: Nitsche matrices of a face for diffusion problems
!
! Each method returns the matrix of one Dirichlet face of a cell.
!
! - [[DiffusionNitscheMatrix1_]] returns the flux matrix.
! - [[DiffusionNitscheMatrix2_]] returns the consistency matrix. It is the
!   transpose of the flux matrix.
! - [[DiffusionNitscheMatrix3_]] returns the penalty matrix.
!
! Each method can also add the scaled matrix to an existing matrix.
!
! The methods return the plain integrals. The caller applies the signs and
! the symmetry parameter of the Nitsche method.

MODULE DiffusionNitscheMatrix_Method
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: FaceFEWorkData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Line
IMPLICIT NONE
PRIVATE

PUBLIC :: DiffusionNitscheMatrix1_
PUBLIC :: DiffusionNitscheMatrix2_
PUBLIC :: DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Flux matrix of a face, k given at the face points
!
! Returns the flux matrix of one face of a cell. The face is a Dirichlet
! face of the Nitsche method. Row `a` is the test function and column `b`
! the trial function. Both run over the shape functions of the cell.
!
! The matrix is integrated with the quadrature points of the face. The
! weight of a point is `js * ws * thickness` of `obj%facetElemsd`. The
! normal is `obj%facetElemsd%normal`. The cell shape functions and their
! gradients at the face points come from `obj%elemsd`.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} N_a \, k \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_1.F90)
! - [test 3](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_3.F90)
!   on a slanted face and on a face of a tetrahedron
!
! See also: [[DiffusionNitscheMatrix1_3]], [[DiffusionNitscheMatrix1_5]],
! [[DiffusionNitscheMatrix2_]], [[DiffusionNitscheMatrix3_]]

INTERFACE DiffusionNitscheMatrix1_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix1_1(obj, k, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! flux matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_1
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Flux matrix of a face, constant k
!
! Returns the flux matrix of one face of a cell, for a constant
! diffusion coefficient. It is the same matrix as
! [[DiffusionNitscheMatrix1_1]] with `k` equal at every face point.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = k \int_{\Gamma_e} N_a \, \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx k \sum_q W_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_1.F90)
! - [test 3](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_3.F90)
!   on a slanted face and on a face of a tetrahedron
!
! See also: [[DiffusionNitscheMatrix1_1]], [[DiffusionNitscheMatrix1_4]],
! [[DiffusionNitscheMatrix1_6]]

INTERFACE DiffusionNitscheMatrix1_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix1_2(obj, k, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! flux matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_2
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Flux matrix from cell and facet shape data, k at the face points
!
! Returns the flux matrix of one face of a cell. It takes the shape data of
! the test functions, the trial functions and the face as three arguments.
!
! Row `a` is the test function and column `b` the trial function. The
! method reads `N` from `testCellElemsd`. It reads `dNdXt` from
! `trialCellElemsd`. The weight of a face point is `js * ws * thickness`
! of `facetElemsd`. The normal is `facetElemsd%normal`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} N_a \, k \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Examples
!
! - [test 2](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_2.F90)
!   with different test and trial functions
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_4.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix1_1]], [[DiffusionNitscheMatrix1_4]],
! [[DiffusionNitscheMatrix1_7]]

INTERFACE DiffusionNitscheMatrix1_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix1_3( &
    testCellElemsd, trialCellElemsd, facetElemsd, k, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! flux matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_3
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Flux matrix from cell and facet shape data, constant k
!
! Returns the flux matrix of one face of a cell, for a constant diffusion
! coefficient. It is the same matrix as [[DiffusionNitscheMatrix1_3]] with
! `k` equal at every face point.
!
! Row `a` is the test function and column `b` the trial function. The
! method reads `N` from `testCellElemsd`. It reads `dNdXt` from
! `trialCellElemsd`. The weight of a face point is `js * ws * thickness`
! of `facetElemsd`. The normal is `facetElemsd%normal`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = k \int_{\Gamma_e} N_a \, \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx k \sum_q W_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Examples
!
! - [test 2](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_2.F90)
!   with different test and trial functions
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_4.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix1_2]], [[DiffusionNitscheMatrix1_3]],
! [[DiffusionNitscheMatrix1_8]]

INTERFACE DiffusionNitscheMatrix1_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix1_4( &
    testCellElemsd, trialCellElemsd, facetElemsd, k, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! flux matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_4
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the flux matrix, k at the face points
!
! Updates `ans` with the flux matrix of one face of a cell.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the flux matrix of
! [[DiffusionNitscheMatrix1_1]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} N_a \, k \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_5.F90)
!
! See also: [[DiffusionNitscheMatrix1_1]], [[DiffusionNitscheMatrix1_7]]

INTERFACE DiffusionNitscheMatrix1_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix1_5( &
    obj, k, ansCoeff, scale, addContribution, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the flux matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_5
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                             DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the flux matrix, constant k
!
! Updates `ans` with the flux matrix of one face of a cell.
! The diffusion coefficient is constant.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the flux matrix of
! [[DiffusionNitscheMatrix1_2]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = k \int_{\Gamma_e} N_a \, \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx k \sum_q W_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_5.F90)
!
! See also: [[DiffusionNitscheMatrix1_2]], [[DiffusionNitscheMatrix1_8]]

INTERFACE DiffusionNitscheMatrix1_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix1_6( &
    obj, k, ansCoeff, scale, addContribution, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the flux matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_6
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                             DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the flux matrix from shape data,
!   k at the face points
!
! Updates `ans` with the flux matrix of one face of a cell.
! It takes the shape data of the test functions, the trial functions and
! the face as three arguments.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the flux matrix of
! [[DiffusionNitscheMatrix1_3]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} N_a \, k \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Examples
!
! - [test 6](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_6.F90)
!
! See also: [[DiffusionNitscheMatrix1_3]], [[DiffusionNitscheMatrix1_5]]

INTERFACE DiffusionNitscheMatrix1_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix1_7( &
    testCellElemsd, trialCellElemsd, facetElemsd, k, ansCoeff, scale, &
    addContribution, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the flux matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_7
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                             DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the flux matrix from shape data,
!   constant k
!
! Updates `ans` with the flux matrix of one face of a cell.
! The diffusion coefficient is constant.
! It takes the shape data of the test functions, the trial functions and
! the face as three arguments.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the flux matrix of
! [[DiffusionNitscheMatrix1_4]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = k \int_{\Gamma_e} N_a \, \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx k \sum_q W_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Examples
!
! - [test 6](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_6.F90)
!
! See also: [[DiffusionNitscheMatrix1_4]], [[DiffusionNitscheMatrix1_6]]

INTERFACE DiffusionNitscheMatrix1_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix1_8( &
    testCellElemsd, trialCellElemsd, facetElemsd, k, ansCoeff, scale, &
    addContribution, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the flux matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_8
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Consistency matrix of a face, k given at the face points
!
! Returns the consistency matrix of one face of a cell. The face is a
! Dirichlet face of the Nitsche method. Row `a` is the test function and
! column `b` the trial function. The matrix is the transpose of the flux
! matrix [[DiffusionNitscheMatrix1_1]]. The caller multiplies it by the
! symmetry parameter of the method.
!
! The weight of a face point is `js * ws * thickness` of
! `obj%facetElemsd`. The method overwrites `ans(1:nrow, 1:ncol)`. It does
! not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_1.F90)
! - [test 3](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_3.F90)
!   on a slanted face and on a face of a tetrahedron
!
! See also: [[DiffusionNitscheMatrix2_3]], [[DiffusionNitscheMatrix2_5]],
! [[DiffusionNitscheMatrix1_]], [[DiffusionNitscheMatrix3_]]

INTERFACE DiffusionNitscheMatrix2_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix2_1(obj, k, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! consistency matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_1
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Consistency matrix of a face, constant k
!
! Returns the consistency matrix of one face of a cell, for a constant
! diffusion coefficient. It is the same matrix as
! [[DiffusionNitscheMatrix2_1]] with `k` equal at every face point.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_1.F90)
! - [test 3](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_3.F90)
!   on a slanted face and on a face of a tetrahedron
!
! See also: [[DiffusionNitscheMatrix2_1]], [[DiffusionNitscheMatrix2_4]],
! [[DiffusionNitscheMatrix2_6]]

INTERFACE DiffusionNitscheMatrix2_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix2_2(obj, k, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! consistency matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_2
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Consistency matrix from cell and facet shape data,
!   k at the face points
!
! Returns the consistency matrix of one face of a cell. It takes the shape
! data of the test functions, the trial functions and the face as three
! arguments.
!
! Row `a` is the test function and column `b` the trial function. The
! method reads `dNdXt` from `testCellElemsd`. It reads `N` from
! `trialCellElemsd`. The weight of a face point is `js * ws * thickness`
! of `facetElemsd`. The normal is `facetElemsd%normal`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Examples
!
! - [test 2](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_2.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix2_1]], [[DiffusionNitscheMatrix2_4]],
! [[DiffusionNitscheMatrix2_7]]

INTERFACE DiffusionNitscheMatrix2_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix2_3( &
    testCellElemsd, trialCellElemsd, facetElemsd, k, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! consistency matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_3
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Consistency matrix from cell and facet shape data,
!   constant k
!
! Returns the consistency matrix of one face of a cell, for a constant
! diffusion coefficient. It is the same matrix as
! [[DiffusionNitscheMatrix2_3]] with `k` equal at every face point.
!
! Row `a` is the test function and column `b` the trial function. The
! method reads `dNdXt` from `testCellElemsd`. It reads `N` from
! `trialCellElemsd`. The weight of a face point is `js * ws * thickness`
! of `facetElemsd`. The normal is `facetElemsd%normal`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx k \sum_q W_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Examples
!
! - [test 2](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_2.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix2_2]], [[DiffusionNitscheMatrix2_3]],
! [[DiffusionNitscheMatrix2_8]]

INTERFACE DiffusionNitscheMatrix2_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix2_4( &
    testCellElemsd, trialCellElemsd, facetElemsd, k, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! consistency matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_4
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the consistency matrix,
!   k at the face points
!
! Updates `ans` with the consistency matrix of one face of a cell.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the consistency matrix of
! [[DiffusionNitscheMatrix2_1]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Examples
!
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_4.F90)
!
! See also: [[DiffusionNitscheMatrix2_1]], [[DiffusionNitscheMatrix2_7]]

INTERFACE DiffusionNitscheMatrix2_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix2_5( &
    obj, k, ansCoeff, scale, addContribution, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the consistency matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_5
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the consistency matrix,
!   constant k
!
! Updates `ans` with the consistency matrix of one face of a cell.
! The diffusion coefficient is constant.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the consistency matrix of
! [[DiffusionNitscheMatrix2_2]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx k \sum_q W_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Examples
!
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_4.F90)
!
! See also: [[DiffusionNitscheMatrix2_2]], [[DiffusionNitscheMatrix2_8]]

INTERFACE DiffusionNitscheMatrix2_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix2_6( &
    obj, k, ansCoeff, scale, addContribution, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the consistency matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_6
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the consistency matrix from shape data,
!   k at the face points
!
! Updates `ans` with the consistency matrix of one face of a cell.
! It takes the shape data of the test functions, the trial functions and
! the face as three arguments.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the consistency matrix of
! [[DiffusionNitscheMatrix2_3]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_5.F90)
!
! See also: [[DiffusionNitscheMatrix2_3]], [[DiffusionNitscheMatrix2_5]]

INTERFACE DiffusionNitscheMatrix2_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix2_7( &
    testCellElemsd, trialCellElemsd, facetElemsd, k, ansCoeff, scale, &
    addContribution, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the consistency matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_7
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the consistency matrix from shape data,
!   constant k
!
! Updates `ans` with the consistency matrix of one face of a cell.
! The diffusion coefficient is constant.
! It takes the shape data of the test functions, the trial functions and
! the face as three arguments.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the consistency matrix of
! [[DiffusionNitscheMatrix2_4]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx k \sum_q W_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_5.F90)
!
! See also: [[DiffusionNitscheMatrix2_4]], [[DiffusionNitscheMatrix2_6]]

INTERFACE DiffusionNitscheMatrix2_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix2_8( &
    testCellElemsd, trialCellElemsd, facetElemsd, k, ansCoeff, scale, &
    addContribution, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the consistency matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_8
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Penalty matrix of a face, alpha given at the face points
!
! Returns the penalty matrix of one face of a cell. The face is a
! Dirichlet face of the Nitsche method. Row `a` is the test function and
! column `b` the trial function. The caller gives the penalty.
!
! The weight of a face point is `js * ws * thickness` of
! `obj%facetElemsd`. The method overwrites `ans(1:nrow, 1:ncol)`. It does
! not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} \alpha \, N_a \, N_b \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, N_b(x_q) $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_1.F90)
! - [test 3](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_3.F90)
!   on a slanted face and on a face of a tetrahedron
!
! See also: [[DiffusionNitscheMatrix3_3]], [[DiffusionNitscheMatrix3_5]],
! [[DiffusionNitscheMatrix1_]], [[DiffusionNitscheMatrix2_]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_1(obj, alpha, ans, nrow, &
                                                   ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty at the quadrature points of the face,
    !! `SIZE(alpha)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! penalty matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_1
END INTERFACE DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Penalty matrix of a face, constant alpha
!
! Returns the penalty matrix of one face of a cell, for one penalty on
! the whole face. It is the same matrix as [[DiffusionNitscheMatrix3_1]]
! with `alpha` equal at every face point.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \alpha \int_{\Gamma_e} N_a \, N_b \, \mathrm{d}s $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_1.F90)
! - [test 3](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_3.F90)
!   on a slanted face and on a face of a tetrahedron
!
! See also: [[DiffusionNitscheMatrix3_1]], [[DiffusionNitscheMatrix3_4]],
! [[DiffusionNitscheMatrix3_6]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_2(obj, alpha, ans, nrow, &
                                                   ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: alpha
    !! penalty on the face
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! penalty matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_2
END INTERFACE DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty matrix from cell and facet shape data,
!   alpha at the face points
!
! Returns the penalty matrix of one face of a cell. It takes the shape
! data of the test functions, the trial functions and the face as three
! arguments.
!
! Row `a` is the test function and column `b` the trial function. The
! method reads `N` from `testCellElemsd` and `trialCellElemsd`. The weight
! of a face point is `js * ws * thickness` of `facetElemsd`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} \alpha \, N_a \, N_b \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, N_b(x_q) $$
!
! Examples
!
! - [test 2](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_2.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix3_1]], [[DiffusionNitscheMatrix3_4]],
! [[DiffusionNitscheMatrix3_7]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_3( &
    testCellElemsd, trialCellElemsd, facetElemsd, alpha, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws` and `thickness` are used
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty at the quadrature points of the face,
    !! `SIZE(alpha)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! penalty matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_3
END INTERFACE DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty matrix from cell and facet shape data,
!   constant alpha
!
! Returns the penalty matrix of one face of a cell, for a constant
! penalty. It is the same matrix as
! [[DiffusionNitscheMatrix3_3]] with `alpha` equal at every face point.
!
! Row `a` is the test function and column `b` the trial function. The
! method reads `N` from `testCellElemsd` and `trialCellElemsd`. The weight
! of a face point is `js * ws * thickness` of `facetElemsd`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method overwrites `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \alpha \int_{\Gamma_e} N_a \, N_b \, \mathrm{d}s
!   \approx \alpha \sum_q W_q \, N_a(x_q) \, N_b(x_q) $$
!
! Examples
!
! - [test 2](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_2.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix3_2]], [[DiffusionNitscheMatrix3_3]],
! [[DiffusionNitscheMatrix3_8]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_4( &
    testCellElemsd, trialCellElemsd, facetElemsd, alpha, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws` and `thickness` are used
    REAL(DFP), INTENT(IN) :: alpha
    !! penalty on the face
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! penalty matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_4
END INTERFACE DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the penalty matrix,
!   alpha at the face points
!
! Updates `ans` with the penalty matrix of one face of a cell.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the penalty matrix of
! [[DiffusionNitscheMatrix3_1]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} \alpha \, N_a \, N_b \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, N_b(x_q) $$
!
! Examples
!
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_4.F90)
!
! See also: [[DiffusionNitscheMatrix3_1]], [[DiffusionNitscheMatrix3_7]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_5( &
    obj, alpha, ansCoeff, scale, addContribution, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty at the quadrature points of the face,
    !! `SIZE(alpha)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the penalty matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_5
END INTERFACE DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the penalty matrix,
!   constant alpha
!
! Updates `ans` with the penalty matrix of one face of a cell.
! The penalty is constant.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the penalty matrix of
! [[DiffusionNitscheMatrix3_2]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \alpha \int_{\Gamma_e} N_a \, N_b \, \mathrm{d}s
!   \approx \alpha \sum_q W_q \, N_a(x_q) \, N_b(x_q) $$
!
! Examples
!
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_4.F90)
!
! See also: [[DiffusionNitscheMatrix3_2]], [[DiffusionNitscheMatrix3_8]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_6( &
    obj, alpha, ansCoeff, scale, addContribution, ans, nrow, ncol)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: alpha
    !! penalty on the face
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the penalty matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_6
END INTERFACE DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the penalty matrix from shape data,
!   alpha at the face points
!
! Updates `ans` with the penalty matrix of one face of a cell.
! It takes the shape data of the test functions, the trial functions and
! the face as three arguments.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the penalty matrix of
! [[DiffusionNitscheMatrix3_3]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \int_{\Gamma_e} \alpha \, N_a \, N_b \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, N_b(x_q) $$
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_5.F90)
!
! See also: [[DiffusionNitscheMatrix3_3]], [[DiffusionNitscheMatrix3_5]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_7( &
    testCellElemsd, trialCellElemsd, facetElemsd, alpha, ansCoeff, &
    scale, addContribution, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws` and `thickness` are used
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty at the quadrature points of the face,
    !! `SIZE(alpha)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the penalty matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_7
END INTERFACE DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Update a matrix with the penalty matrix from shape data,
!   constant alpha
!
! Updates `ans` with the penalty matrix of one face of a cell.
! The penalty is constant.
! It takes the shape data of the test functions, the trial functions and
! the face as three arguments.
!
! If `addContribution` is true, the new value is
! `ansCoeff * ans + scale * M`. Here `M` is the penalty matrix of
! [[DiffusionNitscheMatrix3_4]]. The block `ans(1:nrow, 1:ncol)` must
! hold valid values on entry.
!
! If `addContribution` is false, the new value is `scale * M`. The method
! ignores `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
!
! Formula:
!   $$ M_{ab} = \alpha \int_{\Gamma_e} N_a \, N_b \, \mathrm{d}s
!   \approx \alpha \sum_q W_q \, N_a(x_q) \, N_b(x_q) $$
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_5.F90)
!
! See also: [[DiffusionNitscheMatrix3_4]], [[DiffusionNitscheMatrix3_6]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_8( &
    testCellElemsd, trialCellElemsd, facetElemsd, alpha, ansCoeff, &
    scale, addContribution, ans, nrow, ncol)
    TYPE(ElemShapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: trialCellElemsd
    !! shape data of the trial functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws` and `thickness` are used
    REAL(DFP), INTENT(IN) :: alpha
    !! penalty on the face
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old values of `ans`,
    !! used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of the penalty matrix
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, `ans` is `ansCoeff * ans + scale * M`;
    !! if false, `ans` is `scale * M`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated matrix, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_8
END INTERFACE DiffusionNitscheMatrix3_

END MODULE DiffusionNitscheMatrix_Method
