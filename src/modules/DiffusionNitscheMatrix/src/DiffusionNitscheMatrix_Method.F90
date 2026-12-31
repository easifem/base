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
!
!   $$ M_{ab} = \int_{\Gamma_e} N_a \, k \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s $$
!
! - [[DiffusionNitscheMatrix2_]] returns the consistency matrix. It is the
!   transpose of the flux matrix.
!
!   $$ M_{ab} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s $$
!
! - [[DiffusionNitscheMatrix3_]] returns the penalty matrix.
!
!   $$ M_{ab} = \int_{\Gamma_e} \alpha \, N_a \, N_b \, \mathrm{d}s $$
!
! Here `a` is the test function and `b` the trial function. \(\Gamma_e\) is
! the face, \(\mathbf{n}\) its outward normal, \(k\) the diffusion
! coefficient and \(\alpha\) the penalty.
!
! The methods return the plain integrals. The caller applies the signs and
! the symmetry parameter of the Nitsche method.
!
! Some overloads of each method take `ansCoeff`, `scale` and
! `addContribution`. They can scale the matrix and add it to `ans`.

MODULE DiffusionNitscheMatrix_Method
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: FaceFEWorkData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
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
! See also: [[DiffusionNitscheMatrix1_3]], [[DiffusionNitscheMatrix2_]],
! [[DiffusionNitscheMatrix3_]]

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
! See also: [[DiffusionNitscheMatrix1_1]], [[DiffusionNitscheMatrix1_4]]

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
! See also: [[DiffusionNitscheMatrix1_1]], [[DiffusionNitscheMatrix1_4]]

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
! See also: [[DiffusionNitscheMatrix1_2]], [[DiffusionNitscheMatrix1_3]]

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
!                                                     DiffusionNitscheMatrix1_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the flux matrix of a face, k given at the face points
!
! Adds the flux matrix of one face of a cell to `ans`. The flux matrix `M`
! is the matrix of [[DiffusionNitscheMatrix1_1]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = \int_{\Gamma_e} N_a \, k \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_5.F90)
!
! See also: [[DiffusionNitscheMatrix1_1]], [[DiffusionNitscheMatrix1_6]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the flux matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_5
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the flux matrix of a face, constant k
!
! Adds the flux matrix of one face of a cell to `ans`. The flux matrix `M`
! is the matrix of [[DiffusionNitscheMatrix1_2]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = k \int_{\Gamma_e} N_a \, \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx k \sum_q W_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_5.F90)
!
! See also: [[DiffusionNitscheMatrix1_2]], [[DiffusionNitscheMatrix1_5]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the flux matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix1_6
END INTERFACE DiffusionNitscheMatrix1_

!----------------------------------------------------------------------------
!                                             DiffusionNitscheMatrix1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the flux matrix from cell and facet shape data,
!   k at the face points
!
! Adds the flux matrix of one face of a cell to `ans`. The flux matrix `M`
! is the matrix of [[DiffusionNitscheMatrix1_3]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = \int_{\Gamma_e} N_a \, k \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 6](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_6.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix1_3]], [[DiffusionNitscheMatrix1_8]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the flux matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `testCellElemsd%nns` rows and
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
! summary: Scale and add the flux matrix from cell and facet shape data,
!   constant k
!
! Adds the flux matrix of one face of a cell to `ans`. The flux matrix `M`
! is the matrix of [[DiffusionNitscheMatrix1_4]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = k \int_{\Gamma_e} N_a \, \nabla N_b \cdot \mathbf{n} \,
!   \mathrm{d}s \approx k \sum_q W_q \, N_a(x_q) \,
!   \nabla N_b(x_q) \cdot \mathbf{n}_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 6](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix1__test_6.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix1_4]], [[DiffusionNitscheMatrix1_7]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the flux matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `testCellElemsd%nns` rows and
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
! See also: [[DiffusionNitscheMatrix2_3]], [[DiffusionNitscheMatrix1_]],
! [[DiffusionNitscheMatrix3_]]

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
! See also: [[DiffusionNitscheMatrix2_1]], [[DiffusionNitscheMatrix2_4]]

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
! See also: [[DiffusionNitscheMatrix2_1]], [[DiffusionNitscheMatrix2_4]]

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
! See also: [[DiffusionNitscheMatrix2_2]], [[DiffusionNitscheMatrix2_3]]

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
! summary: Scale and add the consistency matrix of a face,
!   k given at the face points
!
! Adds the consistency matrix of one face of a cell to `ans`. The
! consistency matrix `M` is the matrix of [[DiffusionNitscheMatrix2_1]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_4.F90)
!
! See also: [[DiffusionNitscheMatrix2_1]], [[DiffusionNitscheMatrix2_6]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the consistency matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_5
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the consistency matrix of a face, constant k
!
! Adds the consistency matrix of one face of a cell to `ans`. The
! consistency matrix `M` is the matrix of [[DiffusionNitscheMatrix2_2]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx k \sum_q W_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_4.F90)
!
! See also: [[DiffusionNitscheMatrix2_2]], [[DiffusionNitscheMatrix2_5]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the consistency matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix2_6
END INTERFACE DiffusionNitscheMatrix2_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the consistency matrix from cell and facet shape
!   data, k at the face points
!
! Adds the consistency matrix of one face of a cell to `ans`. The
! consistency matrix `M` is the matrix of [[DiffusionNitscheMatrix2_3]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_5.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix2_3]], [[DiffusionNitscheMatrix2_8]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the consistency matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `testCellElemsd%nns` rows and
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
! summary: Scale and add the consistency matrix from cell and facet shape
!   data, constant k
!
! Adds the consistency matrix of one face of a cell to `ans`. The
! consistency matrix `M` is the matrix of [[DiffusionNitscheMatrix2_4]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, N_b \,
!   \mathrm{d}s \approx k \sum_q W_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, N_b(x_q) $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix2__test_5.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix2_4]], [[DiffusionNitscheMatrix2_7]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the consistency matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `testCellElemsd%nns` rows and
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
! See also: [[DiffusionNitscheMatrix3_3]], [[DiffusionNitscheMatrix1_]],
! [[DiffusionNitscheMatrix2_]]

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
! See also: [[DiffusionNitscheMatrix3_1]], [[DiffusionNitscheMatrix3_4]]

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
! See also: [[DiffusionNitscheMatrix3_1]], [[DiffusionNitscheMatrix3_4]]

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
! See also: [[DiffusionNitscheMatrix3_2]], [[DiffusionNitscheMatrix3_3]]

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
! summary: Scale and add the penalty matrix of a face,
!   alpha given at the face points
!
! Adds the penalty matrix of one face of a cell to `ans`. The penalty
! matrix `M` is the matrix of [[DiffusionNitscheMatrix3_1]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = \int_{\Gamma_e} \alpha \, N_a \, N_b \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, N_b(x_q) $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_4.F90)
!
! See also: [[DiffusionNitscheMatrix3_1]], [[DiffusionNitscheMatrix3_6]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the penalty matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_5
END INTERFACE DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the penalty matrix of a face, constant alpha
!
! Adds the penalty matrix of one face of a cell to `ans`. The penalty
! matrix `M` is the matrix of [[DiffusionNitscheMatrix3_2]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = \alpha \int_{\Gamma_e} N_a \, N_b \, \mathrm{d}s
!   \approx \alpha \sum_q W_q \, N_a(x_q) \, N_b(x_q) $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 4](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_4.F90)
!
! See also: [[DiffusionNitscheMatrix3_2]], [[DiffusionNitscheMatrix3_5]]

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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the penalty matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `obj%elemsd%nns` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_6
END INTERFACE DiffusionNitscheMatrix3_

!----------------------------------------------------------------------------
!                                           DiffusionNitscheMatrix3_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the penalty matrix from cell and facet shape data,
!   alpha at the face points
!
! Adds the penalty matrix of one face of a cell to `ans`. The penalty
! matrix `M` is the matrix of [[DiffusionNitscheMatrix3_3]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = \int_{\Gamma_e} \alpha \, N_a \, N_b \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, N_b(x_q) $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_5.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix3_3]], [[DiffusionNitscheMatrix3_8]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_7( &
    testCellElemsd, trialCellElemsd, facetElemsd, alpha, ansCoeff, scale, &
    addContribution, ans, nrow, ncol)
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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the penalty matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `testCellElemsd%nns` rows and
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
! summary: Scale and add the penalty matrix from cell and facet shape data,
!   constant alpha
!
! Adds the penalty matrix of one face of a cell to `ans`. The penalty
! matrix `M` is the matrix of [[DiffusionNitscheMatrix3_4]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * M`.
! - If `addContribution` is false, `ans = scale * M`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The number of test and trial functions can differ. The matrix has
! `testCellElemsd%nns` rows and `trialCellElemsd%nns` columns.
!
! The method changes only `ans(1:nrow, 1:ncol)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{ab} \leftarrow c \, A_{ab} + s \, M_{ab} $$
!
!   $$ M_{ab} = \alpha \int_{\Gamma_e} N_a \, N_b \, \mathrm{d}s
!   \approx \alpha \sum_q W_q \, N_a(x_q) \, N_b(x_q) $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 5](|base|DiffusionNitscheMatrix/examples/DiffusionNitscheMatrix3__test_5.F90)
!   with unequal numbers of test and trial functions
!
! See also: [[DiffusionNitscheMatrix3_4]], [[DiffusionNitscheMatrix3_7]]

INTERFACE DiffusionNitscheMatrix3_
  MODULE PURE SUBROUTINE DiffusionNitscheMatrix3_8( &
    testCellElemsd, trialCellElemsd, facetElemsd, alpha, ansCoeff, scale, &
    addContribution, ans, nrow, ncol)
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
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the penalty matrix, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! matrix to update, at least `testCellElemsd%nns` rows and
    !! `trialCellElemsd%nns` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`;
    !! `nrow` is `testCellElemsd%nns`, `ncol` is `trialCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheMatrix3_8
END INTERFACE DiffusionNitscheMatrix3_

END MODULE DiffusionNitscheMatrix_Method
