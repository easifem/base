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
! summary: Nitsche vectors of a face for diffusion problems
!
! Each method returns the vector of one Dirichlet face of a cell. The
! vectors contain the prescribed value `g` of the Dirichlet condition.
!
! - [[DiffusionNitscheVector1_]] returns the consistency vector.
!
!   $$ V_{a} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, g \,
!   \mathrm{d}s $$
!
! - [[DiffusionNitscheVector2_]] returns the penalty vector.
!
!   $$ V_{a} = \int_{\Gamma_e} \alpha \, N_a \, g \, \mathrm{d}s $$
!
! Here `a` is the test function. \(\Gamma_e\) is the face, \(\mathbf{n}\)
! its outward normal, \(k\) the diffusion coefficient and \(\alpha\) the
! penalty.
!
! The methods return the plain integrals. The caller applies the symmetry
! parameter of the Nitsche method.
!
! Some overloads of each method take `ansCoeff`, `scale` and
! `addContribution`. They can scale the vector and add it to `ans`.
!
! See also: [[DiffusionNitscheMatrix_Method]]

MODULE DiffusionNitscheVector_Method
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: FaceFEWorkData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: DiffusionNitscheVector1_
PUBLIC :: DiffusionNitscheVector2_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Consistency vector of a face, k at the face points
!
! Returns the consistency vector of one face of a cell. The face is a
! Dirichlet face of the Nitsche method. Row `a` is the test function. It
! runs over the shape functions of the cell.
!
! The caller gives `g` at the quadrature points of the face. If `g` is
! the interpolation of nodal values, the vector equals the matrix of
! [[DiffusionNitscheMatrix2_]] times these nodal values.
!
! The weight of a face point is `js * ws * thickness` of
! `obj%facetElemsd`. The normal is `obj%facetElemsd%normal`.
!
! The method overwrites `ans(1:tsize)`. It does not allocate.
!
!
! Formula:
!
!   $$ V_{a} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, g \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, g_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector1__test_1.F90)
!
! See also: [[DiffusionNitscheVector1_3]], [[DiffusionNitscheVector1_2]],
! [[DiffusionNitscheMatrix2_]]

INTERFACE DiffusionNitscheVector1_
  MODULE PURE SUBROUTINE DiffusionNitscheVector1_1( &
    obj, k, g, ans, tsize)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! consistency vector, `SIZE(ans)` is at least `obj%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheVector1_1
END INTERFACE DiffusionNitscheVector1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Consistency vector of a face, constant k
!
! Returns the consistency vector of one face of a cell, for a constant
! diffusion coefficient.
! It is the same vector as [[DiffusionNitscheVector1_1]] with `k`
! equal at every face point.
!
! The method overwrites `ans(1:tsize)`. It does not allocate.
!
! Formula:
!   $$ V_{a} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, g \,
!   \mathrm{d}s \approx k \sum_q W_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, g_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector1__test_1.F90)
!
! See also: [[DiffusionNitscheVector1_1]], [[DiffusionNitscheVector1_4]]

INTERFACE DiffusionNitscheVector1_
  MODULE PURE SUBROUTINE DiffusionNitscheVector1_2( &
    obj, k, g, ans, tsize)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! consistency vector, `SIZE(ans)` is at least `obj%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheVector1_2
END INTERFACE DiffusionNitscheVector1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Consistency vector from cell and facet shape data,
!   k at the face points
!
! Returns the consistency vector of one face of a cell. It takes the shape
! data of the test functions and the face as two arguments.
!
! The method reads `dNdXt` from `testCellElemsd`. The weight of a face
! point is `js * ws * thickness` of `facetElemsd`. The normal is
! `facetElemsd%normal`.
!
! The method overwrites `ans(1:tsize)`. It does not allocate.
!
! Formula:
!   $$ V_{a} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, g \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, g_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector1__test_1.F90)
!
! See also: [[DiffusionNitscheVector1_1]], [[DiffusionNitscheVector1_4]]

INTERFACE DiffusionNitscheVector1_
  MODULE PURE SUBROUTINE DiffusionNitscheVector1_3( &
    testCellElemsd, facetElemsd, k, g, ans, tsize)
    TYPE(ElemshapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemshapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! consistency vector, `SIZE(ans)` is at least `testCellElemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `testCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheVector1_3
END INTERFACE DiffusionNitscheVector1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Consistency vector from cell and facet shape data,
!   constant k
!
! Returns the consistency vector of one face of a cell, for a constant
! diffusion coefficient.
! It is the same vector as [[DiffusionNitscheVector1_3]] with `k`
! equal at every face point.
!
! The method reads `dNdXt` from `testCellElemsd`. The weight of a face
! point is `js * ws * thickness` of `facetElemsd`. The normal is
! `facetElemsd%normal`.
!
! The method overwrites `ans(1:tsize)`. It does not allocate.
!
! Formula:
!
!   $$ V_{a} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, g \,
!   \mathrm{d}s \approx k \sum_q W_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, g_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector1__test_1.F90)
!
! See also: [[DiffusionNitscheVector1_2]], [[DiffusionNitscheVector1_3]]

INTERFACE DiffusionNitscheVector1_
  MODULE PURE SUBROUTINE DiffusionNitscheVector1_4( &
    testCellElemsd, facetElemsd, k, g, ans, tsize)
    TYPE(ElemshapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemshapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! consistency vector, `SIZE(ans)` is at least `testCellElemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `testCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheVector1_4
END INTERFACE DiffusionNitscheVector1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the consistency vector of a face,
!   k at the face points
!
! Adds the consistency vector of one face of a cell to `ans`. The
! consistency vector `V` is the vector of [[DiffusionNitscheVector1_1]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * V`.
! - If `addContribution` is false, `ans = scale * V`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:tsize)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{a} \leftarrow c \, A_{a} + s \, V_{a} $$
!
!   $$ V_{a} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, g \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, g_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 2](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector1__test_2.F90)
!
! See also: [[DiffusionNitscheVector1_1]], [[DiffusionNitscheVector1_6]]

INTERFACE DiffusionNitscheVector1_
  MODULE PURE SUBROUTINE DiffusionNitscheVector1_5( &
    obj, k, g, ansCoeff, scale, &
    addContribution, ans, tsize)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the consistency vector, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! vector to update, `SIZE(ans)` is at least `obj%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheVector1_5
END INTERFACE DiffusionNitscheVector1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the consistency vector of a face,
!   constant k
!
! Adds the consistency vector of one face of a cell to `ans`. The
! consistency vector `V` is the vector of [[DiffusionNitscheVector1_2]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * V`.
! - If `addContribution` is false, `ans = scale * V`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:tsize)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{a} \leftarrow c \, A_{a} + s \, V_{a} $$
!
!   $$ V_{a} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, g \,
!   \mathrm{d}s \approx k \sum_q W_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, g_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 2](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector1__test_2.F90)
!
! See also: [[DiffusionNitscheVector1_2]], [[DiffusionNitscheVector1_5]]

INTERFACE DiffusionNitscheVector1_
  MODULE PURE SUBROUTINE DiffusionNitscheVector1_6( &
    obj, k, g, ansCoeff, scale, &
    addContribution, ans, tsize)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the consistency vector, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! vector to update, `SIZE(ans)` is at least `obj%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheVector1_6
END INTERFACE DiffusionNitscheVector1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the consistency vector from cell and facet shape
!   data, k at the face points
!
! Adds the consistency vector of one face of a cell to `ans`. The
! consistency vector `V` is the vector of [[DiffusionNitscheVector1_3]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * V`.
! - If `addContribution` is false, `ans = scale * V`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:tsize)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{a} \leftarrow c \, A_{a} + s \, V_{a} $$
!
!   $$ V_{a} = \int_{\Gamma_e} k \nabla N_a \cdot \mathbf{n} \, g \,
!   \mathrm{d}s \approx \sum_q W_q \, k_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, g_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 2](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector1__test_2.F90)
!
! See also: [[DiffusionNitscheVector1_3]], [[DiffusionNitscheVector1_8]]

INTERFACE DiffusionNitscheVector1_
  MODULE PURE SUBROUTINE DiffusionNitscheVector1_7( &
    testCellElemsd, facetElemsd, k, g, ansCoeff, scale, &
    addContribution, ans, tsize)
    TYPE(ElemshapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemshapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k(:)
    !! diffusion coefficient at the quadrature points of the face,
    !! `SIZE(k)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the consistency vector, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! vector to update, `SIZE(ans)` is at least `testCellElemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `testCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheVector1_7
END INTERFACE DiffusionNitscheVector1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector1_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the consistency vector from cell and facet shape
!   data, constant k
!
! Adds the consistency vector of one face of a cell to `ans`. The
! consistency vector `V` is the vector of [[DiffusionNitscheVector1_4]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * V`.
! - If `addContribution` is false, `ans = scale * V`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:tsize)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{a} \leftarrow c \, A_{a} + s \, V_{a} $$
!
!   $$ V_{a} = k \int_{\Gamma_e} \nabla N_a \cdot \mathbf{n} \, g \,
!   \mathrm{d}s \approx k \sum_q W_q \, \nabla N_a(x_q) \cdot
!   \mathbf{n}_q \, g_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 2](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector1__test_2.F90)
!
! See also: [[DiffusionNitscheVector1_4]], [[DiffusionNitscheVector1_7]]

INTERFACE DiffusionNitscheVector1_
  MODULE PURE SUBROUTINE DiffusionNitscheVector1_8( &
    testCellElemsd, facetElemsd, k, g, ansCoeff, scale, &
    addContribution, ans, tsize)
    TYPE(ElemshapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns`, `nsd` and `dNdXt` are used
    TYPE(ElemshapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws`, `thickness` and the
    !! outward `normal` are used
    REAL(DFP), INTENT(IN) :: k
    !! constant diffusion coefficient
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the consistency vector, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! vector to update, `SIZE(ans)` is at least `testCellElemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `testCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheVector1_8
END INTERFACE DiffusionNitscheVector1_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty vector of a face, alpha at the face points
!
! Returns the penalty vector of one face of a cell. The face is a
! Dirichlet face of the Nitsche method. Row `a` is the test function. It
! runs over the shape functions of the cell.
!
! The caller gives `g` at the quadrature points of the face. If `g` is
! the interpolation of nodal values, the vector equals the matrix of
! [[DiffusionNitscheMatrix3_]] times these nodal values.
!
! The weight of a face point is `js * ws * thickness` of
! `obj%facetElemsd`.
!
! The method overwrites `ans(1:tsize)`. It does not allocate.
!
! Formula:
!   $$ V_{a} = \int_{\Gamma_e} \alpha \, N_a \, g \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, g_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector2__test_1.F90)
!
! See also: [[DiffusionNitscheVector2_3]], [[DiffusionNitscheVector2_2]],
! [[DiffusionNitscheMatrix3_]]

INTERFACE DiffusionNitscheVector2_
  MODULE PURE SUBROUTINE DiffusionNitscheVector2_1( &
    obj, alpha, g, ans, tsize)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty at the quadrature points of the face,
    !! `SIZE(alpha)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! penalty vector, `SIZE(ans)` is at least `obj%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheVector2_1
END INTERFACE DiffusionNitscheVector2_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty vector of a face, constant alpha
!
! Returns the penalty vector of one face of a cell, for one penalty
! on the whole face.
! It is the same vector as [[DiffusionNitscheVector2_1]] with `alpha`
! equal at every face point.
!
! The method overwrites `ans(1:tsize)`. It does not allocate.
!
! Formula:
!   $$ V_{a} = \alpha \int_{\Gamma_e} N_a \, g \, \mathrm{d}s
!   \approx \alpha \sum_q W_q \, N_a(x_q) \, g_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector2__test_1.F90)
!
! See also: [[DiffusionNitscheVector2_1]], [[DiffusionNitscheVector2_4]]

INTERFACE DiffusionNitscheVector2_
  MODULE PURE SUBROUTINE DiffusionNitscheVector2_2( &
    obj, alpha, g, ans, tsize)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: alpha
    !! penalty on the face
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! penalty vector, `SIZE(ans)` is at least `obj%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheVector2_2
END INTERFACE DiffusionNitscheVector2_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty vector from cell and facet shape data,
!   alpha at the face points
!
! Returns the penalty vector of one face of a cell. It takes the shape
! data of the test functions and the face as two arguments.
!
! The method reads `N` from `testCellElemsd`. The weight of a face point
! is `js * ws * thickness` of `facetElemsd`.
!
! The method overwrites `ans(1:tsize)`. It does not allocate.
!
! Formula:
!   $$ V_{a} = \int_{\Gamma_e} \alpha \, N_a \, g \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, g_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector2__test_1.F90)
!
! See also: [[DiffusionNitscheVector2_1]], [[DiffusionNitscheVector2_4]]

INTERFACE DiffusionNitscheVector2_
  MODULE PURE SUBROUTINE DiffusionNitscheVector2_3( &
    testCellElemsd, facetElemsd, alpha, g, ans, tsize)
    TYPE(ElemshapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemshapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws` and `thickness` are used
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty at the quadrature points of the face,
    !! `SIZE(alpha)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! penalty vector, `SIZE(ans)` is at least `testCellElemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `testCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheVector2_3
END INTERFACE DiffusionNitscheVector2_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty vector from cell and facet shape data,
!   constant alpha
!
! Returns the penalty vector of one face of a cell, for one penalty
! on the whole face.
! It is the same vector as [[DiffusionNitscheVector2_3]] with `alpha`
! equal at every face point.
!
! The method reads `N` from `testCellElemsd`. The weight of a face point
! is `js * ws * thickness` of `facetElemsd`.
!
! The method overwrites `ans(1:tsize)`. It does not allocate.
!
! Formula:
!   $$ V_{a} = \alpha \int_{\Gamma_e} N_a \, g \, \mathrm{d}s
!   \approx \alpha \sum_q W_q \, N_a(x_q) \, g_q $$
!
! Examples
!
! - [test 1](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector2__test_1.F90)
!
! See also: [[DiffusionNitscheVector2_2]], [[DiffusionNitscheVector2_3]]

INTERFACE DiffusionNitscheVector2_
  MODULE PURE SUBROUTINE DiffusionNitscheVector2_4( &
    testCellElemsd, facetElemsd, alpha, g, ans, tsize)
    TYPE(ElemshapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemshapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws` and `thickness` are used
    REAL(DFP), INTENT(IN) :: alpha
    !! penalty on the face
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! penalty vector, `SIZE(ans)` is at least `testCellElemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `testCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheVector2_4
END INTERFACE DiffusionNitscheVector2_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the penalty vector of a face,
!   alpha at the face points
!
! Adds the penalty vector of one face of a cell to `ans`. The
! penalty vector `V` is the vector of [[DiffusionNitscheVector2_1]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * V`.
! - If `addContribution` is false, `ans = scale * V`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:tsize)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{a} \leftarrow c \, A_{a} + s \, V_{a} $$
!
!   $$ V_{a} = \int_{\Gamma_e} \alpha \, N_a \, g \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, g_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 2](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector2__test_2.F90)
!
! See also: [[DiffusionNitscheVector2_1]], [[DiffusionNitscheVector2_6]]

INTERFACE DiffusionNitscheVector2_
  MODULE PURE SUBROUTINE DiffusionNitscheVector2_5( &
    obj, alpha, g, ansCoeff, scale, &
    addContribution, ans, tsize)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty at the quadrature points of the face,
    !! `SIZE(alpha)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the penalty vector, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! vector to update, `SIZE(ans)` is at least `obj%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheVector2_5
END INTERFACE DiffusionNitscheVector2_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the penalty vector of a face,
!   constant alpha
!
! Adds the penalty vector of one face of a cell to `ans`. The
! penalty vector `V` is the vector of [[DiffusionNitscheVector2_2]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * V`.
! - If `addContribution` is false, `ans = scale * V`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:tsize)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{a} \leftarrow c \, A_{a} + s \, V_{a} $$
!
!   $$ V_{a} = \alpha \int_{\Gamma_e} N_a \, g \, \mathrm{d}s
!   \approx \alpha \sum_q W_q \, N_a(x_q) \, g_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 2](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector2__test_2.F90)
!
! See also: [[DiffusionNitscheVector2_2]], [[DiffusionNitscheVector2_5]]

INTERFACE DiffusionNitscheVector2_
  MODULE PURE SUBROUTINE DiffusionNitscheVector2_6( &
    obj, alpha, g, ansCoeff, scale, &
    addContribution, ans, tsize)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! data of the face; `obj%elemsd` has the cell shape functions at the
    !! face points, `obj%facetElemsd` has `js`, `ws`, `thickness` and the
    !! outward normal
    REAL(DFP), INTENT(IN) :: alpha
    !! penalty on the face
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `obj%facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the penalty vector, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! vector to update, `SIZE(ans)` is at least `obj%elemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `obj%elemsd%nns`
  END SUBROUTINE DiffusionNitscheVector2_6
END INTERFACE DiffusionNitscheVector2_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the penalty vector from cell and facet shape
!   data, alpha at the face points
!
! Adds the penalty vector of one face of a cell to `ans`. The
! penalty vector `V` is the vector of [[DiffusionNitscheVector2_3]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * V`.
! - If `addContribution` is false, `ans = scale * V`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:tsize)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{a} \leftarrow c \, A_{a} + s \, V_{a} $$
!
!   $$ V_{a} = \int_{\Gamma_e} \alpha \, N_a \, g \, \mathrm{d}s
!   \approx \sum_q W_q \, \alpha_q \, N_a(x_q) \, g_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 2](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector2__test_2.F90)
!
! See also: [[DiffusionNitscheVector2_3]], [[DiffusionNitscheVector2_8]]

INTERFACE DiffusionNitscheVector2_
  MODULE PURE SUBROUTINE DiffusionNitscheVector2_7( &
    testCellElemsd, facetElemsd, alpha, g, ansCoeff, scale, &
    addContribution, ans, tsize)
    TYPE(ElemshapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemshapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws` and `thickness` are used
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty at the quadrature points of the face,
    !! `SIZE(alpha)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the penalty vector, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! vector to update, `SIZE(ans)` is at least `testCellElemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `testCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheVector2_7
END INTERFACE DiffusionNitscheVector2_

!----------------------------------------------------------------------------
!                                            DiffusionNitscheVector2_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Scale and add the penalty vector from cell and facet shape
!   data, constant alpha
!
! Adds the penalty vector of one face of a cell to `ans`. The
! penalty vector `V` is the vector of [[DiffusionNitscheVector2_4]].
!
! - If `addContribution` is true, `ans = ansCoeff * ans + scale * V`.
! - If `addContribution` is false, `ans = scale * V`. The method ignores
!   `ansCoeff` and the old values of `ans`.
!
! The method changes only `ans(1:tsize)`. It does not allocate.
! Set `ans` before the call if `addContribution` is true.
!
! Formula:
!   $$ A_{a} \leftarrow c \, A_{a} + s \, V_{a} $$
!
!   $$ V_{a} = \alpha \int_{\Gamma_e} N_a \, g \, \mathrm{d}s
!   \approx \alpha \sum_q W_q \, N_a(x_q) \, g_q $$
!
! Here \(A\) is `ans`, \(c\) is `ansCoeff` and \(s\) is `scale`.
!
! Examples
!
! - [test 2](|base|DiffusionNitscheVector/examples/DiffusionNitscheVector2__test_2.F90)
!
! See also: [[DiffusionNitscheVector2_4]], [[DiffusionNitscheVector2_7]]

INTERFACE DiffusionNitscheVector2_
  MODULE PURE SUBROUTINE DiffusionNitscheVector2_8( &
    testCellElemsd, facetElemsd, alpha, g, ansCoeff, scale, &
    addContribution, ans, tsize)
    TYPE(ElemshapeData_), INTENT(IN) :: testCellElemsd
    !! shape data of the test functions of the cell at the face points,
    !! `nns` and `N` are used
    TYPE(ElemshapeData_), INTENT(IN) :: facetElemsd
    !! shape data of the face, `nips`, `js`, `ws` and `thickness` are used
    REAL(DFP), INTENT(IN) :: alpha
    !! penalty on the face
    REAL(DFP), INTENT(IN) :: g(:)
    !! prescribed value at the quadrature points of the face,
    !! `SIZE(g)` is at least `facetElemsd%nips`
    REAL(DFP), INTENT(IN) :: ansCoeff
    !! coefficient of the old `ans`, used only if `addContribution` is true
    REAL(DFP), INTENT(IN) :: scale
    !! factor of the penalty vector, always used
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add to `ansCoeff * ans`; if false, overwrite `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! vector to update, `SIZE(ans)` is at least `testCellElemsd%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, `testCellElemsd%nns`
  END SUBROUTINE DiffusionNitscheVector2_8
END INTERFACE DiffusionNitscheVector2_

END MODULE DiffusionNitscheVector_Method
