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
! date: 2021-03-04
! summary: Set the physical part of ElemShapeData_ and STElemShapeData_
!
! These routines fill the data that depend on the physical element.
! They set the following data.
!
! - The Jacobian and its determinant `js`.
! - The derivatives `dNdXt`, `dNTdXt` and `dNTdt`.
! - The coordinates of the quadrature points.
! - The thickness.
! - The unit normal of a facet.
!
! The reference data `N`, `dNdXi` and `ws` must exist first.
! For example, call [[LagrangeElemShapeData]] to create them.

MODULE ElemshapeData_SetMethods
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: ElemshapeDataPointer_
USE BaseType, ONLY: STElemshapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: Set
PUBLIC :: SetBarycentricCoord
PUBLIC :: SetJacobian
PUBLIC :: SetJs
PUBLIC :: SetNormal
PUBLIC :: SetThickness
PUBLIC :: SetdNTdXt
PUBLIC :: SetdNTdt
PUBLIC :: SetdNdXt

!----------------------------------------------------------------------------
!                                                          SetNormal@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the unit normal of a facet at quadrature points
!
! Sets the unit normal `obj%normal(1:3, ips)` of a facet.
! It uses the Jacobian `J = obj%jacobian(:, :, ips)` and `js`.
!
! For a line in 2D, `xidim = 1` and the second vector is the unit vector
! `e_z`. Walk along the edge from its first node to its second node.
! Then the normal points to the right.
!
! @note
! Set `jacobian` and `js` first, see [[elemsd_SetJacobian]] and
! [[elemsd_SetJs]].
! @endnote
!
! @warning
! Use this routine only for lines in 2D or surfaces in 3D.
! These cases have `(nsd, xidim)` equal to `(2, 1)` or `(3, 2)`.
! Use nondegenerate facets with nonzero `js`.
!
! Point facets and lines in 3D are unsupported.
! They can produce zero or non-unit normals without a diagnostic.
! For a point facet, `xidim = 0`, the normal is zero.
! Its sign needs the cell; [[elemsd_Set2]] sets this normal.
! For supported facets, the caller must ensure outward node ordering.
! Do not use this routine for cells. See easifem/base#534.
! @endwarning
!
! Changes:
!   - 2026-12-11: The normal of a point facet is zero, not undefined.
!   - 2026-11-21: Document normal dimensions and orientation constraints.
!
! Formula:
!   $$ normal = \frac{J(:, 1) \times J(:, 2)}{js} $$
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetNormal_test_1.F90) bottom and
! right edges of a rectangle
!

INTERFACE SetNormal
  MODULE PURE SUBROUTINE elemsd_SetNormal(obj)
    CLASS(ElemshapeData_), INTENT(INOUT) :: obj
    !! element shape data
  END SUBROUTINE elemsd_SetNormal
END INTERFACE SetNormal

!----------------------------------------------------------------------------
!                                                     SetThickness@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the thickness at quadrature points
!
! Sets the thickness `obj%thickness(1:nips)` at the quadrature points.
! It interpolates the nodal thickness `val` with `N`.
! It uses the first `MIN(SIZE(val), SIZE(N, 1))` nodes.
!
! Formula:
!   $$ thickness = val \cdot N $$
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetThickness_test_1.F90)
! first block
! - [test 2](|base|ElemshapeData/examples/SetThickness_test_2.F90)
! arrays larger than the stored data
!
! See also: [[stsd_SetThickness]]

INTERFACE SetThickness
  MODULE PURE SUBROUTINE elemsd_SetThickness(obj, val, N)
    CLASS(ElemshapeData_), INTENT(INOUT) :: obj
    !! element shape data
    REAL(DFP), INTENT(IN) :: val(:)
    !! nodal thickness, val(nns)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions at quadrature points, N(nns, nips)
    !! The number of columns is at least `obj%nips`.
  END SUBROUTINE elemsd_SetThickness
END INTERFACE SetThickness

!----------------------------------------------------------------------------
!                                                       SetThickness@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the thickness at quadrature points from space-time nodal values
!
! Sets the thickness `obj%thickness` from space-time nodal values `val`.
! It interpolates `val` in time with `T`, then in space with `N`.
! It uses the first `MIN(SIZE(val, 2), SIZE(T))` time nodes.
!
! Formula:
!   $$ thickness = (val \cdot T) \cdot N $$
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetThickness_test_1.F90)
! second block
! - [test 2](|base|ElemshapeData/examples/SetThickness_test_2.F90)
! arrays larger than the stored data
!
! See also: [[elemsd_SetThickness]]

INTERFACE SetThickness
  MODULE PURE SUBROUTINE stsd_SetThickness(obj, val, N, T)
    CLASS(STElemshapeData_), INTENT(INOUT) :: obj
    !! space-time shape data at one time point
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! space-time nodal thickness, val(nns, nnt)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions at spatial quadrature points, N(nns, nips)
    REAL(DFP), INTENT(IN) :: T(:)
    !! time shape functions at the time point, T(nnt)
  END SUBROUTINE stsd_SetThickness
END INTERFACE SetThickness

!----------------------------------------------------------------------------
!                                                SetBarycentricCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the physical coordinates of quadrature points
!
! Sets the coordinates `obj%coord(1:nsd, 1:nips)` of the quadrature
! points. It interpolates the nodal coordinates `val` with `N`.
! It uses the first `MIN(SIZE(val, 2), SIZE(N, 1))` nodes.
! Extra coordinate columns or shape-function rows do not contribute.
! With no shared nodes, it sets the coordinates to zero.
!
! Changes:
!   - 2026-11-21: Clip interpolation to the shared node count.
!
! Formula:
! For `m = MIN(SIZE(val, 2), SIZE(N, 1))`,
!   $$ coord = val(:, 1:m) \cdot N(1:m, :) $$
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetBarycentricCoord_test_1.F90)
! first block
!
! - [test 2](|base|ElemshapeData/examples/SetBarycentricCoord_test_2.F90)
!
! See also: [[stsd_SetBarycentricCoord]]

INTERFACE SetBarycentricCoord
  MODULE PURE SUBROUTINE elemsd_SetBarycentricCoord(obj, val, N)
    CLASS(ElemshapeData_), INTENT(INOUT) :: obj
    !! element shape data
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! nodal coordinates; only nodes shared with `N` contribute
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions; at least `obj%nips` columns are required
    !! Use this to interpolate with a non-isoparametric basis.
  END SUBROUTINE elemsd_SetBarycentricCoord
END INTERFACE SetBarycentricCoord

!----------------------------------------------------------------------------
!                                                SetBarycentricCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the coordinates of quadrature points from space-time nodes
!
! Sets the coordinates `obj%coord` from space-time nodal coordinates
! `val`. It interpolates `val` in time with `T`, then in space with `N`.
! The spatial interpolation uses only nodes shared by `val` and `N`.
! It follows [[elemsd_SetBarycentricCoord]] for the spatial node count.
!
! Changes:
!   - 2026-11-21: Clip spatial interpolation to the shared node count.
!
! Formula:
!   $$ coord = (val \cdot T) \cdot N $$
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetBarycentricCoord_test_1.F90)
! second block
!
! - [test 2](|base|ElemshapeData/examples/SetBarycentricCoord_test_2.F90)
!
! See also: [[elemsd_SetBarycentricCoord]]

INTERFACE SetBarycentricCoord
  MODULE PURE SUBROUTINE stsd_SetBarycentricCoord(obj, val, N, T)
    CLASS(STElemshapeData_), INTENT(INOUT) :: obj
    !! space-time shape data at one time point
    REAL(DFP), INTENT(IN) :: val(:, :, :)
    !! space-time nodal coordinates, val(nsd, nns, nnt)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions at quadrature points, N(nns, nips)
    REAL(DFP), INTENT(IN) :: T(:)
    !! time shape functions at the time point, T(nnt)
  END SUBROUTINE stsd_SetBarycentricCoord
END INTERFACE SetBarycentricCoord

!----------------------------------------------------------------------------
!                                                              SetJs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the Jacobian determinant js at quadrature points
!
! Sets `obj%js` from `obj%jacobian`, like [[elemsd_SetJs2]].
! Set the Jacobian first, see [[elemsd_SetJacobian]].
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetJs_test_1.F90) first and
! second blocks, cell and facet
!
! See also: [[elemsd_SetJs2]]

INTERFACE SetJs
  MODULE PURE SUBROUTINE elemsd_SetJs(obj)
    CLASS(ElemshapeData_), INTENT(INOUT) :: obj
    !! element shape data
  END SUBROUTINE elemsd_SetJs
END INTERFACE SetJs

!----------------------------------------------------------------------------
!                                                            SetJs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Compute the Jacobian determinant js from the Jacobian
!
! Sets `js(1:nips)` from `jacobian(1:nsd, 1:xidim, 1:nips)`.
! The rule depends on the element:
!
! - For a cell, `nsd = xidim` and `js = det(J)`.
! - For a curve, `xidim = 1` and `js = |J(:, 1)|`.
! - For a surface in 3D, `xidim = 2` and `js = |J(:, 1) x J(:, 2)|`.
! - For a point, `xidim = 0` and `js = 1`.
!
! Changes:
!   - 2026-12-11: Set `js = 1` for a point.
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetJs_test_1.F90) third block,
! surface in 3D
! - [test 2](|base|ElemshapeData/examples/SetJs_test_2.F90) point facet
!
! See also: [[elemsd_SetJs]]

INTERFACE SetJs
  MODULE PURE SUBROUTINE elemsd_SetJs2(jacobian, js, nsd, xidim, nips)
    REAL(DFP), INTENT(IN) :: jacobian(:, :, :)
    !! Jacobian, jacobian(nsd, xidim, nips)
    REAL(DFP), INTENT(INOUT) :: js(:)
    !! Jacobian measure, `js(nips)`
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    INTEGER(I4B), INTENT(IN) :: xidim
    !! dimension of the reference element
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of quadrature points
  END SUBROUTINE elemsd_SetJs2
END INTERFACE SetJs

!----------------------------------------------------------------------------
!                                                          SetdNdXt@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the derivatives of shape functions with respect to x
!
! Sets `obj%dNdXt` from `obj%dNdXi` and `obj%jacobian`, like
! [[elemsd_SetdNdXt2]]. Set the Jacobian first.
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetdNdXt_test_1.F90) first and
! second blocks, cell and facet
!
! See also: [[elemsd_SetdNdXt2]], [[elemsd_SetJacobian]]

INTERFACE SetdNdXt
  MODULE PURE SUBROUTINE elemsd_SetdNdXt(obj)
    CLASS(ElemshapeData_), INTENT(INOUT) :: obj
    !! element shape data
  END SUBROUTINE elemsd_SetdNdXt
END INTERFACE SetdNdXt

!----------------------------------------------------------------------------
!                                                          SetdNdXt@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Compute the derivatives of shape functions with respect to x
!
! Computes `dNdXt` from `dNdXi` and the Jacobian `J = jacobian(:, :, ips)`.
!
! If `nsd /= xidim`, the element is a facet. The inverse of the Jacobian
! does not exist, so it sets `dNdXt` to zero.
!
! Formula:
!   $$ dNdXt(:, :, ips) = dNdXi(:, :, ips) \, J^{-1}, \quad nsd = xidim $$
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetdNdXt_test_1.F90) third block
!
! See also: [[elemsd_SetdNdXt]]

INTERFACE SetdNdXt
  MODULE PURE SUBROUTINE elemsd_SetdNdXt2(dNdXt, dNdXi, jacobian, &
                                          xidim, nsd, nips, nns)
    REAL(DFP), INTENT(INOUT) :: dNdXt(:, :, :)
    !! derivatives with respect to x, `dNdXt(nns, nsd, nips)`
    REAL(DFP), INTENT(IN) :: dNdXi(:, :, :)
    !! derivatives with respect to xi, `dNdXi(nns, xidim, nips)`
    REAL(DFP), INTENT(IN) :: jacobian(:, :, :)
    !! Jacobian, jacobian(nsd, xidim, nips)
    INTEGER(I4B), INTENT(IN) :: xidim
    !! dimension of the reference element
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of quadrature points
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes
  END SUBROUTINE elemsd_SetdNdXt2
END INTERFACE SetdNdXt

!----------------------------------------------------------------------------
!                                                      SetJacobian@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the Jacobian of the map from reference to physical element
!
! Sets `obj%jacobian` at each quadrature point.
! The Jacobian is `dx_i / dxi_k`, computed from the nodal coordinates
! `val`. It uses only the first `MIN(SIZE(val, 2), obj%nns)` nodes.
!
! Formula:
!   $$ jacobian(i, k, ips) = \sum_I val(i, I) \, dNdXi(I, k, ips) $$
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetJacobian_test_1.F90)
! first and second blocks, cell and facet
!
! See also: [[stsd_SetJacobian]]

INTERFACE SetJacobian
  MODULE PURE SUBROUTINE elemsd_SetJacobian(obj, val, dNdXi)
    CLASS(ElemshapeData_), INTENT(INOUT) :: obj
    !! element shape data
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! nodal coordinates, val(nsd, nns)
    REAL(DFP), INTENT(IN) :: dNdXi(:, :, :)
    !! local derivatives of shape functions, `dNdXi(nns, xidim, nips)`
  END SUBROUTINE elemsd_SetJacobian
END INTERFACE SetJacobian

!----------------------------------------------------------------------------
!                                                      SetJacobian@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the Jacobian from space-time nodal coordinates
!
! Sets `obj%jacobian` from space-time nodal coordinates `val`.
! It interpolates `val` in time with `T` first.
! Then it works like [[elemsd_SetJacobian]].
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetJacobian_test_1.F90) third block
!
! See also: [[elemsd_SetJacobian]]

INTERFACE SetJacobian
  MODULE PURE SUBROUTINE stsd_SetJacobian(obj, val, dNdXi, T)
    CLASS(STElemshapeData_), INTENT(INOUT) :: obj
    !! space-time shape data at one time point
    REAL(DFP), INTENT(IN) :: val(:, :, :)
    !! space-time nodal coordinates, val(nsd, nns, nnt)
    REAL(DFP), INTENT(IN) :: dNdXi(:, :, :)
    !! local derivatives of space shape functions, `dNdXi(nns, xidim, nips)`
    REAL(DFP), INTENT(IN) :: T(:)
    !! time shape functions at the time point, `T(nnt)`
  END SUBROUTINE stsd_SetJacobian
END INTERFACE SetJacobian

!----------------------------------------------------------------------------
!                                                         SetdNTdt@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the time derivative of space-time shape functions
!
! Sets `obj%dNTdt(I, a, ips)`, the time derivative of `N_I T_a` at a
! fixed physical point. `val` holds the space-time nodal coordinates.
!
! The mesh velocity `v` at the quadrature point comes from `val`.
! For a mesh that does not move, `v` is zero.
!
! @note
! Set `jt`, `dTdTheta` and `dNTdXt` first, see [[stsd_SetdNTdXt]].
! @endnote
!
! Formula:
!   $$ v = \sum_I \sum_a val(:, I, a) \frac{1}{jt}
!   \frac{dT_a}{d\theta} N_I $$
!   $$ dNTdt(I, a, ips) = \frac{N_I}{jt} \frac{dT_a}{d\theta}
!   - \sum_k dNTdXt(I, a, k, ips) \, v_k $$
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetdNTdt_test_1.F90)
! fixed mesh
! - [test 2](|base|ElemshapeData/examples/SetdNTdXt_test_2.F90)
! arrays larger than the stored data
!
! See also: [[stsd_SetdNTdXt]]

INTERFACE SetdNTdt
  MODULE PURE SUBROUTINE stsd_SetdNTdt(obj, val)
    CLASS(STElemshapeData_), INTENT(INOUT) :: obj
    !! space-time shape data at one time point
    REAL(DFP), INTENT(IN) :: val(:, :, :)
    !! space-time nodal coordinates, val(nsd, nns, nnt)
  END SUBROUTINE stsd_SetdNTdt
END INTERFACE SetdNTdt

!----------------------------------------------------------------------------
!                                                          SetdNTdXt@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the space derivatives of space-time shape functions
!
! Sets `obj%dNTdXt`, the space derivatives of `N_I T_a`.
! It sets `obj%dNTdXt(1:nns, 1:nnt, 1:nsd, 1:nips)`. It reallocates the
! array only when it is too small.
! Set the Jacobian first.
!
! If `nsd /= xidim`, it sets these values to zero.
!
! Formula:
!   $$ dNTdXt(I, a, k, ips) = \frac{\partial N_I}{\partial x_k} T_a,
!   \quad \frac{\partial N}{\partial x} = dNdXi \, J^{-1} $$
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/SetdNTdXt_test_1.F90)
! line element in space and time
! - [test 2](|base|ElemshapeData/examples/SetdNTdXt_test_2.F90)
! arrays larger than the stored data
!
! See also: [[stsd_SetdNTdt]]

INTERFACE SetdNTdXt
  MODULE PURE SUBROUTINE stsd_SetdNTdXt(obj)
    CLASS(STElemshapeData_), INTENT(INOUT) :: obj
    !! space-time shape data at one time point
  END SUBROUTINE stsd_SetdNTdXt
END INTERFACE SetdNTdXt

!----------------------------------------------------------------------------
!                                                                Set@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the physical shape data of a cell
!
! Sets the physical shape data of a cell from its nodal coordinates
! `val`. It does these steps in order:
!
! 1. Sets the Jacobian, see [[elemsd_SetJacobian]].
! 2. Sets `js`, see [[elemsd_SetJs]].
! 3. Sets `dNdXt`, see [[elemsd_SetdNdXt]].
! 4. Sets the coordinates of quadrature points, see
!    [[elemsd_SetBarycentricCoord]].
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/Set_test_1.F90) first block
! - [test 2](|base|ElemshapeData/examples/SetBarycentricCoord_test_2.F90)
!
! See also: [[elemsd_Set2]], [[stelemsd_Set1]]

INTERFACE Set
  MODULE PURE SUBROUTINE elemsd_Set1(obj, val, N, dNdXi)
    CLASS(ElemshapeData_), INTENT(INOUT) :: obj
    !! element shape data
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! nodal coordinates, val(nsd, nns)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions at quadrature points, `N(nns, nips)`
    REAL(DFP), INTENT(IN) :: dNdXi(:, :, :)
    !! local derivatives of shape functions, `dNdXi(nns, xidim, nips)`
  END SUBROUTINE elemsd_Set1
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                Set@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the physical shape data of a cell and one of its facets
!
! Sets the physical shape data of a cell and of one of its facets.
!
! 1. Sets the cell data like [[elemsd_Set1]].
! 2. Sets the Jacobian, `js` and coordinates of the facet.
! 3. Sets the unit normal of the facet, see [[elemsd_SetNormal]].
! 4. Copies `normal`, `js` and `ws` of the facet to the cell.
!
! The last step lets integrals on the facet use the cell shape
! functions.
!
! The facet of a line cell is a point, with `xidim = 0`. Its normal is the
! unit tangent of the line, pointing away from the center of the cell.
!
! @note
! `cellobj` must hold the cell shape data at the facet quadrature points.
! Then `cellobj%nips` equals `facetobj%nips`.
! @endnote
!
! Changes:
!   - 2026-12-11: Set the normal of a point facet.
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/Set_test_1.F90) second block
! - [test 3](|base|ElemshapeData/examples/Set_test_3.F90) end points of a
! line
!
! See also: [[elemsd_Set1]], [[elemsd_Set3]]

INTERFACE Set
  MODULE PURE SUBROUTINE elemsd_Set2( &
    facetobj, cellobj, cellval, facetval, cellN, celldNdXi, facetN, &
    facetdNdXi)
    CLASS(ElemshapeData_), INTENT(INOUT) :: facetobj
    !! facet element shape data
    CLASS(ElemshapeData_), INTENT(INOUT) :: cellobj
    !! cell element shape data
    REAL(DFP), INTENT(IN) :: cellval(:, :)
    !! nodal coordinates of the cell, `cellval(nsd, nns)`
    REAL(DFP), INTENT(IN) :: facetval(:, :)
    !! nodal coordinates of the facet, `facetval(nsd, nns)`
    REAL(DFP), INTENT(IN) :: cellN(:, :)
    !! cell shape functions at the facet quadrature points
    REAL(DFP), INTENT(IN) :: facetN(:, :)
    !! facet shape functions at the facet quadrature points
    REAL(DFP), INTENT(IN) :: celldNdXi(:, :, :)
    !! local derivatives of cell shape functions at the facet points
    REAL(DFP), INTENT(IN) :: facetdNdXi(:, :, :)
    !! local derivatives of facet shape functions
  END SUBROUTINE elemsd_Set2
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                Set@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the physical shape data of two cells that share a facet
!
! Sets the physical shape data of two cells that share a facet.
! It works like [[elemsd_Set2]] for the master cell and its facet.
! Then it does the same for the slave cell and its facet.
!
! Examples
!
! - [test 2](|base|ElemshapeData/examples/Set_test_2.F90)
! master and slave cells
!
! See also: [[elemsd_Set2]]

INTERFACE Set
  MODULE PURE SUBROUTINE elemsd_Set3( &
    masterFacetobj, masterCellobj, masterCellval, masterCellN, &
    masterCelldNdXi, masterFacetN, masterFacetdNdXi, masterFacetVal, &
    slaveFacetobj, slaveCellobj, slaveCellval, slaveCellN, slaveCelldNdXi, &
    slaveFacetN, slaveFacetdNdXi, slaveFacetVal)
    CLASS(ElemshapeData_), INTENT(INOUT) :: masterFacetobj
    !! Shape function data for facet element of master cell
    CLASS(ElemshapeData_), INTENT(INOUT) :: masterCellobj
    !! Shape function data for cell element of master cell
    REAL(DFP), INTENT(IN) :: masterCellval(:, :)
    !! Spatial nodal coordinates of master cell
    REAL(DFP), INTENT(IN) :: masterCellN(:, :)
    !! local shape function for geometry of master cell
    REAL(DFP), INTENT(IN) :: masterFacetN(:, :)
    !! Shape function for geometry of master facet element
    REAL(DFP), INTENT(IN) :: masterCelldNdXi(:, :, :)
    !! Local gradient of shape functions for geometry of master cell
    REAL(DFP), INTENT(IN) :: masterFacetdNdXi(:, :, :)
    !! Local gradient of shape functions for geometry of
    !! facet element of master cell
    REAL(DFP), INTENT(IN) :: masterFacetVal(:, :)
    !! master facet xij
    CLASS(ElemshapeData_), INTENT(INOUT) :: slaveFacetobj
    !! Shape function data for facet element of slave cell
    CLASS(ElemshapeData_), INTENT(INOUT) :: slaveCellobj
    !! Shape function data for cell element of slave cell
    REAL(DFP), INTENT(IN) :: slaveCellval(:, :)
    !! Spatial nodal coordinates of cell element of slave cell
    REAL(DFP), INTENT(IN) :: slaveCellN(:, :)
    !! Local shape function for geometry of cell element of slave
    REAL(DFP), INTENT(IN) :: slaveFacetN(:, :)
    !! Local shape function for geometry of facet element of slave
    REAL(DFP), INTENT(IN) :: slaveCelldNdXi(:, :, :)
    !! Local derivative of shape function for geometry of cell element
    !! of slave
    REAL(DFP), INTENT(IN) :: slaveFacetdNdXi(:, :, :)
    !! Local derivative of shape function for geometry of facet element
    !! of slave
    REAL(DFP), INTENT(IN) :: slaveFacetVal(:, :)
    !! slave facet xij
  END SUBROUTINE elemsd_Set3
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                Set@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Set the physical shape data of a space-time element
!
! Sets the physical shape data of a space-time element from its
! space-time nodal coordinates `val`. It does these steps in order:
!
! 1. Sets the Jacobian, see [[stsd_SetJacobian]].
! 2. Sets `js`, see [[elemsd_SetJs]].
! 3. Sets `dNdXt`, see [[elemsd_SetdNdXt]].
! 4. Sets the coordinates, see [[stsd_SetBarycentricCoord]].
! 5. Sets `dNTdXt`, see [[stsd_SetdNTdXt]].
! 6. Sets `dNTdt`, see [[stsd_SetdNTdt]].
!
! @note
! Set `T`, `dTdTheta` and `jt` of `obj` first.
! @endnote
!
! Examples
!
! - [test 2](|base|ElemshapeData/examples/Set_test_2.F90)
! second block, space-time
!
! See also: [[elemsd_Set1]]

INTERFACE Set
  MODULE PURE SUBROUTINE stelemsd_Set1(obj, val, N, T, dNdXi)
    CLASS(STElemshapeData_), INTENT(INOUT) :: obj
    !! space-time shape data at one time point
    REAL(DFP), INTENT(IN) :: val(:, :, :)
    !! space-time nodal coordinates, val(nsd, nns, nnt)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions at quadrature points, N(nns, nips)
    REAL(DFP), INTENT(IN) :: T(:)
    !! time shape functions at the time point, T(nnt)
    REAL(DFP), INTENT(IN) :: dNdXi(:, :, :)
    !! local derivatives of shape functions, `dNdXi(nns, xidim, nips)`
  END SUBROUTINE stelemsd_Set1
END INTERFACE Set

END MODULE ElemshapeData_SetMethods
