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
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Shion Shimizu
! date: 2026-11-17
! summary: PURE routines on plain 3D Voigt arrays
!
! This module holds routines for symmetric second order tensors in
! Voigt form. The tensors are plain arrays.
!
! A tensor is an array `REAL(DFP) :: v(6)`. Its order is
! `[11, 22, 33, 12, 23, 13]`. [[VoigtRank2Tensor_]] and
! [[MaterialJacobian_]] use the same order.
!
! The routines are `PURE`. Only [[GetVoigtVector]] allocates its result.
! Use them in code that keeps tensors in arrays. One example is the
! stress update of a constitutive model at a quadrature point.
!
! The routines do not know whether `v` is strain-like or stress-like.
! [[VoigtTrace]], [[VoigtIdentity]] and [[VoigtDev]] work for both.
! [[VoigtStressNorm]] and [[VoigtSymEigen]] are for stress-like vectors.
! They expect tensor shear components.
! For an engineering strain, use `FrobeniusNorm` and `Eigen` of
! [[VoigtRank2Tensor_]]. They convert the shear entries with the Voigt
! type.
!
! - [[VoigtIdentity]] returns the second order identity.
! - [[VoigtTrace]] and [[VoigtDev]] return the trace and the deviatoric
!   part.
! - [[VoigtStressNorm]] returns the Frobenius norm.
! - [[VoigtOuter]] returns the outer product, a rank 4 tensor in Voigt
!   form.
! - [[VoigtSymEigen]] returns eigenvalues and eigenvectors.
! - [[VoigtStrainFromGradient]] returns the small strain of a
!   displacement gradient.
! - [[GetVoigtIndex_]] and [[VoigtSize]] describe the components of a
!   Voigt form. The forms are the `VoigtForm*` constants of
!   `GlobalData`, for example the 2D forms.
! - [[GetVoigtVector]] and [[GetVoigtVector_]] extract the vector of a
!   Voigt form from a 3D Voigt array.
! - [[VoigtFromForm]] is the inverse of [[GetVoigtVector_]].
!
! The rank 4 constants in Voigt form are in the module
! `MaterialJacobian_Method`. They are `Rank4IdentityOtimesIdentity`,
! `Rank4DeviatoricProjector` and `Rank4SymIdentity`.
!
! Changes:
!   - 2026-11-17: moved from the elastoplasticity kernel
!     (easifem/base#355)
!   - 2026-11-17: added the Voigt forms `GetVoigtIndex_`, `VoigtSize`,
!     `GetVoigtVector`, `GetVoigtVector_` and `VoigtFromForm`
!     (easifem/base#356)

MODULE VoigtUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: VoigtIdentity
PUBLIC :: VoigtTrace
PUBLIC :: VoigtDev
PUBLIC :: VoigtStressNorm
PUBLIC :: VoigtOuter
PUBLIC :: VoigtSymEigen
PUBLIC :: VoigtStrainFromGradient
PUBLIC :: GetVoigtIndex_
PUBLIC :: VoigtSize
PUBLIC :: GetVoigtVector
PUBLIC :: GetVoigtVector_
PUBLIC :: VoigtFromForm

!----------------------------------------------------------------------------
!                                                       VoigtIdentity@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: Second order identity tensor as a 3D Voigt vector
!
! Returns the second order identity tensor as a Voigt vector.
! The result is `[1, 1, 1, 0, 0, 0]`.
!
! The vector is the same for strain-like and stress-like tensors.
!
! The rank 4 tensors in Voigt form are in `MaterialJacobian_Method`.
! They are `Rank4IdentityOtimesIdentity`, `Rank4DeviatoricProjector` and
! `Rank4SymIdentity`.
!
! Returns:
!   ans : REAL(DFP), SHAPE(6) - identity tensor in Voigt form
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/VoigtIdentity_test_1.F90)
!
! See also: [[VoigtOuter]], [[VoigtDev]]

INTERFACE
  MODULE PURE FUNCTION VoigtIdentity() RESULT(ans)
    REAL(DFP) :: ans(6)
    !! identity tensor in Voigt form, `[1, 1, 1, 0, 0, 0]`
  END FUNCTION VoigtIdentity
END INTERFACE

!----------------------------------------------------------------------------
!                                                          VoigtTrace@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: Trace of a 3D Voigt vector
!
! Returns the trace of a tensor stored as a Voigt vector.
! The trace is the sum of the three normal components,
! `v(1) + v(2) + v(3)`.
!
! The result is the same for strain-like and stress-like vectors.
!
! Returns:
!   ans : REAL(DFP) - trace
!
! Formula:
!   $$ \mathrm{tr}(v) = v_1 + v_2 + v_3 $$
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/VoigtTrace_test_1.F90)
!
! See also: [[VoigtDev]]

INTERFACE
  MODULE PURE FUNCTION VoigtTrace(v) RESULT(ans)
    REAL(DFP), INTENT(IN) :: v(6)
    !! 3D Voigt vector in the order `[11, 22, 33, 12, 23, 13]`
    REAL(DFP) :: ans
    !! sum of the normal components `v(1:3)`
  END FUNCTION VoigtTrace
END INTERFACE

!----------------------------------------------------------------------------
!                                                            VoigtDev@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: Deviatoric part of a 3D Voigt vector
!
! Returns the deviatoric part of a tensor stored as a Voigt vector.
! The routine subtracts the mean of the three normal components from
! each normal component.
!
! The shear components stay unchanged.
!
! The routine works for strain-like and stress-like vectors. The result
! has the same Voigt type as `v`.
!
! Returns:
!   ans : REAL(DFP), SHAPE(6) - deviatoric part
!
! Formula:
!   $$ s = v - \frac{1}{3} \mathrm{tr}(v) \, I $$
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/VoigtDev_test_1.F90)
!
! See also: [[VoigtTrace]], [[Dev]]

INTERFACE
  MODULE PURE FUNCTION VoigtDev(v) RESULT(ans)
    REAL(DFP), INTENT(IN) :: v(6)
    !! 3D Voigt vector in the order `[11, 22, 33, 12, 23, 13]`
    REAL(DFP) :: ans(6)
    !! deviatoric part, same Voigt type as `v`
  END FUNCTION VoigtDev
END INTERFACE

!----------------------------------------------------------------------------
!                                                     VoigtStressNorm@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: Frobenius norm of a stress-like 3D Voigt vector
!
! Returns the Frobenius norm of a stress-like tensor stored as a Voigt
! vector.
!
! The shear components are tensor components. Each of them appears twice
! in the 3 x 3 tensor, so the norm counts them twice.
!
! @warning
! Do not use this routine for an engineering strain vector. Use
! `FrobeniusNorm` of [[VoigtRank2Tensor_]] instead.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - Frobenius norm of the tensor
!
! Formula:
!   $$ \| v \| = \sqrt{v_1^2 + v_2^2 + v_3^2 + 2 (v_4^2 + v_5^2 + v_6^2)} $$
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/VoigtStressNorm_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION VoigtStressNorm(v) RESULT(ans)
    REAL(DFP), INTENT(IN) :: v(6)
    !! stress-like 3D Voigt vector `[11, 22, 33, 12, 23, 13]`
    !! with tensor shear components
    REAL(DFP) :: ans
    !! Frobenius norm of the tensor
  END FUNCTION VoigtStressNorm
END INTERFACE

!----------------------------------------------------------------------------
!                                                          VoigtOuter@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: Outer product of two 3D Voigt vectors
!
! Returns the outer product of two 3D Voigt vectors as a 6 x 6 matrix.
! Entry `(i, j)` of the result is `a(i) * b(j)`.
!
! If `a` and `b` are stress-like, the result is the Voigt form of the
! rank 4 tensor `a otimes b`. It follows the convention of
! [[MaterialJacobian_]] and maps an engineering strain `eps` to a stress,
! `(a otimes b) : eps = a (b : eps)`.
!
! The routine has a fixed size and makes no temporary arrays. For
! general sizes use `OuterProd` of `ProductUtility`.
!
! Returns:
!   ans : REAL(DFP), SHAPE(6, 6) - outer product
!
! Formula:
!   $$ ans_{ij} = a_i b_j $$
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/VoigtOuter_test_1.F90)
!
! See also: [[Otimes]], [[VoigtIdentity]]

INTERFACE
  MODULE PURE FUNCTION VoigtOuter(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(6)
    !! first 3D Voigt vector, it gives the rows
    REAL(DFP), INTENT(IN) :: b(6)
    !! second 3D Voigt vector, it gives the columns
    REAL(DFP) :: ans(6, 6)
    !! outer product, `ans(i, j) = a(i) * b(j)`
  END FUNCTION VoigtOuter
END INTERFACE

!----------------------------------------------------------------------------
!                                                       VoigtSymEigen@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: Eigenvalues and eigenvectors of a stress-like 3D Voigt vector
!
! Computes the eigenvalues and eigenvectors of a symmetric tensor
! stored as a Voigt vector with tensor shear components.
!
! The routine sorts the eigenvalues in descending order, so
! `vals(1) >= vals(2) >= vals(3)`. Column `vecs(:, i)` is the unit
! eigenvector of `vals(i)`.
!
! The routine applies the cyclic Jacobi method to the 3 x 3 tensor.
! It stops when the sum of the absolute off-diagonal entries is at most
! `1.0E-15` times the largest absolute entry.
! This limit does not depend on the units of `v`. The routine runs at
! most 50 sweeps.
!
! An off-diagonal entry that is at most `EPSILON**2` times the larger
! of its two diagonal entries is set to zero without a rotation.
! Hence a tiny entry cannot cause a floating-point overflow.
!
! Changes:
!   - 2026-12-12: A tiny off-diagonal entry no longer overflows
!
! The routine is `PURE` and does not allocate. You can call it in a
! stress update.
!
! @note
! Use it only for stress-like vectors. An engineering strain vector has
! doubled shear components and gives wrong eigenvalues.
! @endnote
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/VoigtSymEigen_test_1.F90)
! - [test 2](|base|VoigtUtility/examples/VoigtSymEigen_test_2.F90)
!   with a tiny off-diagonal entry

INTERFACE
  MODULE PURE SUBROUTINE VoigtSymEigen(v, vals, vecs)
    REAL(DFP), INTENT(IN) :: v(6)
    !! stress-like 3D Voigt vector `[11, 22, 33, 12, 23, 13]`
    !! with tensor shear components
    REAL(DFP), INTENT(OUT) :: vals(3)
    !! eigenvalues in descending order
    REAL(DFP), INTENT(OUT) :: vecs(3, 3)
    !! unit eigenvectors, column `vecs(:, i)` belongs to `vals(i)`
  END SUBROUTINE VoigtSymEigen
END INTERFACE

!----------------------------------------------------------------------------
!                                             VoigtStrainFromGradient@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: Small strain in 3D Voigt form from a displacement gradient
!
! Computes the small strain as a 3D Voigt vector from a displacement
! gradient.
!
! The routine reads only the block `grad(1:nsd, 1:nsd)`. The entry
! `grad(i, j)` is the derivative of displacement `u_i` with respect to
! `x_j`.
!
! The shear entries are engineering shear strains,
! `gamma_ij = du_i/dx_j + du_j/dx_i`. The components that do not exist
! in the chosen dimension are zero.
!
! - For `nsd = 1` (uniaxial strain), only `ans(1)` is non-zero.
! - For `nsd = 2` (plane strain), only `ans(1)`, `ans(2)` and `ans(4)`
!   are non-zero.
! - For `nsd = 3`, all entries of `ans` are computed.
!
! @note
! Any other value of `nsd` is an error. A debug build (`DEBUG_VER`) stops
! the program. A release build sets `ans` to zero.
! @endnote
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/VoigtStrainFromGradient_test_1.F90)
! - [test 2](|base|VoigtUtility/examples/VoigtStrainFromGradient_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE VoigtStrainFromGradient(grad, nsd, ans)
    REAL(DFP), INTENT(IN) :: grad(:, :)
    !! displacement gradient, `grad(i, j) = du_i / dx_j`.
    !! The shape is at least `(nsd, nsd)`.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of spatial dimensions, 1, 2 or 3
    REAL(DFP), INTENT(OUT) :: ans(6)
    !! engineering strain in the order `[11, 22, 33, 12, 23, 13]`
  END SUBROUTINE VoigtStrainFromGradient
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetVoigtIndex_@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: 3D Voigt indices of the components of a Voigt form
!
! Returns the position of each component of a Voigt form in the 3D
! Voigt vector. The 3D Voigt order is `[11, 22, 33, 12, 23, 13]`.
! The routine sets `ans(1:tsize)` to these positions, in the order of
! the form.
!
! This routine holds the only table of the Voigt forms. The other
! routines of this module use it.
!
! | `voigtForm` | components |
! |---|---|
! | `VoigtForm3D` | [11, 22, 33, 12, 23, 13] |
! | `VoigtFormPlaneStrain`, `VoigtFormPlaneStress` | [11, 22, 12] |
! | `VoigtFormAxisymmetric` | [11, 22, 12, 33] |
! | `VoigtFormUniaxialStrain` | [11] |
! | `VoigtFormPlaneStrainFull` | [11, 22, 12, 33] |
! | `VoigtFormPlaneStressFull` | [11, 22, 12, 33] |
! | `VoigtFormUniaxialStrainFull` | [11, 22, 33] |
!
! Any other value gives the same result as `VoigtForm3D`.
!
! The Full forms keep the out-of-plane components. Examples are
! `sigma_33` in plane strain and `eps_33` in plane stress.
! Stress and strain use the same form. A component that is zero for
! one of them, such as `eps_33` in plane strain, stays in the form as
! zero.
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/GetVoigtIndex__test_1.F90)
!
! See also: [[VoigtSize]], [[GetVoigtVector_]], [[VoigtFromForm]]

INTERFACE
  MODULE PURE SUBROUTINE GetVoigtIndex_(voigtForm, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: voigtForm
    !! one of the `VoigtForm*` constants of `GlobalData`
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! 3D Voigt positions, the routine sets only `ans(1:tsize)`.
    !! `SIZE(ans) >= 6` is always enough.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of components of the form
  END SUBROUTINE GetVoigtIndex_
END INTERFACE

!----------------------------------------------------------------------------
!                                                           VoigtSize@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Number of components of a Voigt form
!
! Returns the number of components of a Voigt form.
! This is the length of the vector of the form.
! See [[GetVoigtIndex_]] for the forms and their sizes.
! An unknown form gives 6.
!
! Returns:
!   ans : INTEGER(I4B) - length of the vector of the form
!
! Changes:
!   - 2026-11-17: moved from VoigtRank2Tensor_Method; added the Full and
!     uniaxial strain forms
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/VoigtSize_test_1.F90)
!   size of each Voigt form, including the Full forms
! - [test 2](|base|VoigtUtility/examples/VoigtSize_test_2.F90)
!   unknown forms give the 3D size
!
! See also: [[GetVoigtIndex_]]

INTERFACE
  MODULE PURE FUNCTION VoigtSize(voigtForm) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: voigtForm
    !! one of the `VoigtForm*` constants of `GlobalData`
    INTEGER(I4B) :: ans
    !! length of the vector of the form
  END FUNCTION VoigtSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetVoigtVector@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: Vector of a Voigt form from a 3D Voigt array
!
! Returns the components of a 3D Voigt vector that belong to a Voigt
! form. The components appear in the order of the form, given by
! [[GetVoigtIndex_]].
!
! The routine copies the values. The vector `ans` has the same Voigt
! type (stress-like or strain-like) as `v`.
!
! The generic name `GetVoigtVector` is also used for
! [[VoigtRank2Tensor_]].
!
! Returns:
!   ans : REAL(DFP), ALLOCATABLE - `SIZE(ans) = VoigtSize(voigtForm)`
!
! Formula:
!   $$ \mathrm{ans}_i = v_{k_i}, \quad i = 1, \dots, \mathrm{tsize} $$
!   where $k$ are the indices of [[GetVoigtIndex_]].
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/GetVoigtVector_test_1.F90)
!
! See also: [[GetVoigtVector_]], [[VoigtFromForm]]

INTERFACE GetVoigtVector
  MODULE PURE FUNCTION Array_GetVoigtVector(v, voigtForm) RESULT(ans)
    REAL(DFP), INTENT(IN) :: v(6)
    !! 3D Voigt vector in the order `[11, 22, 33, 12, 23, 13]`
    INTEGER(I4B), INTENT(IN) :: voigtForm
    !! one of the `VoigtForm*` constants of `GlobalData`
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! vector of the form, `SIZE(ans) = VoigtSize(voigtForm)`
  END FUNCTION Array_GetVoigtVector
END INTERFACE GetVoigtVector

!----------------------------------------------------------------------------
!                                                     GetVoigtVector_@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: Vector of a Voigt form from a 3D Voigt array (no allocation)
!
! Copies the components of a 3D Voigt vector that belong to a Voigt
! form into `ans`.
! The components appear in the order of the form, given by
! [[GetVoigtIndex_]].
!
! This routine does not allocate. The caller provides `ans`. It writes
! only `ans(1:tsize)` and leaves the other entries unchanged.
! Use it in quadrature point loops of finite element kernels.
!
! See [[GetVoigtVector]] for the version that returns an allocated vector.
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/GetVoigtVector__test_1.F90)
!
! See also: [[GetVoigtVector]], [[VoigtFromForm]]

INTERFACE GetVoigtVector_
  MODULE PURE SUBROUTINE Array_GetVoigtVector_(v, voigtForm, ans, tsize)
    REAL(DFP), INTENT(IN) :: v(6)
    !! 3D Voigt vector in the order `[11, 22, 33, 12, 23, 13]`
    INTEGER(I4B), INTENT(IN) :: voigtForm
    !! one of the `VoigtForm*` constants of `GlobalData`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! vector of the form, `SIZE(ans) >= VoigtSize(voigtForm)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`, equal to `VoigtSize(voigtForm)`
  END SUBROUTINE Array_GetVoigtVector_
END INTERFACE GetVoigtVector_

!----------------------------------------------------------------------------
!                                                       VoigtFromForm@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-17
! summary: 3D Voigt array from the vector of a Voigt form
!
! Builds a 3D Voigt vector from the vector of a Voigt form.
! This is the inverse of [[GetVoigtVector_]].
!
! Each entry of `vec` goes to its 3D Voigt position, given by
! [[GetVoigtIndex_]]. All other entries of `ans` are zero.
! For example, the 33 entry is zero for `VoigtFormPlaneStrain`.
! The out-of-plane shear entries are zero for every 2D form.
!
! Formula:
!   $$ \mathrm{ans}_{k_i} = \mathrm{vec}_i, \quad
!   \text{other entries are zero} $$
!
! Examples
!
! - [test 1](|base|VoigtUtility/examples/VoigtFromForm_test_1.F90)
!
! See also: [[GetVoigtVector_]], [[GetVoigtIndex_]]

INTERFACE
  MODULE PURE SUBROUTINE VoigtFromForm(vec, voigtForm, ans)
    REAL(DFP), INTENT(IN) :: vec(:)
    !! vector of the form, the routine uses `vec(1:VoigtSize(voigtForm))`
    INTEGER(I4B), INTENT(IN) :: voigtForm
    !! one of the `VoigtForm*` constants of `GlobalData`
    REAL(DFP), INTENT(OUT) :: ans(6)
    !! 3D Voigt vector in the order `[11, 22, 33, 12, 23, 13]`
  END SUBROUTINE VoigtFromForm
END INTERFACE

END MODULE VoigtUtility
