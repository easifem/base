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

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-10
! summary: Methods for [[Rank2Tensor_]] and its kinematic extensions
!
! This module collects the methods for second order tensors in three
! dimensions. The implementations live in the following submodules:
!
! - `@ConstructorMethods`: Initiate, Rank2Tensor, Rank2Tensor_Pointer,
!   assignment, special tensors, `isSym`, `isDeviatoric`, Sym, SkewSym,
!   Transpose, Inv
! - `@IOMethods`: Display
! - `@InvarMethods`: Trace, Det, J2, J3, Invariants, LodeAngle,
!   Isotropic (Iso), Deviatoric (Dev), Eigen, PolarDecomp
! - `@ContractionMethods`: double contraction of two tensors, also with
!   Voigt tensors
! - `@OperatorMethods`: `+`, `-`, `*`, `/`, MATMUL
! - `@PullbackMethods`, `@PushForwardMethods`
! - `@UtilityMethods`: Otimes, PrincipalValues, SpectralRadius,
!   RotationPart, Exp
! - `@DeformationGradientMethods`: DeformationGradient, Jacobian,
!   RightStretch, LeftStretch, Rotation, PrincipalStretch
! - `@CauchyGreenMethods`: LeftCauchyGreen, RightCauchyGreen
! - `@StrainMethods`: GreenStrain, AlmansiStrain, SmallStrain
! - `@VelocityGradientMethods`: VelocityGradient, StrainRate,
!   ContinuumSpin
! - `@StressMethods`: Stress, GetStressType, SetStressType,
!   ConvertStress, CauchyStress, KirchhoffStress, PK1Stress, PK2Stress,
!   MandelStress
! - `@StressInvarMethods`: MeanStress, EquivalentStress,
!   HaighWestergaard
! - `@StressDerivativeMethods`: MeanStressDerivative, J2Derivative,
!   J3Derivative, EquivalentStressDerivative
!
! Note that `*` and `/` between two tensors act element-wise
! (Hadamard). Use `MATMUL` for the single contraction $A \cdot B$ and
! `Contraction` for the double contraction $A : B$.

MODULE Rank2Tensor_Method
USE BaseType, ONLY: AlmansiStrain_
USE BaseType, ONLY: ContinuumSpin_
USE BaseType, ONLY: DeformationGradient_
USE BaseType, ONLY: GreenStrain_
USE BaseType, ONLY: LeftCauchyGreen_
USE BaseType, ONLY: Rank2Tensor_
USE BaseType, ONLY: RightCauchyGreen_
USE BaseType, ONLY: SmallStrain_
USE BaseType, ONLY: StrainRate_
USE BaseType, ONLY: Stress_
USE BaseType, ONLY: VelocityGradient_
USE BaseType, ONLY: VoigtRank2Tensor_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: Initiate
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: Rank2Tensor
PUBLIC :: Rank2Tensor_Pointer
PUBLIC :: IdentityTensor
PUBLIC :: getOnes
PUBLIC :: getZeros
PUBLIC :: IsotropicTensor
PUBLIC :: isSym
PUBLIC :: isDeviatoric
PUBLIC :: Inv
PUBLIC :: TRANSPOSE
PUBLIC :: Sym
PUBLIC :: SkewSym
PUBLIC :: Display
PUBLIC :: Trace
PUBLIC :: J2
PUBLIC :: J3
PUBLIC :: Det
PUBLIC :: LodeAngle
PUBLIC :: Isotropic
PUBLIC :: Iso
PUBLIC :: Deviatoric
PUBLIC :: Dev
PUBLIC :: Invariants
PUBLIC :: Eigen
PUBLIC :: PolarDecomp
PUBLIC :: Contraction
PUBLIC :: OPERATOR(+)
PUBLIC :: OPERATOR(-)
PUBLIC :: OPERATOR(*)
PUBLIC :: OPERATOR(/)
PUBLIC :: MATMUL
PUBLIC :: Pullback
PUBLIC :: PushForward
PUBLIC :: Otimes
PUBLIC :: PrincipalValues
PUBLIC :: SpectralRadius
PUBLIC :: RotationPart
PUBLIC :: Exp
PUBLIC :: DeformationGradient
PUBLIC :: DeformationGradient_Pointer
PUBLIC :: Jacobian
PUBLIC :: RightStretch
PUBLIC :: LeftStretch
PUBLIC :: Rotation
PUBLIC :: PrincipalStretch
PUBLIC :: LeftCauchyGreen
PUBLIC :: LeftCauchyGreen_Pointer
PUBLIC :: RightCauchyGreen
PUBLIC :: RightCauchyGreen_Pointer
PUBLIC :: GreenStrain
PUBLIC :: GreenStrain_Pointer
PUBLIC :: AlmansiStrain
PUBLIC :: AlmansiStrain_Pointer
PUBLIC :: SmallStrain
PUBLIC :: SmallStrain_Pointer
PUBLIC :: VelocityGradient
PUBLIC :: VelocityGradient_Pointer
PUBLIC :: StrainRate
PUBLIC :: StrainRate_Pointer
PUBLIC :: ContinuumSpin
PUBLIC :: ContinuumSpin_Pointer
PUBLIC :: Stress
PUBLIC :: Stress_Pointer
PUBLIC :: GetStressType
PUBLIC :: SetStressType
PUBLIC :: ConvertStress
PUBLIC :: CauchyStress
PUBLIC :: KirchhoffStress
PUBLIC :: PK1Stress
PUBLIC :: PK2Stress
PUBLIC :: MandelStress
PUBLIC :: MeanStress
PUBLIC :: EquivalentStress
PUBLIC :: HaighWestergaard
PUBLIC :: MeanStressDerivative
PUBLIC :: J2Derivative
PUBLIC :: J3Derivative
PUBLIC :: EquivalentStressDerivative

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-13
! summary: Initiate [[Rank2Tensor_]] from another [[Rank2Tensor_]]
!
! Copies the components and the symmetry flag of `obj2` into `obj`.
! If both tensors are `Stress_`, it copies the stress measure too.
!
! This routine is also used for `obj = obj2`.
!
! Formula:
!   $$\mathrm{obj} = \mathrm{obj2}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Initiate_test_1.F90)
! - [test 2](|base|Rank2Tensor/examples/Initiate_test_2.F90)
!   with `Stress_` tensors
!
! See also: [[Rank2Tensor_Initiate2]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE Rank2Tensor_Initiate1(obj, obj2)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: obj
    !! tensor to initiate
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! source tensor
  END SUBROUTINE Rank2Tensor_Initiate1
END INTERFACE Initiate

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE Rank2Tensor_Initiate1
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-13
! summary: Initiate [[Rank2Tensor_]] from a 3x3 matrix
!
! Copies `mat` into the components of `obj`.
! If `isSym` is absent, the symmetry flag of `obj` is false.
!
! Formula:
!   $$T_{ij} = \mathrm{mat}_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Initiate_test_1.F90)
!   with and without `isSym`
!
! See also: [[Rank2Tensor_ObjEqMat]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE Rank2Tensor_Initiate2(obj, mat, isSym)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: obj
    !! tensor to initiate
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! tensor components, SHAPE(3,3)
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSym
    !! symmetry flag, default is false
  END SUBROUTINE Rank2Tensor_Initiate2
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-13
! summary: Initiate [[Rank2Tensor_]] from a [[VoigtRank2Tensor_]]
!
! Sets `obj` from the Voigt tensor `V`.
! It multiplies the shear entries by `V%scale`.
! The result is symmetric.
!
! This routine is also used for `obj = V`.
!
! Formula:
!   $$T_{12} = T_{21} = \mathrm{Scale}\, V_4$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Initiate_test_1.F90)
!   from a strain-like Voigt tensor
!
! See also: [[Rank2Tensor_Initiate4]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE Rank2Tensor_Initiate3(obj, V)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: obj
    !! tensor to initiate
    CLASS(VoigtRank2Tensor_), INTENT(IN) :: V
    !! source tensor in Voigt notation
  END SUBROUTINE Rank2Tensor_Initiate3
END INTERFACE Initiate

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE Rank2Tensor_Initiate3
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-13
! summary: Initiate [[VoigtRank2Tensor_]] from a [[Rank2Tensor_]]
!
! Sets the Voigt tensor `obj` from the tensor `T`.
! Use `voigtType` to choose a stress-like or a strain-like layout.
!
! For a strain-like tensor, `obj%scale` is 0.5 and `obj` stores twice
! the shear entries of `T`.
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Initiate_test_1.F90)
!   stress-like and strain-like Voigt tensors
!
! See also: [[Rank2Tensor_Initiate3]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE Rank2Tensor_Initiate4(obj, T, voigtType)
    CLASS(VoigtRank2Tensor_), INTENT(INOUT) :: obj
    !! tensor to initiate
    CLASS(Rank2Tensor_), INTENT(IN) :: T
    !! source tensor
    INTEGER(I4B), INTENT(IN) :: voigtType
    !! `StressTypeVoigt` or `StrainTypeVoigt`
  END SUBROUTINE Rank2Tensor_Initiate4
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                             Rank2Tensor@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Returns a [[Rank2Tensor_]] from a 3x3 matrix
!
! Builds a tensor from `mat`.
! If `isSym` is absent, the symmetry flag of the tensor is false.
!
! Returns:
!   ans : `Rank2Tensor_` - tensor with components `mat`
!
! Formula:
!   $$T_{ij} = \mathrm{mat}_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Rank2Tensor_test_1.F90)
!   with and without `isSym`
!
! See also: [[Rank2Tensor_Initiate2]]

INTERFACE Rank2Tensor
  MODULE PURE FUNCTION Rank2Tensor_Constructor1(mat, isSym) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! tensor components, SHAPE(3,3)
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSym
    !! symmetry flag, default is false
    TYPE(Rank2Tensor_) :: ans
    !! tensor with components `mat`
  END FUNCTION Rank2Tensor_Constructor1
END INTERFACE Rank2Tensor

!----------------------------------------------------------------------------
!                                             Rank2Tensor@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Returns a [[Rank2Tensor_]] from a [[VoigtRank2Tensor_]]
!
! Builds a tensor from the Voigt tensor `V`.
! The result is symmetric.
!
! Returns:
!   ans : `Rank2Tensor_` - symmetric tensor
!
! Formula:
!   $$T_{12} = T_{21} = \mathrm{Scale}\, V_4$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Rank2Tensor_test_1.F90)
!   includes stress-like and strain-like Voigt tensors
!
! See also: [[Rank2Tensor_Initiate3]]

INTERFACE Rank2Tensor
  MODULE PURE FUNCTION Rank2Tensor_Constructor2(V) RESULT(ans)
    CLASS(VoigtRank2Tensor_), INTENT(IN) :: V
    !! source tensor in Voigt notation
    TYPE(Rank2Tensor_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_Constructor2
END INTERFACE Rank2Tensor

!----------------------------------------------------------------------------
!                                     Rank2Tensor_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Returns a pointer to a new [[Rank2Tensor_]] from a 3x3 matrix
!
! Allocates a new tensor and sets it from `mat`.
! If `isSym` is absent, the symmetry flag of the tensor is false.
! The caller must deallocate the pointer.
!
! Returns:
!   ans : `CLASS(Rank2Tensor_), POINTER` - new tensor
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Rank2Tensor_test_1.F90)
!   pointer from a matrix
!
! See also: [[Rank2Tensor_Initiate2]]

INTERFACE Rank2Tensor_Pointer
  MODULE PURE FUNCTION Rank2Tensor_Pointer1(mat, isSym) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! tensor components, SHAPE(3,3)
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSym
    !! symmetry flag, default is false
    CLASS(Rank2Tensor_), POINTER :: ans
    !! new tensor, the caller must deallocate it
  END FUNCTION Rank2Tensor_Pointer1
END INTERFACE Rank2Tensor_Pointer

!----------------------------------------------------------------------------
!                                     Rank2Tensor_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Returns a pointer to a new [[Rank2Tensor_]] from a Voigt tensor
!
! Allocates a new tensor and sets it from the Voigt tensor `V`.
! The new tensor is symmetric.
! The caller must deallocate the pointer.
!
! Returns:
!   ans : `CLASS(Rank2Tensor_), POINTER` - new symmetric tensor
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Rank2Tensor_test_1.F90)
!   pointer from a Voigt tensor
!
! See also: [[Rank2Tensor_Initiate3]]

INTERFACE Rank2Tensor_Pointer
  MODULE PURE FUNCTION Rank2Tensor_Pointer2(V) RESULT(ans)
    CLASS(VoigtRank2Tensor_), INTENT(IN) :: V
    !! source tensor in Voigt notation
    CLASS(Rank2Tensor_), POINTER :: ans
    !! new symmetric tensor, the caller must deallocate it
  END FUNCTION Rank2Tensor_Pointer2
END INTERFACE Rank2Tensor_Pointer

!----------------------------------------------------------------------------
!                                              Assignment@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-13
! summary: Sets a [[Rank2Tensor_]] from a 3x3 matrix, `obj = mat`
!
! Copies `mat` into the components of `obj`.
! The symmetry flag of `obj` is false.
!
! Formula:
!   $$T_{ij} = \mathrm{mat}_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Rank2Tensor_test_1.F90)
!   `obj = mat`
!
! See also: [[Rank2Tensor_Initiate2]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE Rank2Tensor_ObjEqMat(obj, mat)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: obj
    !! tensor (output)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! tensor components, SHAPE(3,3)
  END SUBROUTINE Rank2Tensor_ObjEqMat
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                              Assignment@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-13
! summary: Copies a [[Rank2Tensor_]] into a 3x3 matrix, `mat = obj`
!
! Copies the components `obj%T` into `mat`.
!
! Formula:
!   $$\mathrm{mat}_{ij} = T_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Rank2Tensor_test_1.F90)
!   `mat = obj`
!
! See also: [[Rank2Tensor_ObjEqMat]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE Rank2Tensor_MatEqObj(mat, obj)
    REAL(DFP), INTENT(INOUT) :: mat(3, 3)
    !! tensor components (output), SHAPE(3,3)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! source tensor
  END SUBROUTINE Rank2Tensor_MatEqObj
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                              Assignment@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: [[VoigtRank2Tensor_]] = [[Rank2Tensor_]]
!
! Sets the Voigt tensor `V` from the tensor `obj`.
! The result is a stress-like Voigt tensor, with type `StressTypeVoigt`.
!
! Formula:
!   $$V_4 = \frac{1}{2}\left(T_{12} + T_{21}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Rank2Tensor_test_1.F90)
!   stress-like result
!
! See also: [[Rank2Tensor_Initiate4]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE Rank2Tensor_VoigtEqObj(V, obj)
    CLASS(VoigtRank2Tensor_), INTENT(INOUT) :: V
    !! voigt tensor (output)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
  END SUBROUTINE Rank2Tensor_VoigtEqObj
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                          IdentityTensor@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Set obj to the rank-2 identity tensor
!
! Sets `obj` to the identity tensor.
! The symmetry flag of `obj` is true.
!
! Formula:
!   $$T_{ij} = \delta_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/IdentityTensor_test_1.F90)
!
! See also: [[Rank2Tensor_IsotropicTensor]]

INTERFACE IdentityTensor
  MODULE PURE SUBROUTINE Rank2Tensor_IdentityTensor(obj)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: obj
    !! tensor (output)
  END SUBROUTINE Rank2Tensor_IdentityTensor
END INTERFACE IdentityTensor

!----------------------------------------------------------------------------
!                                                 getOnes@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Set every component of obj to one
!
! Sets all nine components of `obj` to one.
! The symmetry flag of `obj` is true.
!
! Formula:
!   $$T_{ij} = 1$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/IdentityTensor_test_1.F90)
!
! See also: [[Rank2Tensor_GetZeros]]

INTERFACE getOnes
  MODULE PURE SUBROUTINE Rank2Tensor_GetOnes(obj)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: obj
    !! tensor (output)
  END SUBROUTINE Rank2Tensor_GetOnes
END INTERFACE getOnes

!----------------------------------------------------------------------------
!                                                getZeros@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Set every component of obj to zero
!
! Sets all nine components of `obj` to zero.
! The symmetry flag of `obj` is true.
!
! Formula:
!   $$T_{ij} = 0$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/IdentityTensor_test_1.F90)
!
! See also: [[Rank2Tensor_GetOnes]]

INTERFACE getZeros
  MODULE PURE SUBROUTINE Rank2Tensor_GetZeros(obj)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: obj
    !! tensor (output)
  END SUBROUTINE Rank2Tensor_GetZeros
END INTERFACE getZeros

!----------------------------------------------------------------------------
!                                         IsotropicTensor@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Set obj to a second order isotropic tensor
!
! Sets `obj` to `lambda` times the identity tensor.
! The symmetry flag of `obj` is true.
!
! Formula:
!   $$T_{ij} = \lambda\, \delta_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/IdentityTensor_test_1.F90)
!
! See also: [[Rank2Tensor_IdentityTensor]]

INTERFACE IsotropicTensor
  MODULE PURE SUBROUTINE Rank2Tensor_IsotropicTensor(obj, lambda)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: obj
    !! tensor (output)
    REAL(DFP), INTENT(IN) :: lambda
    !! scaling of the identity
  END SUBROUTINE Rank2Tensor_IsotropicTensor
END INTERFACE IsotropicTensor

!----------------------------------------------------------------------------
!                                                   isSym@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Returns the symmetry flag of the tensor
!
! Returns the symmetry flag `obj%isSym`.
! The routine reads the flag only. It does not compare the components.
!
! Returns:
!   ans : LOGICAL(LGT) - value of `obj%isSym`
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/isSym_test_1.F90)
!
! See also: [[Rank2Tensor_IsDeviatoric]]

INTERFACE isSym
  MODULE PURE FUNCTION Rank2Tensor_IsSym(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    LOGICAL(LGT) :: ans
    !! value of `obj%isSym`
  END FUNCTION Rank2Tensor_IsSym
END INTERFACE isSym

!----------------------------------------------------------------------------
!                                            isDeviatoric@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Returns true if the tensor is traceless
!
! Returns true if the trace of `obj` is zero within a tolerance.
! The tolerance is `1.0E-12` times the largest absolute component of
! `obj`. The test therefore does not depend on the size of the tensor.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `obj` is traceless
!
! Formula:
!   $$|T_{ii}| \le 10^{-12} \max_{ij} |T_{ij}|$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/isSym_test_1.F90)
!
! See also: [[Rank2Tensor_IsSym]]

INTERFACE isDeviatoric
  MODULE PURE FUNCTION Rank2Tensor_IsDeviatoric(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    LOGICAL(LGT) :: ans
    !! true if `obj` is traceless
  END FUNCTION Rank2Tensor_IsDeviatoric
END INTERFACE isDeviatoric

!----------------------------------------------------------------------------
!                                                     Inv@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Inverse of a tensor
!
! Computes the inverse of `obj` and stores it in `invObj`.
! `invObj` gets the symmetry flag of `obj`.
!
! Formula:
!   $$T^{-1} T = I$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Inv_test_1.F90)

INTERFACE Inv
  MODULE PURE SUBROUTINE Rank2Tensor_Inv(obj, invObj)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    CLASS(Rank2Tensor_), INTENT(INOUT) :: invObj
    !! inverse (output)
  END SUBROUTINE Rank2Tensor_Inv
END INTERFACE Inv

!----------------------------------------------------------------------------
!                                               Transpose@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Transpose of a tensor
!
! Returns the transpose of `obj`.
! The result has the symmetry flag of `obj`.
!
! Returns:
!   ans : `Rank2Tensor_` - transpose of `obj`
!
! Formula:
!   $$\mathrm{ans}_{ij} = T_{ji}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/TRANSPOSE_test_1.F90)

INTERFACE TRANSPOSE
  MODULE PURE FUNCTION Rank2Tensor_Transpose(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    TYPE(Rank2Tensor_) :: ans
    !! transpose of `obj`
  END FUNCTION Rank2Tensor_Transpose
END INTERFACE TRANSPOSE

!----------------------------------------------------------------------------
!                                                     Sym@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Symmetric part of a tensor
!
! Returns the symmetric part of `obj`.
! The symmetry flag of the result is true.
! If the symmetry flag of `obj` is true, the result has the same
! components as `obj`.
!
! Returns:
!   ans : `Rank2Tensor_` - symmetric part of `obj`
!
! Formula:
!   $$\mathrm{sym}(T) = \frac{1}{2}\left(T + T^{T}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Sym_test_1.F90)
!
! See also: [[Rank2Tensor_SkewSym]]

INTERFACE Sym
  MODULE PURE FUNCTION Rank2Tensor_Sym(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    TYPE(Rank2Tensor_) :: ans
    !! symmetric part of `obj`
  END FUNCTION Rank2Tensor_Sym
END INTERFACE Sym

!----------------------------------------------------------------------------
!                                                 SkewSym@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Skew-symmetric part of a tensor
!
! Returns the skew-symmetric part of `obj`.
! The result is always flagged as not symmetric.
!
! Returns:
!   ans : `Rank2Tensor_` - skew-symmetric tensor
!
! Formula:
!   $$\mathrm{skew}(T) = \frac{1}{2}\left(T - T^{T}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Sym_test_1.F90)
!
! See also: [[Rank2Tensor_Sym]]

INTERFACE SkewSym
  MODULE PURE FUNCTION Rank2Tensor_SkewSym(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    TYPE(Rank2Tensor_) :: ans
    !! skew-symmetric tensor
  END FUNCTION Rank2Tensor_SkewSym
END INTERFACE SkewSym

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Display the content of [[Rank2Tensor_]]
!
! Prints `msg`, then the 3x3 matrix of `obj`.
! The output goes to `unitNo`, or to the screen if `unitNo` is absent.
!
! If `obj` is a `Stress_`, it also prints the name of the stress
! measure.
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Rank2Tensor_test_1.F90)
! - [test 1](|base|Rank2Tensor/examples/Display_test_1.F90)
!   with a `Stress_`

INTERFACE Display
  MODULE SUBROUTINE Rank2Tensor_Display(obj, msg, unitNo)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the tensor
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! output unit, default is stdout
  END SUBROUTINE Rank2Tensor_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                        Trace@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Trace of a power of the tensor
!
! Returns the trace of the power `n` of `obj`.
! Here `n` is `power`, and its default is 1.
! The trace is the sum of the diagonal terms.
!
! If `power` is zero, the result is 3.
! This is the trace of the identity tensor.
!
! If `power` is negative, the result is the trace of a power of the
! inverse of `obj`.
!
! @warning
! A negative `power` needs an invertible `obj`.
! If `obj` is singular, the result is zero.
! @endwarning
!
! Changes:
!   - 2026-12-11: A negative `power` uses the inverse, the result was 3
!
! Returns:
!   ans : REAL(DFP)
!
! Formula:
!   $$\mathrm{tr}(T) = T_{ii},\quad \mathrm{tr}(T^2) = T_{ij} T_{ji},
!   \quad \mathrm{tr}(T^3) = T_{ij} T_{jk} T_{ki}$$
!   $$\mathrm{tr}(T^{-n}) = \mathrm{tr}((T^{-1})^{n})$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Trace_test_1.F90)
! - [test 2](|base|Rank2Tensor/examples/Trace_test_2.F90)
!   with powers above 3 and a negative power
! - [test 3](|base|Rank2Tensor/examples/Trace_test_3.F90)
!   with zero and negative powers
! - [test 1](|base|Rank2Tensor/examples/Isotropic_test_1.F90)

INTERFACE Trace
  MODULE PURE FUNCTION Rank2Tensor_Trace(obj, power) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: power
    !! power `n`, default is 1
    REAL(DFP) :: ans
    !! trace of the power `n` of the tensor
  END FUNCTION Rank2Tensor_Trace
END INTERFACE Trace

!----------------------------------------------------------------------------
!                                                           J2@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Second invariant of the deviatoric part
!
! Returns the second invariant `J2` of the deviatoric part of `obj`.
! The routine finds the deviatoric part itself.
! `obj` need not be traceless.
!
! If `isDeviatoric` is true, the routine skips that step.
! It then uses `obj` as the deviatoric tensor.
!
! @warning
! The routine does not check `isDeviatoric`.
! The result is wrong if it is true and the trace of `obj` is not zero.
! @endwarning
!
! Returns:
!   ans : REAL(DFP)
!
! Formula:
!   $$J_2 = \frac{1}{2}\mathrm{tr}\left(\mathrm{dev}(T)^2\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/J2_test_1.F90)
! - [test 1](|base|Rank2Tensor/examples/Invariants_test_1.F90)
!
! See also: [[Rank2Tensor_J3]], [[Rank2Tensor_Deviatoric]]

INTERFACE J2
  MODULE PURE FUNCTION Rank2Tensor_J2(obj, isDeviatoric) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isDeviatoric
    !! true if `obj` is already traceless, default is false
    REAL(DFP) :: ans
    !! second invariant of the deviatoric part
  END FUNCTION Rank2Tensor_J2
END INTERFACE J2

!----------------------------------------------------------------------------
!                                                           J3@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Third invariant of the deviatoric part
!
! Returns the third invariant `J3` of the deviatoric part of `obj`.
! This is the determinant of the deviatoric part.
! The routine finds the deviatoric part itself.
! `obj` need not be traceless.
!
! If `isDeviatoric` is true, the routine skips that step.
! It then returns the determinant of `obj`.
!
! @warning
! The routine does not check `isDeviatoric`.
! The result is wrong if it is true and the trace of `obj` is not zero.
! @endwarning
!
! Returns:
!   ans : REAL(DFP)
!
! Formula:
!   $$J_3 = \det\left(\mathrm{dev}(T)\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/J2_test_1.F90)
!
! See also: [[Rank2Tensor_J2]], [[Rank2Tensor_Deviatoric]]

INTERFACE J3
  MODULE PURE FUNCTION Rank2Tensor_J3(obj, isDeviatoric) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isDeviatoric
    !! true if `obj` is already traceless, default is false
    REAL(DFP) :: ans
    !! third invariant of the deviatoric part
  END FUNCTION Rank2Tensor_J3
END INTERFACE J3

!----------------------------------------------------------------------------
!                                                          Det@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Determinant of a tensor
!
! Returns the determinant of `obj`.
!
! Returns:
!   ans : REAL(DFP)
!
! Formula:
!   $$\det(T) = \epsilon_{ijk} T_{1i} T_{2j} T_{3k}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Det_test_1.F90)

INTERFACE Det
  MODULE PURE FUNCTION Rank2Tensor_Det(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    REAL(DFP) :: ans
    !! determinant of the tensor
  END FUNCTION Rank2Tensor_Det
END INTERFACE Det

!----------------------------------------------------------------------------
!                                                    LodeAngle@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Lode angle from the invariants J2 and J3
!
! Returns the Lode angle for the invariants `J2` and `J3`.
! `lodeType` selects the form of the angle.
!
! 1. With `CosineLode`, the angle follows from $\cos 3\theta$.
! 2. With `SineLode`, the angle follows from $\sin 3\theta$.
!
! Any other value of `lodeType` gives the `CosineLode` form.
! If `J2` is not positive, the result is zero.
! The routine limits the argument of the inverse function to [-1, 1].
! This keeps rounding errors from producing a NaN.
!
! Returns:
!   ans : REAL(DFP) - Lode angle in radians
!
! Formula:
!   $$\cos 3\theta = \frac{3\sqrt{3}}{2}\frac{J_3}{J_2^{3/2}},\quad
!   \sin 3\theta = -\frac{3\sqrt{3}}{2}\frac{J_3}{J_2^{3/2}}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/LodeAngle_test_1.F90)
!
! See also: [[Rank2Tensor_LodeAngle2]]

INTERFACE LodeAngle
  MODULE PURE FUNCTION Rank2Tensor_LodeAngle1(lodeType, J2, J3) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: lodeType
    !! `SineLode` or `CosineLode`
    REAL(DFP), INTENT(IN) :: J2
    !! second deviatoric invariant
    REAL(DFP), INTENT(IN) :: J3
    !! third deviatoric invariant
    REAL(DFP) :: ans
    !! lode angle in radians
  END FUNCTION Rank2Tensor_LodeAngle1
END INTERFACE LodeAngle

!----------------------------------------------------------------------------
!                                                    LodeAngle@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Lode angle of a tensor
!
! Returns the Lode angle of `obj`.
! The routine first finds `J2` and `J3` of `obj`.
! It then computes the angle as in [[Rank2Tensor_LodeAngle1]].
!
! If `isDeviatoric` is true, the routine uses `obj` as the deviatoric
! tensor. See [[Rank2Tensor_J2]] for the limits of this option.
!
! Returns:
!   ans : REAL(DFP) - Lode angle in radians
!
! Formula:
!   $$\cos 3\theta = \frac{3\sqrt{3}}{2}\frac{J_3}{J_2^{3/2}}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/LodeAngle_test_1.F90)
!
! See also: [[Rank2Tensor_LodeAngle1]], [[Rank2Tensor_J2]],
! [[Rank2Tensor_J3]]

INTERFACE LodeAngle
  MODULE PURE FUNCTION Rank2Tensor_LodeAngle2(obj, lodeType, &
                                              isDeviatoric) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    INTEGER(I4B), INTENT(IN) :: lodeType
    !! `SineLode` or `CosineLode`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isDeviatoric
    !! true if `obj` is already traceless, default is false
    REAL(DFP) :: ans
    !! lode angle in radians
  END FUNCTION Rank2Tensor_LodeAngle2
END INTERFACE LodeAngle

!----------------------------------------------------------------------------
!                                                    Isotropic@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Isotropic (hydrostatic) part of a tensor
!
! Returns the isotropic part of `obj`.
! This is the mean of the diagonal terms, times the identity tensor.
! The result has the symmetry flag set.
!
! `Iso` is a short name for `Isotropic`.
!
! Returns:
!   ans : `Rank2Tensor_` - symmetric tensor
!
! Formula:
!   $$\mathrm{iso}(T) = \frac{1}{3}\mathrm{tr}(T)\, I$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Isotropic_test_1.F90)
!
! See also: [[Rank2Tensor_Deviatoric]]

INTERFACE Isotropic
  MODULE PURE FUNCTION Rank2Tensor_Isotropic(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    TYPE(Rank2Tensor_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_Isotropic
END INTERFACE Isotropic

INTERFACE Iso
  MODULE PROCEDURE Rank2Tensor_Isotropic
END INTERFACE Iso

!----------------------------------------------------------------------------
!                                                   Deviatoric@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Deviatoric part of a tensor
!
! Returns the deviatoric part of `obj`.
! This is `obj` minus its isotropic part, so the trace is zero.
! The result keeps the symmetry flag of `obj`.
!
! `Dev` is a short name for `Deviatoric`.
!
! Returns:
!   ans : `Rank2Tensor_` - traceless, symmetric if `obj` is symmetric
!
! Formula:
!   $$\mathrm{dev}(T) = T - \frac{1}{3}\mathrm{tr}(T)\, I$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Isotropic_test_1.F90)
! - [test 1](|base|Rank2Tensor/examples/J2_test_1.F90)
! - [test 1](|base|Rank2Tensor/examples/Invariants_test_1.F90)
! - [test 1](|base|Rank2Tensor/examples/LodeAngle_test_1.F90)
!
! See also: [[Rank2Tensor_Isotropic]]

INTERFACE Deviatoric
  MODULE PURE FUNCTION Rank2Tensor_Deviatoric(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    TYPE(Rank2Tensor_) :: ans
    !! traceless tensor, symmetric if obj is symmetric
  END FUNCTION Rank2Tensor_Deviatoric
END INTERFACE Deviatoric

INTERFACE Dev
  MODULE PROCEDURE Rank2Tensor_Deviatoric
END INTERFACE Dev

!----------------------------------------------------------------------------
!                                                   Invariants@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Principal invariants of a tensor
!
! Returns the principal invariants $I_1$, $I_2$ and $I_3$ of the tensor
! `obj`. They are the trace, the second invariant and the determinant.
!
! If `isDeviatoric` is true, the routine sets $I_1$ to zero. Use this
! for a traceless tensor. The routine does not check that the tensor
! is traceless.
!
! Returns:
!   ans : REAL(DFP), SIZE(3) - $[I_1, I_2, I_3]$
!
! Formula:
!   $$I_1 = \mathrm{tr}(T),\quad
!   I_2 = \frac{1}{2}\left(I_1^2 - \mathrm{tr}(T^2)\right),\quad
!   I_3 = \det(T)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Invariants_test_1.F90)
!
! See also: [[Trace]], [[Det]]

INTERFACE Invariants
  MODULE PURE FUNCTION Rank2Tensor_Invariants(obj, isDeviatoric) &
    RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isDeviatoric
    !! if true, sets $I_1$ to zero; default is false
    REAL(DFP) :: ans(3)
    !! $[I_1, I_2, I_3]$, SIZE(3)
  END FUNCTION Rank2Tensor_Invariants
END INTERFACE Invariants

!----------------------------------------------------------------------------
!                                                        Eigen@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Eigenvalues and eigenvectors of a tensor
!
! Computes the eigenvalues and eigenvectors of the tensor `obj`.
! Column `k` of `QR` and `QI` holds the real and imaginary parts of
! eigenvector `k`. `WR(k)` and `WI(k)` hold the real and imaginary parts
! of eigenvalue `k`.
!
! If `obj%isSym` is true, the routine uses the Jacobi method. The
! imaginary parts are then zero. Otherwise it uses LAPACK GEEV.
!
! @note
! A non-symmetric tensor can have complex eigenvalues. Pass `QI` and
! `WI` to receive their imaginary parts. Without them, the routine
! drops those parts.
! @endnote
!
! @note
! The routine trusts the flag `obj%isSym`. It does not test the values.
! @endnote
!
! Formula:
!   $$T q_k = w_k q_k$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Eigen_test_1.F90)
!   symmetric and non-symmetric tensors

INTERFACE Eigen
  MODULE SUBROUTINE Rank2Tensor_Eigen(obj, QR, WR, QI, WI)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    REAL(DFP), INTENT(INOUT) :: QR(3, 3)
    !! real part of the eigenvectors (columns), SHAPE(3,3)
    REAL(DFP), INTENT(INOUT) :: WR(3)
    !! real part of the eigenvalues, SIZE(3)
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: QI(3, 3)
    !! imaginary part of eigenvectors, SHAPE(3,3); dropped if absent
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: WI(3)
    !! imaginary part of eigenvalues, SIZE(3); dropped if absent
  END SUBROUTINE Rank2Tensor_Eigen
END INTERFACE Eigen

!----------------------------------------------------------------------------
!                                                  PolarDecomp@InvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Polar decomposition of a tensor
!
! Splits the tensor `obj` into a rotation and two stretch tensors.
! The routine returns `R`, `U` and `V` with `obj = R U = V R`.
! `R` is a rotation. `U` and `V` are symmetric.
!
! The routine sets `R%isSym` to false, and `U%isSym` and `V%isSym` to
! true.
!
! @warning
! `obj` must have a positive determinant.
! @endwarning
!
! The method is Algorithm 3.1 of Higham and Noferini (2015).
!
! Formula:
!   $$T = R U = V R,\quad R^{T} R = I$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/PolarDecomp_test_1.F90)
! - [test 1](|base|Rank2Tensor/examples/RightStretch_test_1.F90)
!   checks the decomposition through `RightStretch`, `LeftStretch`
!   and `Rotation`
!
! See also: [[RotationPart]], [[RightStretch]], [[LeftStretch]]

INTERFACE PolarDecomp
  MODULE PURE SUBROUTINE Rank2Tensor_PolarDecomp(obj, R, U, V)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor T with det(T) > 0
    CLASS(Rank2Tensor_), INTENT(INOUT) :: R
    !! rotation (output)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: U
    !! right stretch, symmetric (output)
    CLASS(Rank2Tensor_), INTENT(INOUT) :: V
    !! left stretch, symmetric (output)
  END SUBROUTINE Rank2Tensor_PolarDecomp
END INTERFACE PolarDecomp

!----------------------------------------------------------------------------
!                                            Contraction@ContractionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Double contraction of two tensors
!
! Returns the double contraction of two tensors.
! It is the sum of the products of matching components.
!
! Returns:
!   ans : REAL(DFP) - the double contraction
!
! Formula:
!   $$A : B = A_{ij} B_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Contraction_test_1.F90)
!   covers all four `Contraction` overloads

INTERFACE Contraction
  MODULE PURE FUNCTION Rank2Tensor_Contraction1(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor B
    REAL(DFP) :: ans
    !! double contraction of A and B
  END FUNCTION Rank2Tensor_Contraction1
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                            Contraction@ContractionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Double contraction of a tensor and a Voigt tensor
!
! Returns the double contraction of a tensor `obj1` and a Voigt tensor
! `obj2`. The Voigt tensor stores a symmetric tensor. The routine
! contracts `obj1` with the full tensor it represents.
!
! Returns:
!   ans : REAL(DFP) - the double contraction
!
! Formula:
!   $$A : B = A_{ij} B_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Contraction_test_1.F90)
!   covers all four `Contraction` overloads

INTERFACE Contraction
  MODULE PURE FUNCTION Rank2Tensor_Contraction2(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    CLASS(VoigtRank2Tensor_), INTENT(IN) :: obj2
    !! symmetric tensor B in Voigt notation
    REAL(DFP) :: ans
    !! double contraction of A and B
  END FUNCTION Rank2Tensor_Contraction2
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                            Contraction@ContractionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Double contraction of a Voigt tensor and a tensor
!
! Returns the double contraction of a Voigt tensor `obj1` and a tensor
! `obj2`. The Voigt tensor stores a symmetric tensor. The routine
! contracts the full tensor it represents with `obj2`.
!
! Returns:
!   ans : REAL(DFP) - the double contraction
!
! Formula:
!   $$A : B = A_{ij} B_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Contraction_test_1.F90)
!   covers all four `Contraction` overloads

INTERFACE Contraction
  MODULE PURE FUNCTION Rank2Tensor_Contraction3(obj1, obj2) RESULT(ans)
    CLASS(VoigtRank2Tensor_), INTENT(IN) :: obj1
    !! symmetric tensor A in Voigt notation
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor B
    REAL(DFP) :: ans
    !! double contraction of A and B
  END FUNCTION Rank2Tensor_Contraction3
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                            Contraction@ContractionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-14
! summary: Double contraction of two Voigt tensors
!
! Returns the double contraction of two Voigt tensors.
! Each Voigt tensor stores a symmetric tensor.
! The routine contracts the full tensors they represent.
! The Voigt types of `obj1` and `obj2` may differ.
!
! Returns:
!   ans : REAL(DFP) - the double contraction
!
! Formula:
!   $$A : B = A_{ij} B_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Contraction_test_1.F90)
!   covers all four `Contraction` overloads

INTERFACE Contraction
  MODULE PURE FUNCTION Rank2Tensor_Contraction4(obj1, obj2) RESULT(ans)
    CLASS(VoigtRank2Tensor_), INTENT(IN) :: obj1
    !! symmetric tensor A in Voigt notation
    CLASS(VoigtRank2Tensor_), INTENT(IN) :: obj2
    !! symmetric tensor B in Voigt notation
    REAL(DFP) :: ans
    !! double contraction of A and B
  END FUNCTION Rank2Tensor_Contraction4
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                       +@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Addition of two tensors
!
! Adds two tensors component by component. The result is symmetric only
! if both tensors are symmetric.
!
! Returns:
!   ans : `Rank2Tensor_` - the sum `obj1 + obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = A_{ij} + B_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(+)
  MODULE PURE FUNCTION Rank2Tensor_AddObjObj(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor B
    TYPE(Rank2Tensor_) :: ans
    !! symmetric if both A and B are symmetric
  END FUNCTION Rank2Tensor_AddObjObj
END INTERFACE OPERATOR(+)

!----------------------------------------------------------------------------
!                                                       +@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Addition of a tensor and a scalar
!
! Adds the scalar `obj2` to every component of the tensor `obj1`.
! The result is symmetric if `obj1` is symmetric.
!
! @note
! This changes all nine components, not only the diagonal.
! @endnote
!
! Returns:
!   ans : `Rank2Tensor_` - the sum `obj1 + obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = A_{ij} + s$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(+)
  MODULE PURE FUNCTION Rank2Tensor_AddObjScalar(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    REAL(DFP), INTENT(IN) :: obj2
    !! scalar s
    TYPE(Rank2Tensor_) :: ans
    !! sum, symmetric if `obj1` is symmetric
  END FUNCTION Rank2Tensor_AddObjScalar
END INTERFACE OPERATOR(+)

!----------------------------------------------------------------------------
!                                                       +@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Addition of a scalar and a tensor
!
! Adds the scalar `obj1` to every component of the tensor `obj2`.
! The result is symmetric if `obj2` is symmetric.
!
! @note
! This changes all nine components, not only the diagonal.
! @endnote
!
! Returns:
!   ans : `Rank2Tensor_` - the sum `obj1 + obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = s + A_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(+)
  MODULE PURE FUNCTION Rank2Tensor_AddScalarObj(obj1, obj2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: obj1
    !! scalar s
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor A
    TYPE(Rank2Tensor_) :: ans
    !! sum, symmetric if `obj2` is symmetric
  END FUNCTION Rank2Tensor_AddScalarObj
END INTERFACE OPERATOR(+)

!----------------------------------------------------------------------------
!                                                       -@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Subtraction of two tensors
!
! Subtracts `obj2` from `obj1` component by component.
! The `isSym` flag of the result is true only if both tensors have it set.
!
! Returns:
!   ans : `Rank2Tensor_` - the difference `obj1 - obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = A_{ij} - B_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(-)
  MODULE PURE FUNCTION Rank2Tensor_MinusObjObj(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor B
    TYPE(Rank2Tensor_) :: ans
    !! symmetric if both A and B are symmetric
  END FUNCTION Rank2Tensor_MinusObjObj
END INTERFACE OPERATOR(-)

!----------------------------------------------------------------------------
!                                                       -@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Subtraction of a scalar from a tensor
!
! Subtracts the scalar `obj2` from every component of the tensor `obj1`.
! The result keeps the `isSym` flag of `obj1`.
!
! @note
! The scalar acts on all nine components, not only the diagonal.
! @endnote
!
! Returns:
!   ans : `Rank2Tensor_` - the difference `obj1 - obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = A_{ij} - s$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(-)
  MODULE PURE FUNCTION Rank2Tensor_MinusObjScalar(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    REAL(DFP), INTENT(IN) :: obj2
    !! scalar s
    TYPE(Rank2Tensor_) :: ans
    !! difference, with the `isSym` flag of `obj1`
  END FUNCTION Rank2Tensor_MinusObjScalar
END INTERFACE OPERATOR(-)

!----------------------------------------------------------------------------
!                                                       -@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Subtraction of a tensor from a scalar
!
! Subtracts every component of the tensor `obj2` from the scalar `obj1`.
! The result keeps the `isSym` flag of `obj2`.
!
! @note
! The scalar acts on all nine components, not only the diagonal.
! @endnote
!
! Returns:
!   ans : `Rank2Tensor_` - the difference `obj1 - obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = s - A_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(-)
  MODULE PURE FUNCTION Rank2Tensor_MinusScalarObj(obj1, obj2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: obj1
    !! scalar s
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor A
    TYPE(Rank2Tensor_) :: ans
    !! difference, with the `isSym` flag of `obj2`
  END FUNCTION Rank2Tensor_MinusScalarObj
END INTERFACE OPERATOR(-)

!----------------------------------------------------------------------------
!                                                       *@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Element-wise (Hadamard) product of two tensors
!
! Multiplies `obj1` and `obj2` component by component.
! The `isSym` flag of the result is true only if both tensors have it set.
!
! @note
! This is not the matrix product. Use `MATMUL` for $A \cdot B$.
! @endnote
!
! Returns:
!   ans : `Rank2Tensor_` - the element-wise product `obj1 * obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = A_{ij} B_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(*)
  MODULE PURE FUNCTION Rank2Tensor_TimesObjObj(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor B
    TYPE(Rank2Tensor_) :: ans
    !! symmetric if both A and B are symmetric
  END FUNCTION Rank2Tensor_TimesObjObj
END INTERFACE OPERATOR(*)

!----------------------------------------------------------------------------
!                                                       *@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Tensor times scalar
!
! Multiplies every component of the tensor `obj1` by the scalar `obj2`.
! The result keeps the `isSym` flag of `obj1`.
!
! Returns:
!   ans : `Rank2Tensor_` - the product `obj1 * obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = s A_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(*)
  MODULE PURE FUNCTION Rank2Tensor_TimesObjScalar(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    REAL(DFP), INTENT(IN) :: obj2
    !! scalar s
    TYPE(Rank2Tensor_) :: ans
    !! product, with the `isSym` flag of `obj1`
  END FUNCTION Rank2Tensor_TimesObjScalar
END INTERFACE OPERATOR(*)

!----------------------------------------------------------------------------
!                                                       *@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Scalar times tensor
!
! Multiplies every component of the tensor `obj2` by the scalar `obj1`.
! The result keeps the `isSym` flag of `obj2`.
!
! Returns:
!   ans : `Rank2Tensor_` - the product `obj1 * obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = s A_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(*)
  MODULE PURE FUNCTION Rank2Tensor_TimesScalarObj(obj1, obj2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: obj1
    !! scalar s
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor A
    TYPE(Rank2Tensor_) :: ans
    !! product, with the `isSym` flag of `obj2`
  END FUNCTION Rank2Tensor_TimesScalarObj
END INTERFACE OPERATOR(*)

!----------------------------------------------------------------------------
!                                                       /@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Element-wise division of two tensors
!
! Divides `obj1` by `obj2` component by component.
! The `isSym` flag of the result is true only if both tensors have it set.
!
! @warning
! The routine does not check for zero components in `obj2`.
! @endwarning
!
! Returns:
!   ans : `Rank2Tensor_` - the quotient `obj1 / obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = A_{ij} / B_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(/)
  MODULE PURE FUNCTION Rank2Tensor_DivObjObj(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor B
    TYPE(Rank2Tensor_) :: ans
    !! symmetric if both A and B are symmetric
  END FUNCTION Rank2Tensor_DivObjObj
END INTERFACE OPERATOR(/)

!----------------------------------------------------------------------------
!                                                       /@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Tensor divided by scalar
!
! Divides every component of the tensor `obj1` by the scalar `obj2`.
! The result keeps the `isSym` flag of `obj1`.
!
! @warning
! The routine does not check whether `obj2` is zero.
! @endwarning
!
! Returns:
!   ans : `Rank2Tensor_` - the quotient `obj1 / obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = A_{ij} / s$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(/)
  MODULE PURE FUNCTION Rank2Tensor_DivObjScalar(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    REAL(DFP), INTENT(IN) :: obj2
    !! scalar s
    TYPE(Rank2Tensor_) :: ans
    !! quotient, with the `isSym` flag of `obj1`
  END FUNCTION Rank2Tensor_DivObjScalar
END INTERFACE OPERATOR(/)

!----------------------------------------------------------------------------
!                                                       /@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Scalar divided element-wise by a tensor
!
! Divides the scalar `obj1` by every component of the tensor `obj2`.
! The result keeps the `isSym` flag of `obj2`.
!
! @warning
! The routine does not check for zero components in `obj2`.
! @endwarning
!
! Returns:
!   ans : `Rank2Tensor_` - the quotient `obj1 / obj2`
!
! Formula:
!   $$\mathrm{ans}_{ij} = s / A_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Operator_test_1.F90)
!   covers all `+`, `-`, `*` and `/` overloads

INTERFACE OPERATOR(/)
  MODULE PURE FUNCTION Rank2Tensor_DivScalarObj(obj1, obj2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: obj1
    !! scalar s
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor A
    TYPE(Rank2Tensor_) :: ans
    !! quotient, with the `isSym` flag of `obj2`
  END FUNCTION Rank2Tensor_DivScalarObj
END INTERFACE OPERATOR(/)

!----------------------------------------------------------------------------
!                                                   MATMUL@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Single contraction of two tensors
!
! Multiplies two tensors as 3x3 matrices.
! This is the single contraction of `obj1` and `obj2`.
! The result is never flagged symmetric, so its `isSym` is false.
!
! @note
! The order matters. `MATMUL(A, B)` is in general not `MATMUL(B, A)`.
! @endnote
!
! Returns:
!   ans : `Rank2Tensor_` - the product of `obj1` and `obj2`
!
! Formula:
!   $$(A \cdot B)_{ij} = A_{ik} B_{kj}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/MATMUL_test_1.F90)
!   covers all three `MATMUL` overloads

INTERFACE MATMUL
  MODULE PURE FUNCTION Rank2Tensor_MatmulObjObj(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor B
    TYPE(Rank2Tensor_) :: ans
    !! matrix product, never flagged symmetric
  END FUNCTION Rank2Tensor_MatmulObjObj
END INTERFACE MATMUL

!----------------------------------------------------------------------------
!                                                   MATMUL@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Tensor times vector
!
! Multiplies the tensor `obj1` by the column vector `obj2`.
! The result is a vector of size 3.
!
! Returns:
!   ans : REAL(DFP), SIZE(3)
!
! Formula:
!   $$(A v)_{i} = A_{ij} v_{j}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/MATMUL_test_1.F90)
!   also covers the other `MATMUL` overloads
!
! See also: [[Rank2Tensor_MatmulVecObj]]

INTERFACE MATMUL
  MODULE PURE FUNCTION Rank2Tensor_MatmulObjVec(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    REAL(DFP), INTENT(IN) :: obj2(3)
    !! vector v, SIZE(3)
    REAL(DFP) :: ans(3)
    !! REAL(DFP), SIZE(3)
  END FUNCTION Rank2Tensor_MatmulObjVec
END INTERFACE MATMUL

!----------------------------------------------------------------------------
!                                                   MATMUL@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Vector times tensor
!
! Multiplies the row vector `obj1` by the tensor `obj2`.
! The result is a vector of size 3.
!
! Returns:
!   ans : REAL(DFP), SIZE(3)
!
! Formula:
!   $$(v A)_{j} = v_{i} A_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/MATMUL_test_1.F90)
!   also covers the other `MATMUL` overloads
!
! See also: [[Rank2Tensor_MatmulObjVec]]

INTERFACE MATMUL
  MODULE PURE FUNCTION Rank2Tensor_MatmulVecObj(obj1, obj2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: obj1(3)
    !! vector v, SIZE(3)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor A
    REAL(DFP) :: ans(3)
    !! REAL(DFP), SIZE(3)
  END FUNCTION Rank2Tensor_MatmulVecObj
END INTERFACE MATMUL

!----------------------------------------------------------------------------
!                                                   Pullback@PullbackMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Pull back of a tensor to the reference configuration
!
! Maps the spatial tensor `T` to the reference configuration.
! `indx1` and `indx2` give the variance of the first and second index.
! Each is `"CONTRAVAR"`, `"COVAR"` or `"NA"`, which means no
! transformation.
! Any other value acts like `"NA"`.
! The function trims blanks around both values.
!
! The `isSym` flag of the result is `.FALSE.`.
!
! Returns:
!   ans : `Rank2Tensor_` - material tensor
!
! Formula:
!   $$\text{CONTRAVAR, CONTRAVAR}: F^{-1} T F^{-T},\quad
!   \text{COVAR, COVAR}: F^{T} T F$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Pullback_test_1.F90)
!   also covers the vector overload and `PushForward`
!
! See also: [[PushForward]]

INTERFACE Pullback
  MODULE PURE FUNCTION Rank2Tensor_Pullback1(T, F, indx1, indx2) &
    RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: T
    !! spatial tensor
    CLASS(Rank2Tensor_), INTENT(IN) :: F
    !! deformation gradient
    CHARACTER(*), INTENT(IN) :: indx1
    !! variance of the first index
    CHARACTER(*), INTENT(IN) :: indx2
    !! variance of the second index
    TYPE(Rank2Tensor_) :: ans
    !! material tensor
  END FUNCTION Rank2Tensor_Pullback1
END INTERFACE Pullback

!----------------------------------------------------------------------------
!                                                   Pullback@PullbackMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Pull back of a vector to the reference configuration
!
! Maps the spatial vector `vec` to the reference configuration.
! `indx1` gives the variance of the vector index.
! It is `"CONTRAVAR"`, `"COVAR"` or `"NA"`, which means no
! transformation.
! Any other value acts like `"NA"`.
! The function trims blanks around `indx1`.
!
! Returns:
!   ans : REAL(DFP), SIZE(3) - material vector
!
! Formula:
!   $$\text{CONTRAVAR}: F^{-1} v,\quad \text{COVAR}: F^{T} v$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Pullback_test_1.F90)
!   also covers the tensor overload and `PushForward`
!
! See also: [[Pullback]], [[PushForward]]

INTERFACE Pullback
  MODULE PURE FUNCTION Rank2Tensor_Pullback2(vec, F, indx1) RESULT(ans)
    REAL(DFP), INTENT(IN) :: vec(3)
    !! spatial vector, SIZE(3)
    CLASS(Rank2Tensor_), INTENT(IN) :: F
    !! deformation gradient
    CHARACTER(*), INTENT(IN) :: indx1
    !! `"CONTRAVAR"`, `"COVAR"` or `"NA"`
    REAL(DFP) :: ans(3)
    !! material vector, SIZE(3)
  END FUNCTION Rank2Tensor_Pullback2
END INTERFACE Pullback

!----------------------------------------------------------------------------
!                                             PushForward@PushForwardMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Push forward of a tensor to the current configuration
!
! Maps the material tensor `T` to the current configuration.
! `indx1` and `indx2` give the variance of the first and second index.
! Each is `"CONTRAVAR"`, `"COVAR"` or `"NA"`, which means no
! transformation.
! Any other value acts like `"NA"`.
! The function trims blanks around both values.
!
! The `isSym` flag of the result is `.FALSE.`.
!
! Returns:
!   ans : `Rank2Tensor_` - spatial tensor
!
! Formula:
!   $$\text{CONTRAVAR, CONTRAVAR}: F T F^{T},\quad
!   \text{COVAR, COVAR}: F^{-T} T F^{-1}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Pullback_test_1.F90)
!   also covers `Pullback`
!
! See also: [[Pullback]]

INTERFACE PushForward
  MODULE PURE FUNCTION Rank2Tensor_PushForward1(T, F, indx1, indx2) &
    RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: T
    !! material tensor
    CLASS(Rank2Tensor_), INTENT(IN) :: F
    !! deformation gradient
    CHARACTER(*), INTENT(IN) :: indx1
    !! variance of the first index
    CHARACTER(*), INTENT(IN) :: indx2
    !! variance of the second index
    TYPE(Rank2Tensor_) :: ans
    !! spatial tensor
  END FUNCTION Rank2Tensor_PushForward1
END INTERFACE PushForward

!----------------------------------------------------------------------------
!                                             PushForward@PushForwardMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Push forward of a vector to the current configuration
!
! Maps the material vector `vec` to the current configuration.
! `indx1` gives the variance of the vector index.
! It is `"CONTRAVAR"`, `"COVAR"` or `"NA"`, which means no
! transformation.
! Any other value acts like `"NA"`.
! The function trims blanks around `indx1`.
!
! Returns:
!   ans : REAL(DFP), SIZE(3) - spatial vector
!
! Formula:
!   $$\text{CONTRAVAR}: F v,\quad \text{COVAR}: F^{-T} v$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Pullback_test_1.F90)
!   checks the vector push forward against the pull back
!
! See also: [[PushForward]], [[Pullback]]

INTERFACE PushForward
  MODULE PURE FUNCTION Rank2Tensor_PushForward2(vec, F, indx1) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: vec(3)
    !! material vector, SIZE(3)
    CLASS(Rank2Tensor_), INTENT(IN) :: F
    !! deformation gradient
    CHARACTER(*), INTENT(IN) :: indx1
    !! `"CONTRAVAR"`, `"COVAR"` or `"NA"`
    REAL(DFP) :: ans(3)
    !! spatial vector, SIZE(3)
  END FUNCTION Rank2Tensor_PushForward2
END INTERFACE PushForward

!----------------------------------------------------------------------------
!                                                    Otimes@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Dyadic product of two vectors
!
! Returns the dyadic product of `a` and `b` as a [[Rank2Tensor_]].
! The `isSym` flag of the result is `.FALSE.`.
!
! Returns:
!   ans : `Rank2Tensor_` - dyadic product
!
! Formula:
!   $$(a \otimes b)_{ij} = a_{i} b_{j}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Otimes_test_1.F90)
!
! See also: [[Rank2Tensor_OtimesObjObj]]

INTERFACE Otimes
  MODULE PURE FUNCTION Rank2Tensor_OtimesVecVec(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(3)
    !! vector a, SIZE(3)
    REAL(DFP), INTENT(IN) :: b(3)
    !! vector b, SIZE(3)
    TYPE(Rank2Tensor_) :: ans
    !! dyadic product of `a` and `b`
  END FUNCTION Rank2Tensor_OtimesVecVec
END INTERFACE Otimes

!----------------------------------------------------------------------------
!                                                    Otimes@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Dyadic product of two rank-2 tensors
!
! Returns the dyadic product of `obj1` and `obj2` as a rank-4 array.
! The result is a plain array, not a [[Rank2Tensor_]].
!
! Returns:
!   ans : REAL(DFP), SHAPE(3,3,3,3) - rank-4 tensor
!
! Formula:
!   $$(A \otimes B)_{ijkl} = A_{ij} B_{kl}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Otimes_test_1.F90)
!
! See also: [[Rank2Tensor_OtimesVecVec]]

INTERFACE Otimes
  MODULE PURE FUNCTION Rank2Tensor_OtimesObjObj(obj1, obj2) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj1
    !! tensor A
    CLASS(Rank2Tensor_), INTENT(IN) :: obj2
    !! tensor B
    REAL(DFP) :: ans(3, 3, 3, 3)
    !! rank-4 tensor, SHAPE(3,3,3,3)
  END FUNCTION Rank2Tensor_OtimesObjObj
END INTERFACE Otimes

!----------------------------------------------------------------------------
!                                           PrincipalValues@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Principal values of a tensor
!
! Returns the three eigenvalues of `obj` in descending order.
! It keeps only the real parts.
! For a symmetric tensor these are the principal values.
!
! Returns:
!   ans : REAL(DFP), SIZE(3) - $\lambda_1 \ge \lambda_2 \ge \lambda_3$
!
! Formula:
!   $$\det(T - \lambda I) = 0$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/PrincipalValues_test_1.F90)
!
! See also: [[SpectralRadius]]

INTERFACE PrincipalValues
  MODULE FUNCTION Rank2Tensor_PrincipalValues(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    REAL(DFP) :: ans(3)
    !! $\lambda_1 \ge \lambda_2 \ge \lambda_3$, SIZE(3)
  END FUNCTION Rank2Tensor_PrincipalValues
END INTERFACE PrincipalValues

!----------------------------------------------------------------------------
!                                            SpectralRadius@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Spectral radius of a tensor
!
! Returns the spectral radius of `obj`.
! This is the largest modulus among the three eigenvalues.
! The eigenvalues may be complex.
!
! Returns:
!   ans : REAL(DFP) - largest modulus of the eigenvalues
!
! Formula:
!   $$\rho(T) = \max_{k} |\lambda_k|$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/PrincipalValues_test_1.F90)
!   also checks `SpectralRadius`
!
! See also: [[PrincipalValues]]

INTERFACE SpectralRadius
  MODULE FUNCTION Rank2Tensor_SpectralRadius(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    REAL(DFP) :: ans
    !! largest modulus of the (complex) eigenvalues
  END FUNCTION Rank2Tensor_SpectralRadius
END INTERFACE SpectralRadius

!----------------------------------------------------------------------------
!                                              RotationPart@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Rotation part of the polar decomposition
!
! Returns the rotation `R` of the polar decomposition of `obj`.
! The decomposition is `obj = R U = V R`.
! The result is a proper orthogonal tensor with `isSym` false.
!
! @warning
! `obj` must have a positive determinant.
! @endwarning
!
! Returns:
!   ans : `Rank2Tensor_` - proper orthogonal tensor R
!
! Formula:
!   $$T = R U,\quad R^{T} R = I,\quad \det R = 1$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/PolarDecomp_test_1.F90)
!
! See also: [[PolarDecomp]], [[Rotation]]

INTERFACE RotationPart
  MODULE PURE FUNCTION Rank2Tensor_RotationPart(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor T with det(T) > 0
    TYPE(Rank2Tensor_) :: ans
    !! proper orthogonal tensor R
  END FUNCTION Rank2Tensor_RotationPart
END INTERFACE RotationPart

!----------------------------------------------------------------------------
!                                                       Exp@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Exponential of a tensor
!
! Returns the matrix exponential of `obj`.
! The method is scaling and squaring with a diagonal Pade approximant
! of order 6, see Moler and Van Loan (2003).
!
! If `obj` is symmetric, the result is symmetric too.
!
! Returns:
!   ans : `Rank2Tensor_` - exponential of obj
!
! Formula:
!   $$\exp(T) = \sum_{k=0}^{\infty} \frac{T^{k}}{k!}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Exp_test_1.F90)

INTERFACE Exp
  MODULE PURE FUNCTION Rank2Tensor_Exp(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! tensor
    TYPE(Rank2Tensor_) :: ans
    !! symmetric if obj is symmetric
  END FUNCTION Rank2Tensor_Exp
END INTERFACE Exp

!----------------------------------------------------------------------------
!                            DeformationGradient@DeformationGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns a [[DeformationGradient_]]
!
! Returns a [[DeformationGradient_]].
! `F` takes its components from `obj`.
! If `obj` is absent, `F` is the identity, which is the undeformed state.
!
! Changes:
!   - 2026-12-11: Without `obj`, `F` is the identity instead of zero
!
! Returns:
!   ans : `DeformationGradient_` - the deformation gradient
!
! Formula:
!   $$F = \frac{\partial x}{\partial X}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/DeformationGradient_test_1.F90)
! - [test 2](|base|Rank2Tensor/examples/DeformationGradient_test_2.F90)
!   without argument
!
! See also: [[DeformationGradient_Pointer]]

INTERFACE DeformationGradient
  MODULE PURE FUNCTION Rank2Tensor_DeformationGradient1(obj) RESULT(ans)
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: obj
    !! components; if absent `F` is the identity
    TYPE(DeformationGradient_) :: ans
    !! deformation gradient
  END FUNCTION Rank2Tensor_DeformationGradient1
END INTERFACE DeformationGradient

!----------------------------------------------------------------------------
!                            DeformationGradient@DeformationGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a [[DeformationGradient_]] from a 3x3 matrix
!
! Returns a [[DeformationGradient_]].
! `F` takes its components from `mat`.
!
! Returns:
!   ans : `DeformationGradient_` - the deformation gradient
!
! Formula:
!   $$F_{ij} = \mathrm{mat}_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/DeformationGradient_test_1.F90)
!
! See also: [[DeformationGradient_Pointer]]

INTERFACE DeformationGradient
  MODULE PURE FUNCTION Rank2Tensor_DeformationGradient2(mat) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! components of F, SHAPE(3,3)
    TYPE(DeformationGradient_) :: ans
    !! deformation gradient
  END FUNCTION Rank2Tensor_DeformationGradient2
END INTERFACE DeformationGradient

!----------------------------------------------------------------------------
!                    DeformationGradient_Pointer@DeformationGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns a pointer to a new [[DeformationGradient_]]
!
! Allocates a new [[DeformationGradient_]] and returns a pointer to it.
! `F` takes its components from `obj`.
! If `obj` is absent, `F` is the identity, which is the undeformed state.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Changes:
!   - 2026-12-11: Without `obj`, `F` is the identity instead of zero
!
! Returns:
!   ans : `CLASS(DeformationGradient_), POINTER` - new object
!
! Formula:
!   $$F = \frac{\partial x}{\partial X}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/DeformationGradient_test_1.F90)
! - [test 2](|base|Rank2Tensor/examples/DeformationGradient_test_2.F90)
!   without argument
!
! See also: [[DeformationGradient]]

INTERFACE DeformationGradient_Pointer
  MODULE PURE FUNCTION Rank2Tensor_DeformationGradientPtr1(obj) &
    RESULT(ans)
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: obj
    !! components; if absent `F` is the identity
    CLASS(DeformationGradient_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_DeformationGradientPtr1
END INTERFACE DeformationGradient_Pointer

!----------------------------------------------------------------------------
!                    DeformationGradient_Pointer@DeformationGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a pointer to a new [[DeformationGradient_]]
!
! Allocates a new [[DeformationGradient_]] and returns a pointer to it.
! `F` takes its components from `mat`.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(DeformationGradient_), POINTER` - new object
!
! Formula:
!   $$F_{ij} = \mathrm{mat}_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/DeformationGradient_test_1.F90)
!
! See also: [[DeformationGradient]]

INTERFACE DeformationGradient_Pointer
  MODULE PURE FUNCTION Rank2Tensor_DeformationGradientPtr2(mat) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! components of F, SHAPE(3,3)
    CLASS(DeformationGradient_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_DeformationGradientPtr2
END INTERFACE DeformationGradient_Pointer

!----------------------------------------------------------------------------
!                                       Jacobian@DeformationGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Volume ratio of a deformation gradient
!
! Returns the Jacobian `J` of the deformation gradient `F`.
! This is the ratio of the current volume to the reference volume.
! It equals the determinant of `F`.
!
! Returns:
!   ans : REAL(DFP) - determinant of F
!
! Formula:
!   $$J = \det F$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Jacobian_test_1.F90)

INTERFACE Jacobian
  MODULE PURE FUNCTION Rank2Tensor_Jacobian(F) RESULT(ans)
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    REAL(DFP) :: ans
    !! Jacobian J = det(F)
  END FUNCTION Rank2Tensor_Jacobian
END INTERFACE Jacobian

!----------------------------------------------------------------------------
!                                   RightStretch@DeformationGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Right stretch tensor of a deformation gradient
!
! Returns the right stretch tensor `U` of the polar decomposition of `F`.
! The decomposition is `F = R U`.
! The result is symmetric and positive definite.
!
! @warning
! `F` must have a positive determinant.
! @endwarning
!
! Returns:
!   ans : `Rank2Tensor_` - symmetric positive definite tensor U
!
! Formula:
!   $$F = R U,\quad U^{2} = F^{T} F$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/RightStretch_test_1.F90)
!   also checks `LeftStretch` and `Rotation`
! - [test 2](|base|Rank2Tensor/examples/LeftCauchyGreen_test_1.F90)
!
! See also: [[LeftStretch]], [[Rotation]], [[PolarDecomp]]

INTERFACE RightStretch
  MODULE PURE FUNCTION Rank2Tensor_RightStretch(F) RESULT(ans)
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(Rank2Tensor_) :: ans
    !! symmetric positive definite U
  END FUNCTION Rank2Tensor_RightStretch
END INTERFACE RightStretch

!----------------------------------------------------------------------------
!                                    LeftStretch@DeformationGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Left stretch tensor of a deformation gradient
!
! Returns the left stretch tensor `V` of the polar decomposition of `F`.
! The decomposition is `F = V R`.
! The result is symmetric and positive definite.
!
! @warning
! `F` must have a positive determinant.
! @endwarning
!
! Returns:
!   ans : `Rank2Tensor_` - symmetric positive definite tensor V
!
! Formula:
!   $$F = V R,\quad V^{2} = F F^{T}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/RightStretch_test_1.F90)
!   also checks `RightStretch` and `Rotation`
! - [test 2](|base|Rank2Tensor/examples/LeftCauchyGreen_test_1.F90)
!
! See also: [[RightStretch]], [[Rotation]], [[PolarDecomp]]

INTERFACE LeftStretch
  MODULE PURE FUNCTION Rank2Tensor_LeftStretch(F) RESULT(ans)
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(Rank2Tensor_) :: ans
    !! symmetric positive definite V
  END FUNCTION Rank2Tensor_LeftStretch
END INTERFACE LeftStretch

!----------------------------------------------------------------------------
!                                       Rotation@DeformationGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Rotation tensor of a deformation gradient
!
! Returns the rotation tensor `R` of the polar decomposition of `F`.
! The decomposition is `F = R U = V R`.
! The result is a proper orthogonal tensor with `isSym` false.
!
! @warning
! `F` must have a positive determinant.
! @endwarning
!
! Returns:
!   ans : `Rank2Tensor_` - proper orthogonal tensor R
!
! Formula:
!   $$F = R U = V R,\quad R^{T} R = I$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/RightStretch_test_1.F90)
!   also checks `RightStretch` and `LeftStretch`
!
! See also: [[RightStretch]], [[LeftStretch]], [[PolarDecomp]]

INTERFACE Rotation
  MODULE PURE FUNCTION Rank2Tensor_Rotation(F) RESULT(ans)
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(Rank2Tensor_) :: ans
    !! proper orthogonal R
  END FUNCTION Rank2Tensor_Rotation
END INTERFACE Rotation

!----------------------------------------------------------------------------
!                               PrincipalStretch@DeformationGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Principal stretches of a deformation gradient
!
! Returns the three principal stretches of the deformation gradient `F`.
! They are the square roots of the eigenvalues of `F^T F`.
! Small negative eigenvalues from round-off count as zero.
! The routine returns the stretches in descending order.
!
! Returns:
!   ans : REAL(DFP), SIZE(3) - stretches in descending order
!
! Formula:
!   $$\lambda_k = \sqrt{\mathrm{eig}_k(F^{T} F)}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/RightStretch_test_1.F90)
!
! See also: [[RightStretch]], [[LeftStretch]]

INTERFACE PrincipalStretch
  MODULE PURE FUNCTION Rank2Tensor_PrincipalStretch(F) RESULT(ans)
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    REAL(DFP) :: ans(3)
    !! stretches in descending order, SIZE(3)
  END FUNCTION Rank2Tensor_PrincipalStretch
END INTERFACE PrincipalStretch

!----------------------------------------------------------------------------
!                                    LeftCauchyGreen@CauchyGreenMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns a [[LeftCauchyGreen_]] tensor
!
! Returns the left Cauchy-Green tensor `b`.
! The result is symmetric, and `isSym` is true.
!
! The routine uses the first argument that is present.
!
! 1. If `F` is present, it takes `b = F F^T`.
! 2. Otherwise, if `V` is present, it takes `b = V V`.
! 3. Otherwise, `b` is the identity.
!
! Returns:
!   ans : `LeftCauchyGreen_` - symmetric tensor
!
! Formula:
!   $$b = F F^{T} = V^{2}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/LeftCauchyGreen_test_1.F90)
!   also calls it with no argument
!
! See also: [[LeftCauchyGreen_Pointer]], [[RightCauchyGreen]]

INTERFACE LeftCauchyGreen
  MODULE PURE FUNCTION Rank2Tensor_LeftCauchyGreen(F, V) RESULT(ans)
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: F
    !! deformation gradient
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: V
    !! left stretch tensor
    TYPE(LeftCauchyGreen_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_LeftCauchyGreen
END INTERFACE LeftCauchyGreen

!----------------------------------------------------------------------------
!                            LeftCauchyGreen_Pointer@CauchyGreenMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns a pointer to a new [[LeftCauchyGreen_]] tensor
!
! Allocates a new [[LeftCauchyGreen_]] and returns a pointer to it.
! The value follows the rules of [[LeftCauchyGreen]].
! If both `F` and `V` are absent, the result is the identity.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(LeftCauchyGreen_), POINTER` - new object
!
! Formula:
!   $$b = F F^{T} = V^{2}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/LeftCauchyGreen_test_1.F90)
!
! See also: [[LeftCauchyGreen]]

INTERFACE LeftCauchyGreen_Pointer
  MODULE PURE FUNCTION Rank2Tensor_LeftCauchyGreenPtr(F, V) RESULT(ans)
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: F
    !! deformation gradient
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: V
    !! left stretch tensor
    CLASS(LeftCauchyGreen_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_LeftCauchyGreenPtr
END INTERFACE LeftCauchyGreen_Pointer

!----------------------------------------------------------------------------
!                                   RightCauchyGreen@CauchyGreenMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns a [[RightCauchyGreen_]] tensor
!
! Returns the right Cauchy-Green tensor `C`.
! The result is symmetric, and `isSym` is true.
!
! The routine uses the first argument that is present.
!
! 1. If `F` is present, it takes `C = F^T F`.
! 2. Otherwise, if `U` is present, it takes `C = U U`.
! 3. Otherwise, `C` is the identity.
!
! Returns:
!   ans : `RightCauchyGreen_` - symmetric tensor
!
! Formula:
!   $$C = F^{T} F = U^{2}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/LeftCauchyGreen_test_1.F90)
!   also calls it with no argument
!
! See also: [[RightCauchyGreen_Pointer]], [[LeftCauchyGreen]]

INTERFACE RightCauchyGreen
  MODULE PURE FUNCTION Rank2Tensor_RightCauchyGreen(F, U) RESULT(ans)
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: F
    !! deformation gradient
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: U
    !! right stretch tensor
    TYPE(RightCauchyGreen_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_RightCauchyGreen
END INTERFACE RightCauchyGreen

!----------------------------------------------------------------------------
!                           RightCauchyGreen_Pointer@CauchyGreenMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns a pointer to a new [[RightCauchyGreen_]] tensor
!
! Allocates a new [[RightCauchyGreen_]] and returns a pointer to it.
! The value follows the rules of [[RightCauchyGreen]].
! If both `F` and `U` are absent, the result is the identity.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(RightCauchyGreen_), POINTER` - new object
!
! Formula:
!   $$C = F^{T} F = U^{2}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/LeftCauchyGreen_test_1.F90)
!
! See also: [[RightCauchyGreen]]

INTERFACE RightCauchyGreen_Pointer
  MODULE PURE FUNCTION Rank2Tensor_RightCauchyGreenPtr(F, U) RESULT(ans)
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: F
    !! deformation gradient
    CLASS(Rank2Tensor_), OPTIONAL, INTENT(IN) :: U
    !! right stretch tensor
    CLASS(RightCauchyGreen_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_RightCauchyGreenPtr
END INTERFACE RightCauchyGreen_Pointer

!----------------------------------------------------------------------------
!                                               GreenStrain@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Green-Lagrange strain from a deformation gradient
!
! Returns the Green-Lagrange strain `E` of the deformation gradient `F`.
! The result is symmetric, and `isSym` is true.
!
! Returns:
!   ans : `GreenStrain_` - symmetric tensor
!
! Formula:
!   $$E = \frac{1}{2}\left(F^{T} F - I\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/GreenStrain_test_1.F90)
!
! See also: [[AlmansiStrain]], [[GreenStrain_Pointer]]

INTERFACE GreenStrain
  MODULE PURE FUNCTION Rank2Tensor_GreenStrain1(F) RESULT(ans)
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(GreenStrain_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_GreenStrain1
END INTERFACE GreenStrain

!----------------------------------------------------------------------------
!                                               GreenStrain@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Green-Lagrange strain from the right Cauchy-Green tensor
!
! Returns the Green-Lagrange strain `E` computed from the right
! Cauchy-Green tensor `C`.
! The result is symmetric, and `isSym` is true.
!
! Returns:
!   ans : `GreenStrain_` - symmetric tensor
!
! Formula:
!   $$E = \frac{1}{2}\left(C - I\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/GreenStrain_test_1.F90)
!
! See also: [[RightCauchyGreen]], [[GreenStrain_Pointer]]

INTERFACE GreenStrain
  MODULE PURE FUNCTION Rank2Tensor_GreenStrain2(C) RESULT(ans)
    CLASS(RightCauchyGreen_), INTENT(IN) :: C
    !! right Cauchy-Green tensor
    TYPE(GreenStrain_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_GreenStrain2
END INTERFACE GreenStrain

!----------------------------------------------------------------------------
!                                       GreenStrain_Pointer@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Pointer to a new Green-Lagrange strain from F
!
! Allocates a new [[GreenStrain_]] and returns a pointer to it.
! The strain `E` comes from the deformation gradient `F`.
! The result is symmetric, and `isSym` is true.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(GreenStrain_), POINTER` - new object
!
! Formula:
!   $$E = \frac{1}{2}\left(F^{T} F - I\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/GreenStrain_test_1.F90)
!
! See also: [[GreenStrain]]

INTERFACE GreenStrain_Pointer
  MODULE PURE FUNCTION Rank2Tensor_GreenStrainPtr1(F) RESULT(ans)
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    CLASS(GreenStrain_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_GreenStrainPtr1
END INTERFACE GreenStrain_Pointer

!----------------------------------------------------------------------------
!                                       GreenStrain_Pointer@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Pointer to a new Green-Lagrange strain from C
!
! Allocates a new [[GreenStrain_]] and returns a pointer to it.
! The strain `E` comes from the right Cauchy-Green tensor `C`.
! The result is symmetric, and `isSym` is true.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(GreenStrain_), POINTER` - new object
!
! Formula:
!   $$E = \frac{1}{2}\left(C - I\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/GreenStrain_test_1.F90)
!
! See also: [[GreenStrain]]

INTERFACE GreenStrain_Pointer
  MODULE PURE FUNCTION Rank2Tensor_GreenStrainPtr2(C) RESULT(ans)
    CLASS(RightCauchyGreen_), INTENT(IN) :: C
    !! right Cauchy-Green tensor
    CLASS(GreenStrain_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_GreenStrainPtr2
END INTERFACE GreenStrain_Pointer

!----------------------------------------------------------------------------
!                                             AlmansiStrain@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Euler-Almansi strain from a deformation gradient
!
! Returns the Euler-Almansi strain `e` of the deformation gradient `F`.
! The result is symmetric, and `isSym` is true.
!
! @warning
! `F` must be invertible.
! @endwarning
!
! Returns:
!   ans : `AlmansiStrain_` - symmetric tensor
!
! Formula:
!   $$e = \frac{1}{2}\left(I - F^{-T} F^{-1}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/AlmansiStrain_test_1.F90)
!
! See also: [[GreenStrain]]

INTERFACE AlmansiStrain
  MODULE PURE FUNCTION Rank2Tensor_AlmansiStrain1(F) RESULT(ans)
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(AlmansiStrain_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_AlmansiStrain1
END INTERFACE AlmansiStrain

!----------------------------------------------------------------------------
!                                             AlmansiStrain@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Euler-Almansi strain from the left Cauchy-Green tensor
!
! Returns the Euler-Almansi strain `e` of the left Cauchy-Green
! tensor `B`.
! The result is symmetric, and `isSym` is true.
!
! @warning
! `B` must be invertible.
! @endwarning
!
! Returns:
!   ans : `AlmansiStrain_` - symmetric tensor
!
! Formula:
!   $$e = \frac{1}{2}\left(I - b^{-1}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/AlmansiStrain_test_1.F90)
!
! See also: [[LeftCauchyGreen]], [[AlmansiStrain_Pointer]]

INTERFACE AlmansiStrain
  MODULE PURE FUNCTION Rank2Tensor_AlmansiStrain2(B) RESULT(ans)
    CLASS(LeftCauchyGreen_), INTENT(IN) :: B
    !! left Cauchy-Green tensor
    TYPE(AlmansiStrain_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_AlmansiStrain2
END INTERFACE AlmansiStrain

!----------------------------------------------------------------------------
!                                     AlmansiStrain_Pointer@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Pointer to a new Euler-Almansi strain from F
!
! Allocates a new [[AlmansiStrain_]] and returns a pointer to it.
! The strain `e` comes from the deformation gradient `F`.
! The result is symmetric, and `isSym` is true.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(AlmansiStrain_), POINTER` - new object
!
! Formula:
!   $$e = \frac{1}{2}\left(I - F^{-T} F^{-1}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/AlmansiStrain_test_1.F90)
!
! See also: [[AlmansiStrain]]

INTERFACE AlmansiStrain_Pointer
  MODULE PURE FUNCTION Rank2Tensor_AlmansiStrainPtr1(F) RESULT(ans)
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    CLASS(AlmansiStrain_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_AlmansiStrainPtr1
END INTERFACE AlmansiStrain_Pointer

!----------------------------------------------------------------------------
!                                     AlmansiStrain_Pointer@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Pointer to a new Euler-Almansi strain from b
!
! Allocates a new [[AlmansiStrain_]] and returns a pointer to it.
! The strain `e` comes from the left Cauchy-Green tensor `B`.
! The result is symmetric, and `isSym` is true.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(AlmansiStrain_), POINTER` - new object
!
! Formula:
!   $$e = \frac{1}{2}\left(I - b^{-1}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/AlmansiStrain_test_1.F90)
!
! See also: [[AlmansiStrain]]

INTERFACE AlmansiStrain_Pointer
  MODULE PURE FUNCTION Rank2Tensor_AlmansiStrainPtr2(B) RESULT(ans)
    CLASS(LeftCauchyGreen_), INTENT(IN) :: B
    !! left Cauchy-Green tensor
    CLASS(AlmansiStrain_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_AlmansiStrainPtr2
END INTERFACE AlmansiStrain_Pointer

!----------------------------------------------------------------------------
!                                               SmallStrain@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Infinitesimal strain from a displacement gradient
!
! Returns the infinitesimal strain of the displacement gradient `gradU`.
! It is the symmetric part of `gradU`.
! The result is symmetric, and `isSym` is true.
!
! Returns:
!   ans : `SmallStrain_` - symmetric tensor
!
! Formula:
!   $$\varepsilon = \frac{1}{2}\left(\nabla u + \nabla u^{T}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/SmallStrain_test_1.F90)
!
! See also: [[SmallStrain_Pointer]], [[GreenStrain]]

INTERFACE SmallStrain
  MODULE PURE FUNCTION Rank2Tensor_SmallStrain(gradU) RESULT(ans)
    REAL(DFP), INTENT(IN) :: gradU(3, 3)
    !! displacement gradient $\partial u_i / \partial x_j$, SHAPE(3,3)
    TYPE(SmallStrain_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_SmallStrain
END INTERFACE SmallStrain

!----------------------------------------------------------------------------
!                                       SmallStrain_Pointer@StrainMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Pointer to a new infinitesimal strain
!
! Allocates a new [[SmallStrain_]] and returns a pointer to it.
! The value is the same as that of [[SmallStrain]].
! The result is symmetric, and `isSym` is true.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(SmallStrain_), POINTER` - new object
!
! Formula:
!   $$\varepsilon = \frac{1}{2}\left(\nabla u + \nabla u^{T}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/SmallStrain_test_1.F90)
!
! See also: [[SmallStrain]]

INTERFACE SmallStrain_Pointer
  MODULE PURE FUNCTION Rank2Tensor_SmallStrainPtr(gradU) RESULT(ans)
    REAL(DFP), INTENT(IN) :: gradU(3, 3)
    !! displacement gradient, SHAPE(3,3)
    CLASS(SmallStrain_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_SmallStrainPtr
END INTERFACE SmallStrain_Pointer

!----------------------------------------------------------------------------
!                                 VelocityGradient@VelocityGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a [[VelocityGradient_]]
!
! Returns the velocity gradient `L` with the components of `mat`.
! Row `i` and column `j` of `mat` hold the derivative of velocity
! component `i` with respect to coordinate `j`.
!
! Returns:
!   ans : `VelocityGradient_` - velocity gradient
!
! Formula:
!   $$L_{ij} = \frac{\partial v_i}{\partial x_j}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/VelocityGradient_test_1.F90)
!
! See also: [[VelocityGradient_Pointer]], [[StrainRate]],
! [[ContinuumSpin]]

INTERFACE VelocityGradient
  MODULE PURE FUNCTION Rank2Tensor_VelocityGradient(mat) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! components $\partial v_i/\partial x_j$, SHAPE(3,3)
    TYPE(VelocityGradient_) :: ans
    !! velocity gradient
  END FUNCTION Rank2Tensor_VelocityGradient
END INTERFACE VelocityGradient

!----------------------------------------------------------------------------
!                         VelocityGradient_Pointer@VelocityGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a pointer to a new [[VelocityGradient_]]
!
! Allocates a new [[VelocityGradient_]] and returns a pointer to it.
! The new object holds the components of the 3x3 matrix `mat`.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(VelocityGradient_), POINTER` - new object
!
! Formula:
!   $$L_{ij} = \frac{\partial v_i}{\partial x_j}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/VelocityGradient_test_1.F90)
!
! See also: [[VelocityGradient]]

INTERFACE VelocityGradient_Pointer
  MODULE PURE FUNCTION Rank2Tensor_VelocityGradientPtr(mat) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! components $\partial v_i/\partial x_j$, SHAPE(3,3)
    CLASS(VelocityGradient_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_VelocityGradientPtr
END INTERFACE VelocityGradient_Pointer

!----------------------------------------------------------------------------
!                                       StrainRate@VelocityGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Rate of deformation from a velocity gradient
!
! Returns the rate of deformation tensor `D` of the velocity gradient `L`.
! It is the symmetric part of `L`.
! The result is symmetric, and `isSym` is true.
!
! Returns:
!   ans : `StrainRate_` - symmetric tensor
!
! Formula:
!   $$D = \frac{1}{2}\left(L + L^{T}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/StrainRate_test_1.F90)
!
! See also: [[StrainRate_Pointer]], [[ContinuumSpin]],
! [[VelocityGradient]]

INTERFACE StrainRate
  MODULE PURE FUNCTION Rank2Tensor_StrainRate(L) RESULT(ans)
    CLASS(VelocityGradient_), INTENT(IN) :: L
    !! velocity gradient
    TYPE(StrainRate_) :: ans
    !! symmetric tensor
  END FUNCTION Rank2Tensor_StrainRate
END INTERFACE StrainRate

!----------------------------------------------------------------------------
!                               StrainRate_Pointer@VelocityGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Pointer to a new rate of deformation tensor
!
! Allocates a new [[StrainRate_]] and returns a pointer to it.
! The value is the same as that of [[StrainRate]].
! The result is symmetric, and `isSym` is true.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(StrainRate_), POINTER` - new object
!
! Formula:
!   $$D = \frac{1}{2}\left(L + L^{T}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/StrainRate_test_1.F90)
!
! See also: [[StrainRate]]

INTERFACE StrainRate_Pointer
  MODULE PURE FUNCTION Rank2Tensor_StrainRatePtr(L) RESULT(ans)
    CLASS(VelocityGradient_), INTENT(IN) :: L
    !! velocity gradient
    CLASS(StrainRate_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_StrainRatePtr
END INTERFACE StrainRate_Pointer

!----------------------------------------------------------------------------
!                                    ContinuumSpin@VelocityGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Spin tensor from a velocity gradient
!
! Returns the spin tensor `W` of the velocity gradient `L`.
! It is the skew-symmetric part of `L`.
! The result is not symmetric, and `isSym` is false.
!
! Returns:
!   ans : `ContinuumSpin_` - skew-symmetric tensor
!
! Formula:
!   $$W = \frac{1}{2}\left(L - L^{T}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/StrainRate_test_1.F90)
!
! See also: [[ContinuumSpin_Pointer]], [[StrainRate]],
! [[VelocityGradient]]

INTERFACE ContinuumSpin
  MODULE PURE FUNCTION Rank2Tensor_ContinuumSpin(L) RESULT(ans)
    CLASS(VelocityGradient_), INTENT(IN) :: L
    !! velocity gradient
    TYPE(ContinuumSpin_) :: ans
    !! skew-symmetric tensor
  END FUNCTION Rank2Tensor_ContinuumSpin
END INTERFACE ContinuumSpin

!----------------------------------------------------------------------------
!                            ContinuumSpin_Pointer@VelocityGradientMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Pointer to a new spin tensor
!
! Allocates a new [[ContinuumSpin_]] and returns a pointer to it.
! The spin is the skew-symmetric part of the velocity gradient `L`.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(ContinuumSpin_), POINTER` - new spin tensor
!
! Formula:
!   $$W = \frac{1}{2}\left(L - L^{T}\right)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/StrainRate_test_1.F90)
!
! See also: [[ContinuumSpin]]

INTERFACE ContinuumSpin_Pointer
  MODULE PURE FUNCTION Rank2Tensor_ContinuumSpinPtr(L) RESULT(ans)
    CLASS(VelocityGradient_), INTENT(IN) :: L
    !! velocity gradient
    CLASS(ContinuumSpin_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_ContinuumSpinPtr
END INTERFACE ContinuumSpin_Pointer

!----------------------------------------------------------------------------
!                                                    Stress@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a [[Stress_]] from a 3x3 matrix
!
! Builds a [[Stress_]] from the matrix `mat`.
! `isSym` of the result is true when `mat` is symmetric.
! The check allows a difference between `mat(i,j)` and `mat(j,i)` of
! up to `1.0E-12` times the largest absolute component of `mat`.
! The stress measure of the result is `stressType`.
!
! Returns:
!   ans : `Stress_` - stress with the components of `mat`
!
! Formula:
!   $$\sigma_{ij} = \mathrm{mat}_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Stress_test_1.F90)
!
! See also: [[Stress_Pointer]], [[Initiate]]

INTERFACE Stress
  MODULE PURE FUNCTION Rank2Tensor_Stress1(mat, stressType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! stress components, SHAPE(3,3)
    INTEGER(I4B), INTENT(IN) :: stressType
    !! one of the `StressMeasure*` constants
    TYPE(Stress_) :: ans
    !! stress with the components of `mat`
  END FUNCTION Rank2Tensor_Stress1
END INTERFACE Stress

!----------------------------------------------------------------------------
!                                                    Stress@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a [[Stress_]] from a [[Rank2Tensor_]]
!
! Builds a [[Stress_]] by copying the components of `T`.
! `isSym` of the result is true when the components are symmetric.
! The check allows a difference between `T%T(i,j)` and `T%T(j,i)` of
! up to `1.0E-12` times the largest absolute component.
! The stress measure of the result is `stressType`.
!
! Returns:
!   ans : `Stress_` - stress with the components of `T`
!
! Formula:
!   $$\sigma_{ij} = T_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Stress_test_1.F90)
!
! See also: [[Stress_Pointer]]

INTERFACE Stress
  MODULE PURE FUNCTION Rank2Tensor_Stress2(T, stressType) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: T
    !! stress components
    INTEGER(I4B), INTENT(IN) :: stressType
    !! one of the `StressMeasure*` constants
    TYPE(Stress_) :: ans
    !! stress with the components of `T`
  END FUNCTION Rank2Tensor_Stress2
END INTERFACE Stress

!----------------------------------------------------------------------------
!                                                    Stress@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a symmetric [[Stress_]] from a [[VoigtRank2Tensor_]]
!
! Builds a [[Stress_]] from the Voigt tensor `V`.
! The result is symmetric.
! The diagonal terms are the first three entries of `V%V`.
! Each shear term is the matching entry of `V%V` times `V%scale`.
! The stress measure of the result is `stressType`.
!
! Returns:
!   ans : `Stress_` - symmetric stress
!
! Formula:
!   $$\sigma_{ii} = V_i,\quad \sigma_{12} = \sigma_{21} = s V_4,\quad
!   \sigma_{23} = \sigma_{32} = s V_5,\quad
!   \sigma_{13} = \sigma_{31} = s V_6$$
!
! Here $s$ is `V%scale`.
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Stress_test_1.F90)
!
! See also: [[Stress_Pointer]]

INTERFACE Stress
  MODULE PURE FUNCTION Rank2Tensor_Stress3(V, stressType) RESULT(ans)
    CLASS(VoigtRank2Tensor_), INTENT(IN) :: V
    !! stress in Voigt notation
    INTEGER(I4B), INTENT(IN) :: stressType
    !! one of the `StressMeasure*` constants
    TYPE(Stress_) :: ans
    !! symmetric
  END FUNCTION Rank2Tensor_Stress3
END INTERFACE Stress

!----------------------------------------------------------------------------
!                                            Stress_Pointer@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a pointer to a new [[Stress_]] from a 3x3 matrix
!
! Allocates a new [[Stress_]] and returns a pointer to it.
! The new stress holds the components of `mat`.
! `isSym` is true when `mat` is symmetric.
! The check allows a difference between `mat(i,j)` and `mat(j,i)` of
! up to `1.0E-12` times the largest absolute component of `mat`.
! The stress measure is `stressType`.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(Stress_), POINTER` - new stress
!
! Formula:
!   $$\sigma_{ij} = \mathrm{mat}_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Stress_test_1.F90)
!
! See also: [[Stress]]

INTERFACE Stress_Pointer
  MODULE PURE FUNCTION Rank2Tensor_StressPtr1(mat, stressType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! stress components, SHAPE(3,3)
    INTEGER(I4B), INTENT(IN) :: stressType
    !! one of the `StressMeasure*` constants
    CLASS(Stress_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_StressPtr1
END INTERFACE Stress_Pointer

!----------------------------------------------------------------------------
!                                            Stress_Pointer@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a pointer to a new [[Stress_]] from a tensor
!
! Allocates a new [[Stress_]] and returns a pointer to it.
! The new stress holds the components of `T`.
! `isSym` is true when the components are symmetric.
! The check allows a difference between `T%T(i,j)` and `T%T(j,i)` of
! up to `1.0E-12` times the largest absolute component.
! The stress measure is `stressType`.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(Stress_), POINTER` - new stress
!
! Formula:
!   $$\sigma_{ij} = T_{ij}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Stress_test_1.F90)
!
! See also: [[Stress]]

INTERFACE Stress_Pointer
  MODULE PURE FUNCTION Rank2Tensor_StressPtr2(T, stressType) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: T
    !! stress components
    INTEGER(I4B), INTENT(IN) :: stressType
    !! one of the `StressMeasure*` constants
    CLASS(Stress_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_StressPtr2
END INTERFACE Stress_Pointer

!----------------------------------------------------------------------------
!                                            Stress_Pointer@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns a pointer to a new [[Stress_]] from a Voigt tensor
!
! Allocates a new [[Stress_]] and returns a pointer to it.
! The components come from the Voigt tensor `V`.
! The new stress is symmetric.
! The diagonal terms are the first three entries of `V%V`.
! Each shear term is the matching entry of `V%V` times `V%scale`.
! The stress measure is `stressType`.
!
! @warning
! The caller owns the pointer and must deallocate it.
! @endwarning
!
! Returns:
!   ans : `CLASS(Stress_), POINTER` - new stress
!
! Formula:
!   $$\sigma_{ii} = V_i,\quad \sigma_{12} = \sigma_{21} = s V_4,\quad
!   \sigma_{23} = \sigma_{32} = s V_5,\quad
!   \sigma_{13} = \sigma_{31} = s V_6$$
!
! Here $s$ is `V%scale`.
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/Stress_test_1.F90)
!
! See also: [[Stress]]

INTERFACE Stress_Pointer
  MODULE PURE FUNCTION Rank2Tensor_StressPtr3(V, stressType) RESULT(ans)
    CLASS(VoigtRank2Tensor_), INTENT(IN) :: V
    !! stress in Voigt notation
    INTEGER(I4B), INTENT(IN) :: stressType
    !! one of the `StressMeasure*` constants
    CLASS(Stress_), POINTER :: ans
    !! caller must deallocate
  END FUNCTION Rank2Tensor_StressPtr3
END INTERFACE Stress_Pointer

!----------------------------------------------------------------------------
!                                                  Initiate@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Initiate a [[Stress_]] from a 3x3 matrix
!
! Copies `mat` into `obj` and sets `stressType` as its stress measure.
! `obj%isSym` is true when `mat` is symmetric.
! The check allows a difference between `mat(i,j)` and `mat(j,i)` of
! up to `1.0E-12` times the largest absolute component of `mat`.
!
! Formula:
!   $$\sigma_{ij} = \mathrm{mat}_{ij}$$
!
! Examples
!
! - [test 5](|base|Rank2Tensor/examples/Initiate_test_1.F90)
!
! See also: [[Stress]], [[Stress_Pointer]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE Rank2Tensor_InitiateStress(obj, mat, stressType)
    CLASS(Stress_), INTENT(INOUT) :: obj
    !! stress to initiate
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! stress components, SHAPE(3,3)
    INTEGER(I4B), INTENT(IN) :: stressType
    !! one of the `StressMeasure*` constants
  END SUBROUTINE Rank2Tensor_InitiateStress
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                             GetStressType@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Returns the stress measure of a [[Stress_]]
!
! Returns the stress measure `obj%stressType`.
! It is one of the `StressMeasure*` constants.
!
! Returns:
!   ans : INTEGER(I4B) - stress measure of `obj`
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/GetStressType_test_1.F90)
!
! See also: [[SetStressType]]

INTERFACE GetStressType
  MODULE PURE FUNCTION Rank2Tensor_GetStressType(obj) RESULT(ans)
    CLASS(Stress_), INTENT(IN) :: obj
    !! stress
    INTEGER(I4B) :: ans
    !! one of the `StressMeasure*` constants
  END FUNCTION Rank2Tensor_GetStressType
END INTERFACE GetStressType

!----------------------------------------------------------------------------
!                                             SetStressType@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Sets the stress measure of a [[Stress_]]
!
! Changes only the label `obj%stressType`.
! The components are not converted.
!
! @note
! Use [[ConvertStress]] to change the measure and the components.
! @endnote
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/GetStressType_test_1.F90)
!
! See also: [[GetStressType]], [[ConvertStress]]

INTERFACE SetStressType
  MODULE PURE SUBROUTINE Rank2Tensor_SetStressType(obj, stressType)
    CLASS(Stress_), INTENT(INOUT) :: obj
    !! stress
    INTEGER(I4B), INTENT(IN) :: stressType
    !! one of the `StressMeasure*` constants
  END SUBROUTINE Rank2Tensor_SetStressType
END INTERFACE SetStressType

!----------------------------------------------------------------------------
!                                             ConvertStress@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Converts a stress to another stress measure
!
! Converts `obj` to the stress measure `stressType`.
! It takes the measure of `obj` from `obj%stressType`.
! The result has `stressType` as its measure.
!
! The conversion has two steps.
!
! 1. Convert `obj` to the Kirchhoff stress $\tau$.
! 2. Convert $\tau$ to the target measure.
!
! The table lists both steps.
! $J$ is the determinant of `F`.
!
! | measure   | to $\tau$             | from $\tau$            |
! | --------- | --------------------- | ---------------------- |
! | Cauchy    | $J\sigma$             | $\tau / J$             |
! | Kirchhoff | $\tau$                | $\tau$                 |
! | PK1       | $P F^{T}$             | $\tau F^{-T}$          |
! | PK2       | $F S F^{T}$           | $F^{-1}\tau F^{-T}$    |
! | Mandel    | $F^{-T} M F^{T}$      | $F^{T}\tau F^{-T}$     |
!
! The `isSym` flag of the result is false for PK1 and Mandel stress.
! For the other measures it is true when the result is symmetric.
!
! @note
! `F` must be invertible.
! @endnote
!
! @warning
! In debug mode an unknown stress measure stops the program.
! This holds for the measure of `obj` and for `stressType`.
! In release mode the measures are not checked, and the result is not
! defined.
! @endwarning
!
! Changes:
!   - 2026-11-13: the check of the stress measure runs only in debug
!     mode
!
! Returns:
!   ans : `Stress_` - stress in the target measure
!
! Formula:
!   $$\tau = J\sigma = P F^{T} = F S F^{T},\quad M = F^{T} P = C S$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/ConvertStress_test_1.F90)
!
! See also: [[CauchyStress]], [[KirchhoffStress]], [[PK1Stress]],
! [[PK2Stress]], [[MandelStress]]

INTERFACE ConvertStress
  MODULE FUNCTION Rank2Tensor_ConvertStress(obj, F, stressType) &
    RESULT(ans)
    CLASS(Stress_), INTENT(IN) :: obj
    !! stress in any measure
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    INTEGER(I4B), INTENT(IN) :: stressType
    !! target `StressMeasure*` constant
    TYPE(Stress_) :: ans
    !! stress in the target measure
  END FUNCTION Rank2Tensor_ConvertStress
END INTERFACE ConvertStress

!----------------------------------------------------------------------------
!                                              CauchyStress@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Cauchy stress from any stress measure
!
! Converts `obj` to the Cauchy stress.
! It takes the measure of `obj` from `obj%stressType`.
! The Cauchy stress is the true stress in the current configuration.
!
! @note
! `F` must be invertible.
! @endnote
!
! Returns:
!   ans : `Stress_` - Cauchy stress
!
! Formula:
!   $$\sigma = J^{-1}\tau$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/ConvertStress_test_1.F90)
!
! See also: [[ConvertStress]]

INTERFACE CauchyStress
  MODULE FUNCTION Rank2Tensor_CauchyStress(obj, F) RESULT(ans)
    CLASS(Stress_), INTENT(IN) :: obj
    !! stress in any measure
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(Stress_) :: ans
    !! cauchy stress
  END FUNCTION Rank2Tensor_CauchyStress
END INTERFACE CauchyStress

!----------------------------------------------------------------------------
!                                           KirchhoffStress@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Kirchhoff stress from any stress measure
!
! Converts `obj` to the Kirchhoff stress.
! It takes the measure of `obj` from `obj%stressType`.
! The Kirchhoff stress is the Cauchy stress scaled by $J$.
!
! @note
! `F` must be invertible.
! @endnote
!
! Returns:
!   ans : `Stress_` - Kirchhoff stress
!
! Formula:
!   $$\tau = J\sigma$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/ConvertStress_test_1.F90)
!
! See also: [[ConvertStress]]

INTERFACE KirchhoffStress
  MODULE FUNCTION Rank2Tensor_KirchhoffStress(obj, F) RESULT(ans)
    CLASS(Stress_), INTENT(IN) :: obj
    !! stress in any measure
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(Stress_) :: ans
    !! kirchhoff stress
  END FUNCTION Rank2Tensor_KirchhoffStress
END INTERFACE KirchhoffStress

!----------------------------------------------------------------------------
!                                                 PK1Stress@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: First Piola-Kirchhoff stress from any stress measure
!
! Converts `obj` to the first Piola-Kirchhoff stress.
! It takes the measure of `obj` from `obj%stressType`.
! This stress relates the current force to the reference area.
! It is not symmetric, so `ans%isSym` is false.
!
! @note
! `F` must be invertible.
! @endnote
!
! Returns:
!   ans : `Stress_` - first Piola-Kirchhoff stress
!
! Formula:
!   $$P = \tau F^{-T}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/ConvertStress_test_1.F90)
!
! See also: [[ConvertStress]], [[PK2Stress]]

INTERFACE PK1Stress
  MODULE FUNCTION Rank2Tensor_PK1Stress(obj, F) RESULT(ans)
    CLASS(Stress_), INTENT(IN) :: obj
    !! stress in any measure
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(Stress_) :: ans
    !! first Piola-Kirchhoff stress (not symmetric)
  END FUNCTION Rank2Tensor_PK1Stress
END INTERFACE PK1Stress

!----------------------------------------------------------------------------
!                                                 PK2Stress@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Second Piola-Kirchhoff stress from any stress measure
!
! Converts `obj` to the second Piola-Kirchhoff stress.
! It takes the measure of `obj` from `obj%stressType`.
! This stress lives in the reference configuration.
! It is symmetric when the Cauchy stress is symmetric.
!
! @note
! `F` must be invertible.
! @endnote
!
! Returns:
!   ans : `Stress_` - second Piola-Kirchhoff stress
!
! Formula:
!   $$S = F^{-1}\tau F^{-T}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/ConvertStress_test_1.F90)
!
! See also: [[ConvertStress]], [[PK1Stress]]

INTERFACE PK2Stress
  MODULE FUNCTION Rank2Tensor_PK2Stress(obj, F) RESULT(ans)
    CLASS(Stress_), INTENT(IN) :: obj
    !! stress in any measure
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(Stress_) :: ans
    !! second Piola-Kirchhoff stress
  END FUNCTION Rank2Tensor_PK2Stress
END INTERFACE PK2Stress

!----------------------------------------------------------------------------
!                                              MandelStress@StressMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Mandel stress from any stress measure
!
! Converts `obj` to the Mandel stress.
! It takes the measure of `obj` from `obj%stressType`.
! This is the "Eshelby-like" stress of the old `Stress_Class`.
! It is not symmetric in general, so `ans%isSym` is false.
!
! @note
! `F` must be invertible.
! @endnote
!
! Returns:
!   ans : `Stress_` - Mandel stress
!
! Formula:
!   $$M = F^{T}\tau F^{-T} = F^{T} P = C S$$
!
! Here $C$ is the right Cauchy-Green tensor $F^{T}F$.
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/ConvertStress_test_1.F90)
!
! See also: [[ConvertStress]]

INTERFACE MandelStress
  MODULE FUNCTION Rank2Tensor_MandelStress(obj, F) RESULT(ans)
    CLASS(Stress_), INTENT(IN) :: obj
    !! stress in any measure
    CLASS(DeformationGradient_), INTENT(IN) :: F
    !! deformation gradient
    TYPE(Stress_) :: ans
    !! mandel stress (not symmetric in general)
  END FUNCTION Rank2Tensor_MandelStress
END INTERFACE MandelStress

!----------------------------------------------------------------------------
!                                           MeanStress@StressInvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Mean (hydrostatic) stress
!
! Returns one third of the trace of the stress `obj`.
! This is the part of the stress that changes volume only.
!
! Returns:
!   ans : REAL(DFP) - mean stress
!
! Formula:
!   $$\sigma_m = \frac{1}{3}\mathrm{tr}(\sigma)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/MeanStress_test_1.F90)
!
! See also: [[EquivalentStress]], [[MeanStressDerivative]]

INTERFACE MeanStress
  MODULE PURE FUNCTION Rank2Tensor_MeanStress(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! stress
    REAL(DFP) :: ans
    !! mean stress, one third of the trace of `obj`
  END FUNCTION Rank2Tensor_MeanStress
END INTERFACE MeanStress

!----------------------------------------------------------------------------
!                                     EquivalentStress@StressInvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: von Mises equivalent stress
!
! Returns the von Mises equivalent stress of `obj`.
! It is a single number that measures the shear load.
! It uses the second invariant $J_2$ of the deviatoric stress.
! If $J_2$ is negative, the function uses zero instead.
!
! Returns:
!   ans : REAL(DFP) - equivalent stress, not negative
!
! Formula:
!   $$\bar{\sigma} = \sqrt{3 J_2}$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/MeanStress_test_1.F90)
!
! See also: [[MeanStress]], [[J2]]

INTERFACE EquivalentStress
  MODULE PURE FUNCTION Rank2Tensor_EquivalentStress(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! stress
    REAL(DFP) :: ans
    !! von Mises equivalent stress
  END FUNCTION Rank2Tensor_EquivalentStress
END INTERFACE EquivalentStress

!----------------------------------------------------------------------------
!                                     HaighWestergaard@StressInvarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Haigh-Westergaard coordinates of a stress
!
! Returns the Haigh-Westergaard coordinates of the stress `obj`.
! The coordinates are $\xi$ along the hydrostatic axis, $\rho$ as the
! distance from that axis, and $\theta$ as the Lode angle.
!
! `lodeType` selects the Lode angle convention.
! Use `SineLode` or `CosineLode`.
! The default is `CosineLode`.
! If the deviatoric stress is zero, $\theta$ is zero.
!
! Returns:
!   ans : REAL(DFP), SIZE(3) - $[\xi, \rho, \theta]$
!
! Formula:
!   $$\xi = \frac{I_1}{\sqrt{3}},\quad \rho = \sqrt{2 J_2},\quad
!   \theta = \mathrm{LodeAngle}(\sigma)$$
!
! Here $I_1$ is the trace of the stress.
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/HaighWestergaard_test_1.F90)
!
! See also: [[LodeAngle]], [[EquivalentStress]]

INTERFACE HaighWestergaard
  MODULE PURE FUNCTION Rank2Tensor_HaighWestergaard(obj, lodeType) &
    RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! stress
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: lodeType
    !! Lode angle convention, `SineLode` or `CosineLode`
    !! default is `CosineLode`
    REAL(DFP) :: ans(3)
    !! $[\xi, \rho, \theta]$, SIZE(3)
  END FUNCTION Rank2Tensor_HaighWestergaard
END INTERFACE HaighWestergaard

!----------------------------------------------------------------------------
!                             MeanStressDerivative@StressDerivativeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Derivative of the mean stress with respect to stress
!
! The result is one third of the identity tensor.
! It does not depend on the values of `obj`.
! The argument only keeps the call the same as for the other derivatives.
!
! For the Voigt form that is work conjugate to the engineering strain,
! use `VoigtRank2Tensor(ans%T, StrainTypeVoigt)`.
!
! Returns:
!   ans : `Rank2Tensor_` - symmetric, equal to $I/3$
!
! Formula:
!   $$\frac{\partial \sigma_m}{\partial \sigma} = \frac{1}{3} I$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/J2Derivative_test_1.F90)
!
! See also: [[MeanStress]], [[J2Derivative]]

INTERFACE MeanStressDerivative
  MODULE PURE FUNCTION Rank2Tensor_MeanStressDerivative(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! stress, its values are not used
    TYPE(Rank2Tensor_) :: ans
    !! derivative, symmetric, equal to one third of the identity
  END FUNCTION Rank2Tensor_MeanStressDerivative
END INTERFACE MeanStressDerivative

!----------------------------------------------------------------------------
!                                     J2Derivative@StressDerivativeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Derivative of J2 with respect to stress
!
! Returns the derivative of the second invariant $J_2$ of the deviatoric
! stress with respect to the stress `obj`.
! The result is the deviatoric part of `obj`.
! The formula assumes that `obj` is symmetric.
! The result takes its symmetry flag `isSym` from `obj`.
!
! For the Voigt form that is work conjugate to the engineering strain,
! use `VoigtRank2Tensor(ans%T, StrainTypeVoigt)`.
!
! Changes:
!   - 2026-12-11: `ans%isSym` is `obj%isSym`, no longer always true
!
! Returns:
!   ans : `Rank2Tensor_` - deviatoric, `ans%isSym` equals `obj%isSym`
!
! Formula:
!   $$\frac{\partial J_2}{\partial \sigma} = s = \mathrm{dev}(\sigma)$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/J2Derivative_test_1.F90)
! - [test 2](|base|Rank2Tensor/examples/J2Derivative_test_2.F90)
!
! See also: [[J2]], [[Deviatoric]], [[J3Derivative]]

INTERFACE J2Derivative
  MODULE PURE FUNCTION Rank2Tensor_J2Derivative(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! stress, assumed symmetric
    TYPE(Rank2Tensor_) :: ans
    !! derivative of J2, the deviatoric part of `obj`
  END FUNCTION Rank2Tensor_J2Derivative
END INTERFACE J2Derivative

!----------------------------------------------------------------------------
!                                     J3Derivative@StressDerivativeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Derivative of J3 with respect to stress (Hill tensor)
!
! Returns the derivative of the third invariant $J_3$ of the deviatoric
! stress with respect to the stress `obj`.
! This derivative is also called the Hill tensor.
! The formula assumes that `obj` is symmetric.
! The result takes its symmetry flag `isSym` from `obj`.
!
! The result has zero trace.
! Here $s$ is the deviatoric part of `obj`.
!
! For the Voigt form that is work conjugate to the engineering strain,
! use `VoigtRank2Tensor(ans%T, StrainTypeVoigt)`.
!
! Changes:
!   - 2026-12-11: `ans%isSym` is `obj%isSym`, no longer always true
!
! Returns:
!   ans : `Rank2Tensor_` - zero trace, `ans%isSym` equals `obj%isSym`
!
! Formula:
!   $$\frac{\partial J_3}{\partial \sigma} = s s - \frac{2}{3} J_2 I$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/J2Derivative_test_1.F90)
! - [test 2](|base|Rank2Tensor/examples/J2Derivative_test_2.F90)
!
! See also: [[J3]], [[Deviatoric]], [[J2Derivative]]

INTERFACE J3Derivative
  MODULE PURE FUNCTION Rank2Tensor_J3Derivative(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! stress, assumed symmetric
    TYPE(Rank2Tensor_) :: ans
    !! derivative of J3, with zero trace
  END FUNCTION Rank2Tensor_J3Derivative
END INTERFACE J3Derivative

!----------------------------------------------------------------------------
!                       EquivalentStressDerivative@StressDerivativeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Derivative of the equivalent stress with respect to stress
!
! Returns the derivative of the equivalent (von Mises) stress
! $\bar{\sigma}$ with respect to the stress `obj`.
! The formula assumes that `obj` is symmetric.
! The result takes its symmetry flag `isSym` from `obj`.
!
! If the equivalent stress is zero, the derivative is not defined.
! The function then returns the zero tensor, with `ans%isSym` true.
! Here $s$ is the deviatoric part of `obj`.
!
! For the Voigt form that is work conjugate to the engineering strain,
! use `VoigtRank2Tensor(ans%T, StrainTypeVoigt)`.
!
! Changes:
!   - 2026-12-11: `ans%isSym` is `obj%isSym`, no longer always true
!
! Returns:
!   ans : `Rank2Tensor_` - deviatoric, `ans%isSym` equals `obj%isSym`
!
! Formula:
!   $$\frac{\partial \bar{\sigma}}{\partial \sigma} =
!   \frac{3}{2\bar{\sigma}} s$$
!
! Examples
!
! - [test 1](|base|Rank2Tensor/examples/J2Derivative_test_1.F90)
! - [test 2](|base|Rank2Tensor/examples/J2Derivative_test_2.F90)
!
! See also: [[EquivalentStress]], [[J2Derivative]]

INTERFACE EquivalentStressDerivative
  MODULE PURE FUNCTION Rank2Tensor_EquivalentStressDeriv(obj) RESULT(ans)
    CLASS(Rank2Tensor_), INTENT(IN) :: obj
    !! stress, assumed symmetric
    TYPE(Rank2Tensor_) :: ans
    !! derivative; zero if the equivalent stress is zero
  END FUNCTION Rank2Tensor_EquivalentStressDeriv
END INTERFACE EquivalentStressDerivative

END MODULE Rank2Tensor_Method
