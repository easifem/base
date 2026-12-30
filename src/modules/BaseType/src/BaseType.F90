! This program is a part of EASIFEM library
! Copyright (C) 2020-2021 Vikas Sharma, Ph.D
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
! along with this program.  If not, see < https://www.gnu.org/licenses/>
!

!> author: Dr. Vikas Sharma
!
! [[BaseType]] module contains several userful user defined data types.

MODULE BaseType
USE GlobalData, ONLY: ChebyshevPolynomial
USE GlobalData, ONLY: HermitPolynomial
USE GlobalData, ONLY: HierarchicalPolynomial
USE GlobalData, ONLY: JacobiPolynomial
USE GlobalData, ONLY: LagrangePolynomial
USE GlobalData, ONLY: LegendrePolynomial
USE GlobalData, ONLY: LobattoPolynomial
USE GlobalData, ONLY: Monomial
USE GlobalData, ONLY: OrthogonalPolynomial
USE GlobalData, ONLY: SerendipityPolynomial
USE GlobalData, ONLY: UltrasphericalPolynomial
USE GlobalData, ONLY: UnscaledLobattoPolynomial
USE GlobalData, ONLY: DFP, DFPC, I4B, LGT
USE GlobalData, ONLY: DofToNodes, FMT_DOF, FMT_NODES, NodesToDOF
USE GlobalData, ONLY: AbsoluteConvergence
USE GlobalData, ONLY: ConvergenceInRes
USE GlobalData, ONLY: ConvergenceInResSol
USE GlobalData, ONLY: ConvergenceInSol
USE GlobalData, ONLY: NormInfinity
USE GlobalData, ONLY: NormL1
USE GlobalData, ONLY: NormL2
USE GlobalData, ONLY: OMP_THREADS_JOINED
USE GlobalData, ONLY: RelativeConvergence
USE GlobalData, ONLY: StressTypeVoigt
USE GlobalData, ONLY: BlythPozChebyshevQP
USE GlobalData, ONLY: BlythPozLegendreQP
USE GlobalData, ONLY: CenterQP
USE GlobalData, ONLY: ChenBabuskaQP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: EquidistanceQP
USE GlobalData, ONLY: FeketQP
USE GlobalData, ONLY: GaussChebyshevLobattoQP
USE GlobalData, ONLY: GaussChebyshevQP
USE GlobalData, ONLY: GaussChebyshevRadau
USE GlobalData, ONLY: GaussChebyshevRadauLeft
USE GlobalData, ONLY: GaussChebyshevRadauRight
USE GlobalData, ONLY: GaussJacobiLobattoQP
USE GlobalData, ONLY: GaussJacobiQP
USE GlobalData, ONLY: GaussJacobiRadau
USE GlobalData, ONLY: GaussJacobiRadauLeft
USE GlobalData, ONLY: GaussJacobiRadauRight
USE GlobalData, ONLY: GaussLegendreLobattoQP
USE GlobalData, ONLY: GaussLegendreQP
USE GlobalData, ONLY: GaussLegendreRadau
USE GlobalData, ONLY: GaussLegendreRadauLeft
USE GlobalData, ONLY: GaussLegendreRadauRight
USE GlobalData, ONLY: GaussLobattoQP
USE GlobalData, ONLY: GaussQP
USE GlobalData, ONLY: GaussRadauLeftQP
USE GlobalData, ONLY: GaussRadauQP
USE GlobalData, ONLY: GaussRadauRightQP
USE GlobalData, ONLY: GaussUltraSphericalLobattoQP
USE GlobalData, ONLY: GaussUltraSphericalQP
USE GlobalData, ONLY: GaussUltraSphericalRadau
USE GlobalData, ONLY: GaussUltraSphericalRadauLeft
USE GlobalData, ONLY: GaussUltraSphericalRadauRight
USE GlobalData, ONLY: HesthavenQP
USE GlobalData, ONLY: IsaacChebyshevQP
USE GlobalData, ONLY: IsaacLegendreQP
USE GlobalData, ONLY: LEFT_PRECONDITION
USE GlobalData, ONLY: LEFT_RIGHT_PRECONDITION
USE GlobalData, ONLY: NO_PRECONDITION
USE GlobalData, ONLY: PRECOND_ADDS
USE GlobalData, ONLY: PRECOND_HYBRID
USE GlobalData, ONLY: PRECOND_ILU
USE GlobalData, ONLY: PRECOND_ILU0
USE GlobalData, ONLY: PRECOND_ILUC
USE GlobalData, ONLY: PRECOND_ILUD
USE GlobalData, ONLY: PRECOND_ILUDP
USE GlobalData, ONLY: PRECOND_ILUK
USE GlobalData, ONLY: PRECOND_ILUT
USE GlobalData, ONLY: PRECOND_ILUTP
USE GlobalData, ONLY: PRECOND_IS
USE GlobalData, ONLY: PRECOND_JACOBI
USE GlobalData, ONLY: PRECOND_MILU0
USE GlobalData, ONLY: PRECOND_NONE
USE GlobalData, ONLY: PRECOND_SAAMG
USE GlobalData, ONLY: PRECOND_SAINV
USE GlobalData, ONLY: PRECOND_SSOR
USE GlobalData, ONLY: RIGHT_PRECONDITION
USE GlobalData, ONLY: LIS_BCG
USE GlobalData, ONLY: LIS_BCGSTAB
USE GlobalData, ONLY: LIS_BICG
USE GlobalData, ONLY: LIS_BICGSAFE
USE GlobalData, ONLY: LIS_BICGSTAB
USE GlobalData, ONLY: LIS_BICGSTABL
USE GlobalData, ONLY: LIS_BICR
USE GlobalData, ONLY: LIS_BICRSAFE
USE GlobalData, ONLY: LIS_BICRSTAB
USE GlobalData, ONLY: LIS_CG
USE GlobalData, ONLY: LIS_CGN
USE GlobalData, ONLY: LIS_CGNR
USE GlobalData, ONLY: LIS_CGS
USE GlobalData, ONLY: LIS_COCG
USE GlobalData, ONLY: LIS_COCR
USE GlobalData, ONLY: LIS_CR
USE GlobalData, ONLY: LIS_CRS
USE GlobalData, ONLY: LIS_DBCG
USE GlobalData, ONLY: LIS_DBICG
USE GlobalData, ONLY: LIS_DQGMRES
USE GlobalData, ONLY: LIS_FGMRES
USE GlobalData, ONLY: LIS_FOM
USE GlobalData, ONLY: LIS_GMR
USE GlobalData, ONLY: LIS_GMRES
USE GlobalData, ONLY: LIS_GPBICG
USE GlobalData, ONLY: LIS_GPBICR
USE GlobalData, ONLY: LIS_GS
USE GlobalData, ONLY: LIS_IDR1
USE GlobalData, ONLY: LIS_IDRS
USE GlobalData, ONLY: LIS_JACOBI
USE GlobalData, ONLY: LIS_MINRES
USE GlobalData, ONLY: LIS_OMN
USE GlobalData, ONLY: LIS_ORTHOMIN
USE GlobalData, ONLY: LIS_SOR
USE GlobalData, ONLY: LIS_SUPERLU
USE GlobalData, ONLY: LIS_TFQMR
USE GlobalData, ONLY: Constant
USE GlobalData, ONLY: Matrix
USE GlobalData, ONLY: Nodal
USE GlobalData, ONLY: Quadrature
USE GlobalData, ONLY: RandomSpace
USE GlobalData, ONLY: Scalar
USE GlobalData, ONLY: SolutionDependent
USE GlobalData, ONLY: Space
USE GlobalData, ONLY: Spacetime
USE GlobalData, ONLY: Time
USE GlobalData, ONLY: Vector
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: Hexahedron125
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron64
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Line10
USE GlobalData, ONLY: Line11
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Line4
USE GlobalData, ONLY: Line5
USE GlobalData, ONLY: Line6
USE GlobalData, ONLY: Line7
USE GlobalData, ONLY: Line8
USE GlobalData, ONLY: Line9
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Quadrangle100
USE GlobalData, ONLY: Quadrangle121
USE GlobalData, ONLY: Quadrangle16
USE GlobalData, ONLY: Quadrangle16a
USE GlobalData, ONLY: Quadrangle16b
USE GlobalData, ONLY: Quadrangle20
USE GlobalData, ONLY: Quadrangle24
USE GlobalData, ONLY: Quadrangle25
USE GlobalData, ONLY: Quadrangle28
USE GlobalData, ONLY: Quadrangle32
USE GlobalData, ONLY: Quadrangle36
USE GlobalData, ONLY: Quadrangle36a
USE GlobalData, ONLY: Quadrangle36b
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle40
USE GlobalData, ONLY: Quadrangle49
USE GlobalData, ONLY: Quadrangle64
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle81
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Tetrahedron20
USE GlobalData, ONLY: Tetrahedron35
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Tetrahedron56
USE GlobalData, ONLY: Triangle
USE GlobalData, ONLY: Triangle10
USE GlobalData, ONLY: Triangle12
USE GlobalData, ONLY: Triangle15
USE GlobalData, ONLY: Triangle15a
USE GlobalData, ONLY: Triangle15b
USE GlobalData, ONLY: Triangle18
USE GlobalData, ONLY: Triangle21
USE GlobalData, ONLY: Triangle21a
USE GlobalData, ONLY: Triangle21b
USE GlobalData, ONLY: Triangle24
USE GlobalData, ONLY: Triangle27
USE GlobalData, ONLY: Triangle28
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle30
USE GlobalData, ONLY: Triangle36
USE GlobalData, ONLY: Triangle45
USE GlobalData, ONLY: Triangle55
USE GlobalData, ONLY: Triangle6
USE GlobalData, ONLY: Triangle66
USE GlobalData, ONLY: Triangle9
USE GlobalData, ONLY: CHAR_LF, CHAR_SLASH
USE GlobalData, ONLY: StressMeasureCauchy
USE GlobalData, ONLY: StrainMeasureSmall
USE GlobalData, ONLY: StressRateNone
USE String_Class, ONLY: String
#ifdef USE_SuperLU
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_DOUBLE
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_DOUBLE_COMPLEX
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE SuperLUInterface, ONLY: GlobalLU_t
USE SuperLUInterface, ONLY: mem_usage_t
USE SuperLUInterface, ONLY: superlu_options_t
USE SuperLUInterface, ONLY: SuperLUStat_t
USE SuperLUInterface, ONLY: SuperMatrix
#endif
IMPLICIT NONE
PRIVATE

PUBLIC :: TypeMathOpt
PUBLIC :: BoundingBox_
PUBLIC :: TypeBoundingBox
PUBLIC :: BoundingBoxPointer_
PUBLIC :: RealMatrix_
PUBLIC :: TypeRealMatrix
PUBLIC :: RealMatrixPointer_
PUBLIC :: IntVector_
PUBLIC :: TypeIntVector
PUBLIC :: IntVectorPointer_
PUBLIC :: RealVector_
PUBLIC :: TypeRealVector
PUBLIC :: RealVectorPointer_
PUBLIC :: Vector3D_
PUBLIC :: TypeVector3D
PUBLIC :: Vector3DPointer_
PUBLIC :: IndexValue_
PUBLIC :: TypeIndexValue
PUBLIC :: IndexValuePointer_
PUBLIC :: DOF_
PUBLIC :: TypeDOF
PUBLIC :: TypeDOFOpt
PUBLIC :: DOFPointer_
PUBLIC :: SparseMatrixReOrdering_
PUBLIC :: TypeSparseMatrixReOrdering
PUBLIC :: CSRSparsity_
PUBLIC :: TypeCSRSparsity
PUBLIC :: CSRSparsityPointer_
PUBLIC :: CSRMatrix_
PUBLIC :: TypeCSRMatrix
PUBLIC :: CSRMatrixPointer_
PUBLIC :: CSRPrecondition_
PUBLIC :: VoigtRank2Tensor_
PUBLIC :: TypeVoigtRank2Tensor
PUBLIC :: VoigtRank2TensorPointer_
PUBLIC :: Rank2Tensor_
PUBLIC :: TypeRank2Tensor
PUBLIC :: Rank2TensorPointer_
PUBLIC :: DeformationGradient_
PUBLIC :: DeformationGradientPointer_
PUBLIC :: TypeDeformationGradient
PUBLIC :: LeftCauchyGreen_
PUBLIC :: TypeLeftCauchyGreen
PUBLIC :: LeftCauchyGreenPointer_
PUBLIC :: RightCauchyGreen_
PUBLIC :: TypeRightCauchyGreen
PUBLIC :: RightCauchyGreenPointer_
PUBLIC :: Strain_
PUBLIC :: TypeStrain
PUBLIC :: StrainPointer_
PUBLIC :: AlmansiStrain_
PUBLIC :: TypeAlmansiStrain
PUBLIC :: AlmansiStrainPointer_
PUBLIC :: GreenStrain_
PUBLIC :: TypeGreenStrain
PUBLIC :: GreenStrainPointer_
PUBLIC :: SmallStrain_
PUBLIC :: TypeSmallStrain
PUBLIC :: SmallStrainPointer_
PUBLIC :: VelocityGradient_
PUBLIC :: TypeVelocityGradient
PUBLIC :: VelocityGradientPointer_
PUBLIC :: StrainRate_
PUBLIC :: TypeStrainRate
PUBLIC :: StrainRatePointer_
PUBLIC :: ContinuumSpin_
PUBLIC :: TypeContinuumSpin
PUBLIC :: ContinuumSpinPointer_
PUBLIC :: Stress_
PUBLIC :: TypeStress
PUBLIC :: StressPointer_
PUBLIC :: MaterialJacobian_
PUBLIC :: TypeMaterialJacobian
PUBLIC :: MaterialJacobianPointer_
PUBLIC :: ReferenceTopology_
PUBLIC :: ReferenceTopologyPointer_
PUBLIC :: ReferenceElement_
PUBLIC :: ReferenceElementPointer_
PUBLIC :: highorder_refelem
PUBLIC :: TypeRefelemOpt
PUBLIC :: TypeMeshOpt
PUBLIC :: ReferencePoint_
PUBLIC :: TypeReferencePoint
PUBLIC :: ReferenceLine_
PUBLIC :: TypeReferenceLine
PUBLIC :: ReferenceTriangle_
PUBLIC :: TypeReferenceTriangle
PUBLIC :: ReferenceQuadrangle_
PUBLIC :: TypeReferenceQuadrangle
PUBLIC :: ReferenceTetrahedron_
PUBLIC :: TypeReferenceTetrahedron
PUBLIC :: ReferenceHexahedron_
PUBLIC :: TypeReferenceHexahedron
PUBLIC :: ReferencePrism_
PUBLIC :: TypeReferencePrism
PUBLIC :: ReferencePyramid_
PUBLIC :: TypeReferencePyramid
PUBLIC :: KeyValue_
PUBLIC :: TypeKeyValue
PUBLIC :: FEVariable_
PUBLIC :: TypeFEVariable
PUBLIC :: FEVariableConstant_
PUBLIC :: TypeFEVariableConstant
PUBLIC :: TypeVariableConstant
PUBLIC :: FEVariableSpace_
PUBLIC :: TypeFEVariableSpace
PUBLIC :: TypeVariableSpace
PUBLIC :: FEVariableSpaceTime_
PUBLIC :: TypeFEVariableSpaceTime
PUBLIC :: TypeVariableSpaceTime
PUBLIC :: FEVariableTime_
PUBLIC :: TypeFEVariableTime
PUBLIC :: TypeVariableTime
PUBLIC :: FEVariableScalar_
PUBLIC :: TypeFEVariableScalar
PUBLIC :: TypeVariableScalar
PUBLIC :: FEVariableVector_
PUBLIC :: TypeFEVariableVector
PUBLIC :: TypeVariableVector
PUBLIC :: FEVariableMatrix_
PUBLIC :: TypeFEVariableMatrix
PUBLIC :: TypeVariableMatrix
PUBLIC :: QuadraturePoint_
PUBLIC :: TypeQuadraturePoint
PUBLIC :: QuadraturePointPointer_
PUBLIC :: BaseInterpolation_
PUBLIC :: LagrangeInterpolation_
PUBLIC :: TypeLagrangeInterpolation
PUBLIC :: HermitInterpolation_
PUBLIC :: TypeHermitInterpolation
PUBLIC :: SerendipityInterpolation_
PUBLIC :: TypeSerendipityInterpolation
PUBLIC :: HierarchyInterpolation_
PUBLIC :: TypeHierarchyInterpolation
PUBLIC :: OrthogonalInterpolation_
PUBLIC :: TypeOrthogonalInterpolation
PUBLIC :: BaseContinuity_
PUBLIC :: TypeBaseContinuity
PUBLIC :: H1_
PUBLIC :: TypeH1
PUBLIC :: HDIV_
PUBLIC :: TypeHDIV
PUBLIC :: HCURL_
PUBLIC :: TypeHCURL
PUBLIC :: DG_
PUBLIC :: TypeDG
PUBLIC :: DEL_NONE, DEL_X, DEL_Y, DEL_Z, DEL_X_ALL, DEL_t
PUBLIC :: DerivativeTerm_, TypeDerivativeTerm
PUBLIC :: ElementData_
PUBLIC :: TypeElementData
PUBLIC :: ElementDataPointer_
PUBLIC :: ElemShapeData_
PUBLIC :: TypeElemShapeData
PUBLIC :: ElemShapeDataPointer_
PUBLIC :: STElemShapeData_
PUBLIC :: TypeSTElemShapeData
PUBLIC :: CellFEWorkData_
PUBLIC :: FaceFEWorkData_
PUBLIC :: JumpFEWorkData_
PUBLIC :: QualityMeasure
PUBLIC :: OMP
PUBLIC :: TypeOpenMP
PUBLIC :: MultiIndices_
PUBLIC :: iface_SpaceTimeFunction
PUBLIC :: iface_SpaceFunction
PUBLIC :: iface_TimeFunction
PUBLIC :: iface_1DFunction
PUBLIC :: iface_2DFunction
PUBLIC :: iface_3DFunction
PUBLIC :: iface_ScalarFunction
PUBLIC :: iface_VectorFunction
PUBLIC :: iface_MatrixFunction
PUBLIC :: InterfaceScalarSubroutine
PUBLIC :: InterfaceVectorSubroutine
PUBLIC :: InterfaceMatrixSubroutine
PUBLIC :: Range_
PUBLIC :: Interval1D_
PUBLIC :: TypePrecondOpt
PUBLIC :: TypeConvergenceOpt
PUBLIC :: TypeSolverNameOpt
PUBLIC :: TypeElemNameOpt
PUBLIC :: TypePointNameOpt
PUBLIC :: TypeLineNameOpt
PUBLIC :: TypeTriangleNameOpt
PUBLIC :: TypeQuadrangleNameOpt
PUBLIC :: TypeTetrahedronNameOpt
PUBLIC :: TypeHexahedronNameOpt
PUBLIC :: TypePrismNameOpt
PUBLIC :: TypePyramidNameOpt
PUBLIC :: TypePolynomialOpt
PUBLIC :: TypeQuadratureOpt
PUBLIC :: TypeInterpolationOpt
PUBLIC :: InteriorPenaltyOpt_
PUBLIC :: TypeInteriorPenaltyOpt
PUBLIC :: TypeFEVariableOpt
PUBLIC :: TypeUserFunctionOpt
PUBLIC :: TypeFileOpt
PUBLIC :: TypeFFTOpt
PUBLIC :: FFTPlan_

INTEGER(I4B), PARAMETER, PUBLIC :: MAX_RANK_FEVARIABLE = 6

!----------------------------------------------------------------------------
!                                                                    MathOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-05
! summary: Named mathematical constants
!
! `MathOpt_` collects common constants under readable names. Use them
! through the named constant `TypeMathOpt`. A short local name keeps
! the code readable:
!
! ```fortran
! USE BaseType, ONLY: math => TypeMathOpt
! q = math%sqrt_three_by_two * normS
! ```
!
! Real constants have no suffix. Integer constants end in `_i`.
! Fractions use `_by_`, so `sqrt_two_by_three` is $\sqrt{2/3}$.
!
! Changes:
!   - 2026-11-27: Add real and integer constants up to ten, thirds and
!     square roots. Compute `pi` and `e` with intrinsics for full
!     precision.
!
! Examples
!
! - [test 1](|base|BaseType/examples/TypeMathOpt_test_1.F90)

TYPE :: MathOpt_
  REAL(DFP) :: zero = 0.0_DFP
  !! Real 0
  REAL(DFP) :: half = 0.5_DFP
  !! Real 1/2
  REAL(DFP) :: minus_half = -0.5_DFP
  !! Real -1/2
  REAL(DFP) :: one = 1.0_DFP
  !! Real 1
  REAL(DFP) :: minus_one = -1.0_DFP
  !! Real -1
  REAL(DFP) :: two = 2.0_DFP
  !! Real 2
  REAL(DFP) :: minus_two = -2.0_DFP
  !! Real -2
  REAL(DFP) :: three = 3.0_DFP
  !! Real 3
  REAL(DFP) :: minus_three = -3.0_DFP
  !! Real -3
  REAL(DFP) :: four = 4.0_DFP
  !! Real 4
  REAL(DFP) :: minus_four = -4.0_DFP
  !! Real -4
  REAL(DFP) :: five = 5.0_DFP
  !! Real 5
  REAL(DFP) :: minus_five = -5.0_DFP
  !! Real -5
  REAL(DFP) :: six = 6.0_DFP
  !! Real 6
  REAL(DFP) :: minus_six = -6.0_DFP
  !! Real -6
  REAL(DFP) :: seven = 7.0_DFP
  !! Real 7
  REAL(DFP) :: minus_seven = -7.0_DFP
  !! Real -7
  REAL(DFP) :: eight = 8.0_DFP
  !! Real 8
  REAL(DFP) :: minus_eight = -8.0_DFP
  !! Real -8
  REAL(DFP) :: nine = 9.0_DFP
  !! Real 9
  REAL(DFP) :: minus_nine = -9.0_DFP
  !! Real -9
  REAL(DFP) :: ten = 10.0_DFP
  !! Real 10
  REAL(DFP) :: minus_ten = -10.0_DFP
  !! Real -10
  REAL(DFP) :: one_by_three = 1.0_DFP / 3.0_DFP
  !! Real 1/3, used in the volumetric part `tr(A) / 3`
  REAL(DFP) :: one_by_four = 1.0_DFP / 4.0_DFP
  !! Real 1/4
  REAL(DFP) :: two_by_three = 2.0_DFP / 3.0_DFP
  !! Real 2/3
  REAL(DFP) :: sqrt_two = SQRT(2.0_DFP)
  !! $\sqrt{2}$
  REAL(DFP) :: sqrt_three = SQRT(3.0_DFP)
  !! $\sqrt{3}$
  REAL(DFP) :: sqrt_two_by_three = SQRT(2.0_DFP / 3.0_DFP)
  !! $\sqrt{2/3}$, used in the J2 radial return
  REAL(DFP) :: sqrt_three_by_two = SQRT(3.0_DFP / 2.0_DFP)
  !! $\sqrt{3/2}$, von Mises stress $q = \sqrt{3/2}\,\|s\|$
  REAL(DFP) :: one_by_sqrt_two = 1.0_DFP / SQRT(2.0_DFP)
  !! $1/\sqrt{2}$, used in the Mandel notation
  REAL(DFP) :: one_by_sqrt_three = 1.0_DFP / SQRT(3.0_DFP)
  !! $1/\sqrt{3}$, used in Drucker-Prager models
  REAL(DFP) :: pi = ACOS(-1.0_DFP)
  !! The number $\pi$
  REAL(DFP) :: two_pi = 2.0_DFP * ACOS(-1.0_DFP)
  !! $2\pi$
  REAL(DFP) :: pi_by_two = 0.5_DFP * ACOS(-1.0_DFP)
  !! $\pi/2$
  REAL(DFP) :: pi_by_four = 0.25_DFP * ACOS(-1.0_DFP)
  !! $\pi/4$
  REAL(DFP) :: e = EXP(1.0_DFP)
  !! Euler's number $e$
  REAL(DFP), DIMENSION(3, 3) :: eye3 = RESHAPE([ &
                                               1.0_DFP, 0.0_DFP, 0.0_DFP, &
                                               0.0_DFP, 1.0_DFP, 0.0_DFP, &
                                               0.0_DFP, 0.0_DFP, 1.0_DFP], &
                                               [3, 3])
  !! The 3 by 3 identity matrix
  REAL(DFP), DIMENSION(2, 2) :: eye2 = RESHAPE([ &
                                               1.0_DFP, 0.0_DFP, &
                                               0.0_DFP, 1.0_DFP], &
                                               [2, 2])
  !! The 2 by 2 identity matrix
  COMPLEX(DFPC) :: i = (0.0_DFP, 1.0_DFP)
  !! The imaginary unit
  COMPLEX(DFPC) :: j = (0.0_DFP, 1.0_DFP)
  !! The imaginary unit, same value as `i`
  LOGICAL(LGT) :: yes = .TRUE.
  !! Logical true
  LOGICAL(LGT) :: no = .FALSE.
  !! Logical false
  INTEGER(I4B) :: zero_i = 0_I4B
  !! Integer 0
  INTEGER(I4B) :: one_i = 1_I4B
  !! Integer 1
  INTEGER(I4B) :: minus_one_i = -1_I4B
  !! Integer -1
  INTEGER(I4B) :: two_i = 2_I4B
  !! Integer 2
  INTEGER(I4B) :: minus_two_i = -2_I4B
  !! Integer -2
  INTEGER(I4B) :: three_i = 3_I4B
  !! Integer 3
  INTEGER(I4B) :: minus_three_i = -3_I4B
  !! Integer -3
  INTEGER(I4B) :: four_i = 4_I4B
  !! Integer 4
  INTEGER(I4B) :: minus_four_i = -4_I4B
  !! Integer -4
  INTEGER(I4B) :: five_i = 5_I4B
  !! Integer 5
  INTEGER(I4B) :: minus_five_i = -5_I4B
  !! Integer -5
  INTEGER(I4B) :: six_i = 6_I4B
  !! Integer 6
  INTEGER(I4B) :: minus_six_i = -6_I4B
  !! Integer -6
  INTEGER(I4B) :: seven_i = 7_I4B
  !! Integer 7
  INTEGER(I4B) :: minus_seven_i = -7_I4B
  !! Integer -7
  INTEGER(I4B) :: eight_i = 8_I4B
  !! Integer 8
  INTEGER(I4B) :: minus_eight_i = -8_I4B
  !! Integer -8
  INTEGER(I4B) :: nine_i = 9_I4B
  !! Integer 9
  INTEGER(I4B) :: minus_nine_i = -9_I4B
  !! Integer -9
  INTEGER(I4B) :: ten_i = 10_I4B
  !! Integer 10
  INTEGER(I4B) :: minus_ten_i = -10_I4B
  !! Integer -10
END TYPE MathOpt_

TYPE(MathOpt_), PARAMETER :: TypeMathOpt = MathOpt_()

!----------------------------------------------------------------------------
!                                                               BoundingBox_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: A data type to represent a bounding box
!
! A bounding box is the smallest axis-aligned box around a set of points.
! The type stores the minimum and maximum coordinate in each direction.
! It also stores the length of the box in each direction.
!
!{!pages/BoundingBox_.md!}

TYPE :: BoundingBox_
  INTEGER(I4B) :: nsd = 0
  !! Number of spatial dimensions.
  !! It is 1, 2 or 3 for a 1D, 2D or 3D box.
  REAL(DFP) :: box(2, 3) = 0.0
  !! Coordinates of the box, `box(1:2, 1:3)`.
  !!- `box(1, 1)` is `x_min`
  !!- `box(2, 1)` is `x_max`
  !!- `box(1, 2)` is `y_min`
  !!- `box(2, 2)` is `y_max`
  !!- `box(1, 3)` is `z_min`
  !!- `box(2, 3)` is `z_max`
  REAL(DFP) :: l(3) = 0.0_DFP
  !! Length of the box in each direction.
  !!- `l(1)` is the length in x
  !!- `l(2)` is the length in y
  !!- `l(3)` is the length in z
END TYPE BoundingBox_

TYPE(BoundingBox_), PARAMETER :: TypeBoundingBox = BoundingBox_()
!! A Type Instance of Boundingbox

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Pointer wrapper for the [[BoundingBox_]] data type.
!
! Use it to build an array of pointers.

TYPE :: BoundingBoxPointer_
  CLASS(BoundingBox_), POINTER :: ptr => NULL()
  !! Pointer component, null by default
END TYPE BoundingBoxPointer_

!----------------------------------------------------------------------------
!                                                                    Matrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: A data type for a rank 2 array of real numbers
!
! Holds a dense real matrix in the allocatable array `val`.
! `TypeRealMatrix` is a constant instance with default values.
!
!{!pages/docs-api/RealMatrix/RealMatrix_.md!}

TYPE :: RealMatrix_
  INTEGER(I4B) :: tDimension = 0_I4B
  !! Dimension of the matrix, default 0
  CHARACTER(5) :: matrixProp = 'UNSYM'
  !! Matrix property, default `'UNSYM'`
  REAL(DFP), ALLOCATABLE :: val(:, :)
  !! Matrix data
END TYPE RealMatrix_

TYPE(RealMatrix_), PARAMETER :: TypeRealMatrix = RealMatrix_(val=NULL())

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Contains the pointer to the [[RealMatrix_]] data type.
!
! Use it to build an array of pointers to `RealMatrix_`.

TYPE :: RealMatrixPointer_
  CLASS(RealMatrix_), POINTER :: ptr => NULL()
  !! Pointer to a `RealMatrix_`, null by default
END TYPE RealMatrixPointer_

!----------------------------------------------------------------------------
!                                                             IntVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: A data type to contain a vector of integer numbers
!
! Holds a vector of integers in the allocatable array `val`.
! The array can be larger than the data it holds.
! The component `tsize` gives the number of values in use.
! The component `capacity` gives the current capacity of the vector.
! The data lives in `val(1:tsize)`.
!
! `TypeIntVector` is a constant instance with default values.

TYPE :: IntVector_
  INTEGER(I4B) :: tDimension = 1_I4B
  !! Dimension of integer vector, it is 1
  INTEGER(I4B) :: tsize = 0_I4B
  !! Number of values written in `val`, default 0
  INTEGER(I4B) :: capacity = 0_I4B
  !! Current capacity of the integer vector, default 0
  INTEGER(I4B), ALLOCATABLE :: val(:)
  !! Integer data, the active part is `val(1:tsize)`
END TYPE IntVector_

TYPE(IntVector_), PARAMETER :: TypeIntVector = IntVector_(val=NULL())

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Contains the pointer to the [[IntVector_]] data type.
!
! Use it to build an array of pointers to `IntVector_`.

TYPE :: IntVectorPointer_
  CLASS(IntVector_), POINTER :: ptr => NULL()
  !! Pointer to an `IntVector_`, null by default
END TYPE IntVectorPointer_

!----------------------------------------------------------------------------
!                                                                RealVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: A data type to contain a vector of real numbers
!
! Holds a vector of reals in the allocatable array `val`.
! `TypeRealVector` is a constant instance with default values.

TYPE :: RealVector_
  INTEGER(I4B) :: tDimension = 1_I4B
  !! Dimension of the vector data, it is 1
  REAL(DFP), ALLOCATABLE :: val(:)
  !! Real data
END TYPE RealVector_

TYPE(RealVector_), PARAMETER :: TypeRealVector = RealVector_(Val=NULL())

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Contains the pointer to the [[RealVector_]] data type.
!
! Use it to build an array of pointers to `RealVector_`.

TYPE :: RealVectorPointer_
  CLASS(RealVector_), POINTER :: ptr => NULL()
  !! Pointer to a `RealVector_`, null by default
END TYPE RealVectorPointer_

!----------------------------------------------------------------------------
!                                                                 Vector3D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Data type for 3D vectors
!
! Holds the three components of a vector in the fixed-size array `Val`.
! `TypeVector3D` is a constant instance with default values.

TYPE :: Vector3D_
  INTEGER(I4B) :: tDimension = 1_I4B
  !! Dimension of the vector data, it is 1
  REAL(DFP) :: Val(3) = 0.0_DFP
  !! Components of the vector, default 0
END TYPE Vector3D_

TYPE(Vector3D_), PARAMETER :: TypeVector3D = Vector3D_()

!----------------------------------------------------------------------------
!                                                            Vector3DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Contains the pointer to the [[Vector3D_]] data type.
!
! Use it to build an array of pointers to `Vector3D_`.

TYPE :: Vector3DPointer_
  CLASS(Vector3D_), POINTER :: ptr => NULL()
  !! Pointer to a `Vector3D_`, null by default
END TYPE Vector3DPointer_

!----------------------------------------------------------------------------
!                                                                IndexValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-14
! summary: A pair of an index and a real value
!
! Links an index to a real value.
! It is useful for defining nodal boundary conditions.
! `TypeIndexValue` is a constant instance with default values.

TYPE :: IndexValue_
  INTEGER(I4B) :: indx = 0
  !! Index, default 0
  REAL(DFP) :: val = 0.0_DFP
  !! Value, default 0
END TYPE IndexValue_

TYPE(IndexValue_), PARAMETER :: TypeIndexValue = IndexValue_()

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-14
! summary: Contains the pointer to the [[IndexValue_]] data type.
!
! Use it to build an array of pointers to `IndexValue_`.

TYPE :: IndexValuePointer_
  CLASS(IndexValue_), POINTER :: ptr => NULL()
  !! Pointer to an `IndexValue_`, null by default
END TYPE IndexValuePointer_

!----------------------------------------------------------------------------
!                                                                     DOFOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Options for degrees of freedom
!
! Holds limits and constants used with [[DOF_]].
! `TypeDOFOpt` is a constant instance with default values.
! The preprocessor macros `MAX_PHYSICAL_VARS`, `MAX_SPACE_COMPO` and
! `MAX_TIME_COMPO` change the default limits at compile time.

TYPE :: DOFOpt_
#ifdef MAX_PHYSICAL_VARS
  INTEGER(I4B) :: maxPhysicalVars = MAX_PHYSICAL_VARS
#else
  INTEGER(I4B) :: maxPhysicalVars = 16_I4B
#endif
  !! Maximum number of physical variables, default 16

#ifdef MAX_SPACE_COMPO
  INTEGER(I4B) :: maxSpaceCompo = MAX_SPACE_COMPO
#else
  INTEGER(I4B) :: maxSpaceCompo = 3
#endif
  !! Maximum number of space components, default 3

#ifdef MAX_TIME_COMPO
  INTEGER(I4B) :: maxTimeCompo = MAX_TIME_COMPO
#else
  INTEGER(I4B) :: maxTimeCompo = 20
#endif
  !! Maximum number of time components, default 20

  INTEGER(I4B) :: storageFormatDOF = FMT_DOF
  !! Constant for the degree of freedom storage format, `FMT_DOF`
  INTEGER(I4B) :: storageFormatNodes = FMT_NODES
  !! Constant for the nodes storage format, `FMT_NODES`
  INTEGER(I4B) :: conversionNodesToDOF = nodesToDOF
  !! Constant for the conversion from nodes to degrees of freedom
  INTEGER(I4B) :: conversionDofToNodes = dofToNodes
  !! Constant for the conversion from degrees of freedom to nodes
END TYPE DOFOpt_

TYPE(DOFOpt_), PARAMETER :: TypeDOFOpt = DOFOpt_()

!----------------------------------------------------------------------------
!                                                                     DOF_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Degree of freedom object type
!
! Describes the numbering and storage of the degrees of freedom of one
! or more physical variables.
! The table `map` holds one row for each physical variable.
! It has one more row at the end, which holds the totals.
! `TypeDOF` is a constant instance with default values.

TYPE :: DOF_
  INTEGER(I4B) :: storageFMT = FMT_NODES
  !! Storage format, default `FMT_NODES`.
  !! The other value is `FMT_DOF`.
  INTEGER(I4B) :: mapRow = 0
  !! Number of rows of `map`, default 0.
  !! It is the number of physical variables plus one.
  !! `Initiate` sets it and `Deallocate` resets it to 0.
  INTEGER(I4B) :: valMapSize = 0
  !! Size of `valMap`, default 0.
  !! It is the total number of degrees of freedom plus one.
  !! `Initiate` sets it and `Deallocate` resets it to 0.
  INTEGER(I4B), ALLOCATABLE :: map(:, :)
  !! Information about the degrees of freedom, with 6 columns.
  !!- Column 1 is the ASCII code of the name of the physical variable.
  !!- Column 2 is the space component of the physical variable.
  !!- Column 3 is the time component of the physical variable.
  !!- Column 4 is the total number of degrees of freedom of the variable.
  !!- Column 5 is the index where the degrees of freedom of the variable
  !!  start. For example, `map(2, 5)` is the start for the second
  !!  variable.
  !!- Column 6 is the number of nodes of the variable.
  !!
  !! Let n be the number of physical variables.
  !! Row n+1 holds the totals.
  !! For example, `map(n+1, 4)` is the total number of degrees of freedom.
  INTEGER(I4B), ALLOCATABLE :: valMap(:)
  !! `valMap(k)` is the index where the values of degree of freedom `k`
  !! start. The size is the total number of degrees of freedom plus one.
END TYPE DOF_

TYPE(DOF_), PARAMETER :: TypeDOF = DOF_(map=NULL(), valMap=NULL())

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Contains the pointer to the [[DOF_]] data type.
!
! Use it to build an array of pointers to `DOF_`.

TYPE :: DOFPointer_
  CLASS(DOF_), POINTER :: ptr => NULL()
  !! Pointer to a `DOF_`, null by default
END TYPE DOFPointer_

!----------------------------------------------------------------------------
!                                                            SparseOrdering
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-14
! summary: Reordering scheme of a sparse matrix
!
! Stores the name of a reordering scheme.
! It also stores the permutation and the inverse permutation.
! `TypeSparseMatrixReOrdering` is a constant instance with an empty name
! and unallocated arrays.

TYPE :: SparseMatrixReOrdering_
  CHARACTER(10) :: name = ""
  !! Name of the reordering scheme, at most 10 characters, default empty
  INTEGER(I4B), ALLOCATABLE :: PERM(:)
  !! Permutation
  INTEGER(I4B), ALLOCATABLE :: IPERM(:)
  !! Inverse of the permutation
END TYPE SparseMatrixReOrdering_

TYPE(SparseMatrixReOrdering_), PARAMETER :: TypeSparseMatrixReOrdering = &
                                            SparseMatrixReOrdering_(PERM=NULL(), IPERM=NULL())

!----------------------------------------------------------------------------
!                                                               CSRSparsity_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-13
! summary: User data type for handling the sparsity pattern
!
! Stores the sparsity pattern of a matrix in the compressed sparse row
! (CSR) format. The pattern lists which entries of the matrix can be
! nonzero. It holds no values.
!
! `IA` and `JA` follow the usual CSR layout. `IA` holds the start of each
! row inside `JA`. `JA` holds the column index of each stored entry.
!
! `TypeCSRSparsity` is a constant instance with default values.
!
!{!pages/CSRSparsity_.md!}

TYPE :: CSRSparsity_
  INTEGER(I4B) :: nnz = 0
  !! Number of stored (nonzero) entries, default 0
  INTEGER(I4B) :: ncol = 0
  !! Number of columns, default 0
  INTEGER(I4B) :: nrow = 0
  !! Number of rows, default 0
  LOGICAL(LGT) :: isSorted = .FALSE.
  !! True if each row keeps its column indices in order, default false
  LOGICAL(LGT) :: isInitiated = .FALSE.
  !! Initiation flag, true after initiation, default false
  LOGICAL(LGT) :: isSparsityLock = .FALSE.
  !! Lock flag of the sparsity pattern, default false
  LOGICAL(LGT) :: isDiagStored = .FALSE.
  !! True if `idiag` holds the position of the diagonal entries,
  !! default false
  INTEGER(I4B), ALLOCATABLE :: IA(:)
  !! Start of each row in `JA`, size `nrow + 1`
  INTEGER(I4B), ALLOCATABLE :: JA(:)
  !! Column indices of the stored entries, size `nnz`
  INTEGER(I4B), ALLOCATABLE :: idiag(:)
  !! Position of the diagonal entry of each row, size `nrow`
  TYPE(IntVector_), ALLOCATABLE :: row(:)
  !! Column indices of each row, size `nrow`
  TYPE(DOF_) :: idof
  !! DOF for row
  TYPE(DOF_) :: jdof
  !! DOF for columns
END TYPE CSRSparsity_

TYPE(CSRSparsity_), PARAMETER :: TypeCSRSparsity = &
                                 CSRSparsity_(IA=NULL(), JA=NULL(), &
                                              Row=NULL())

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-13
! summary: Contains the pointer to the [[CSRSparsity_]] data type.
!
! Use it to build an array of pointers to `CSRSparsity_`.

TYPE :: CSRSparsityPointer_
  CLASS(CSRSparsity_), POINTER :: ptr => NULL()
  !! Pointer to a `CSRSparsity_`, null by default
END TYPE CSRSparsityPointer_

!----------------------------------------------------------------------------
!                                                                 SuperLU_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-25
! summary: SuperLU data structure
!
! Holds the data that the SuperLU library needs to factorize a sparse
! matrix and solve a linear system. The CSR arrays `ia`, `ja` and
! `nzval` hold the matrix.
!
! This type exists only with the `USE_SuperLU` build option.
!
! Each `is*Initiated` flag tells whether the matching SuperLU structure
! exists. All flags are false by default.

#ifdef USE_SuperLU
TYPE :: SuperLU_
  TYPE(SuperMatrix) :: A
  !! coefficient matrix
  TYPE(SuperMatrix) :: B
  !! right hand side
  TYPE(SuperMatrix) :: X
  !! solution
  TYPE(SuperMatrix) :: L
  !! lower triangular factor
  TYPE(SuperMatrix) :: U
  !! upper triangular factor
  TYPE(GlobalLU_t) :: Glu
  !! global data of the LU factorization
  TYPE(superlu_options_t) :: options
  !! SuperLU options
  TYPE(SuperLUStat_t) :: STAT
  !! SuperLU statistics
  TYPE(mem_usage_t) :: mem_usage
  !! memory usage reported by SuperLU
  TYPE(C_PTR) :: Work
  ! TYPE(C_PTR), POINTER :: Work
  !! work space for SuperLU, SuperLU chooses its size
  INTEGER(I4B), ALLOCATABLE :: ia(:)
  !! starting index of row, size(m+1)
  INTEGER(I4B), ALLOCATABLE :: ja(:)
  !! column indices, size(nnz)
  INTEGER(I4B), ALLOCATABLE :: perm_c(:)
  !! col permutation, size(n)
  INTEGER(I4B), ALLOCATABLE :: perm_r(:)
  !! row permutation, size(m)
  INTEGER(I4B), ALLOCATABLE :: etree(:)
  !! elimination tree, size(n)
  REAL(DFP), ALLOCATABLE :: nzval(:)
  !! nonzero values, size(nnz)
  REAL(DFP), ALLOCATABLE :: sol(:, :)
  !! solution, size(n, nrhs)
  REAL(DFP), ALLOCATABLE :: rhs(:, :)
  !! right hand side, size(m, nrhs)
  REAL(DFP), ALLOCATABLE :: R(:)
  !! row diagonal scaling, size(m)
  REAL(DFP), ALLOCATABLE :: C(:)
  !! column diagonal scaling, size(n)
  REAL(DFP), ALLOCATABLE :: ferr(:)
  !! forward error bound of each solution, size(nrhs)
  REAL(DFP), ALLOCATABLE :: berr(:)
  !! backward error of each solution, size(nrhs)
  CHARACTER(1, KIND=C_CHAR) :: equed(2)
  !! form of equilibration applied to the matrix
  INTEGER(C_SIZE_T) :: lwork = 0
  !! size of the work space, default 0
  INTEGER(C_SIZE_T) :: info = 0
  !! status code returned by SuperLU, default 0
  REAL(DFP) :: recip_pivot_growth = 0.0_DFP
  !! reciprocal pivot growth factor, default 0
  REAL(DFP) :: rcond = 0.0_DFP
  !! estimate of the reciprocal condition number, default 0
  LOGICAL(LGT) :: isAInitiated = .FALSE.
  !! true if `A` is ready
  LOGICAL(LGT) :: isBInitiated = .FALSE.
  !! true if `B` is ready
  LOGICAL(LGT) :: isXInitiated = .FALSE.
  !! true if `X` is ready
  LOGICAL(LGT) :: isLInitiated = .FALSE.
  !! true if `L` is ready
  LOGICAL(LGT) :: isUInitiated = .FALSE.
  !! true if `U` is ready
  LOGICAL(LGT) :: isGluInitiated = .FALSE.
  !! true if `Glu` is ready
  LOGICAL(LGT) :: isStatInitiated = .FALSE.
  !! true if `STAT` is ready
END TYPE SuperLU_
#endif

!----------------------------------------------------------------------------
!                                                             CSRMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: User data type for handling CSR matrices
!
! Stores a sparse real matrix in the compressed sparse row (CSR) format.
! The values are in `A`. The sparsity pattern is in `csr`.
!
! `TypeCSRMatrix` is a constant instance with default values.

TYPE :: CSRMatrix_
  LOGICAL(LGT) :: csrOwnership = .TRUE.
  !! True if the sparsity pattern `csr` belongs to this object,
  !! default true
  INTEGER(I4B) :: tDimension = 2_I4B
  !! Dimension of the matrix, default 2
  CHARACTER(20) :: matrixProp = 'UNSYM'
  !! Matrix property, default `'UNSYM'`
  REAL(DFP), ALLOCATABLE :: A(:)
  !! Nonzero values of the matrix, one value for each stored entry
  TYPE(CSRSparsity_) :: csr
  !! Sparsity pattern of the matrix
#ifdef USE_SuperLU
  TYPE(SuperLU_), POINTER :: slu => NULL()
  !! SuperLU data, null by default; present only with `USE_SuperLU`
#endif
END TYPE CSRMatrix_

TYPE(CSRMatrix_), PARAMETER :: TypeCSRMatrix = CSRMatrix_(A=NULL())

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Contains the pointer to the [[CSRMatrix_]] data type.
!
! Use it to build an array of pointers to `CSRMatrix_`.

TYPE :: CSRMatrixPointer_
  CLASS(CSRMatrix_), POINTER :: ptr => NULL()
  !! Pointer to a `CSRMatrix_`, null by default
END TYPE CSRMatrixPointer_

!----------------------------------------------------------------------------
!                                                          CSRPrecondition_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Preconditioner of a CSR matrix
!
! Holds an approximation `L U` of a square matrix, and the options that
! made it. `SetPrecondition` computes the factors. `ApplyPrecondition`
! solves a system with them.
!
! The factors are in the modified sparse row (MSR) format.
!
! 1. `A(1:nrow)` is the inverse of the diagonal of `U`.
! 2. `JA(1:nrow+1)` is the start of each row in `A` and `JA`.
! 3. From `nrow + 2` on, `A` has the other values, and `JA` has their
!    column numbers. Each row of `L` is followed by the same row of `U`.
!
! The diagonal of `L` is 1, and it is not stored.
!
! @note
! Plain assignment copies the arrays too.
! @endnote
!
! See also: [[CSRMatrix_]], [[PrecondOpt_]]

TYPE :: CSRPrecondition_
  LOGICAL(LGT) :: isInitiated = .FALSE.
  !! True if the factors are ready, default false
  INTEGER(I4B) :: pmatName = PRECOND_NONE
  !! Kind of the preconditioner, a component of `TypePrecondOpt`,
  !! default no preconditioner
  INTEGER(I4B) :: nnz = 0
  !! Number of entries in `A` and `JA`, default 0.
  !! It is `nrow + 1` plus the number of off-diagonal entries.
  INTEGER(I4B) :: ncol = 0
  !! Number of columns, default 0
  INTEGER(I4B) :: nrow = 0
  !! Number of rows, default 0
  INTEGER(I4B) :: lfil = 0
  !! Fill-in parameter of ILUT, ILUTP and ILUK, default 0
  INTEGER(I4B) :: mbloc = 0
  !! Block size for the column swaps of ILUTP and ILUDP, default 0
  REAL(DFP) :: alpha = 0.0_DFP
  !! Diagonal compensation parameter of ILUD and ILUDP, default 0
  REAL(DFP) :: droptol = 0.0_DFP
  !! Drop tolerance, default 0
  REAL(DFP) :: permtol = 0.0_DFP
  !! Tolerance for the column swaps of ILUTP and ILUDP, default 0
  REAL(DFP) :: omega = 1.0_DFP
  !! Relaxation factor of SSOR, default 1. The ILU kinds do not use it.
  REAL(DFP), ALLOCATABLE :: A(:)
  !! Values in the MSR format
  INTEGER(I4B), ALLOCATABLE :: JA(:)
  !! Row starts and column numbers in the MSR format
  INTEGER(I4B), ALLOCATABLE :: JU(:)
  !! Start of each row of `U` in `A` and `JA`
  INTEGER(I4B), ALLOCATABLE :: IPERM(:)
  !! Column permutation of size `2 * nrow`, only for ILUTP and ILUDP.
  !! `IPERM(1:nrow)` is the old number of each column, and
  !! `IPERM(nrow+1:2*nrow)` is the new number.
  INTEGER(I4B), ALLOCATABLE :: LEVS(:)
  !! Fill level of each entry of `U`, only for ILUK
END TYPE CSRPrecondition_

!----------------------------------------------------------------------------
!                                                       VoigtRank2Tensor_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-14
! summary: Voigt representation of rank2 tensor
!
! Stores a symmetric rank 2 tensor as a vector of six components.
! `TypeVoigtRank2Tensor` is a constant instance with default values.

TYPE :: VoigtRank2Tensor_
  REAL(DFP) :: V(6) = 0.0_DFP
  !! The six Voigt components, default 0
  REAL(DFP) :: Scale = 1.0_DFP
  !! Factor of the shear components, default 1.
  !! The shear components of the tensor are `Scale * V(4:6)`.
  INTEGER(I4B) :: VoigtType = StressTypeVoigt
  !! Voigt convention, default `StressTypeVoigt`.
  !! The other choice is `StrainTypeVoigt`.
END TYPE VoigtRank2Tensor_

TYPE(VoigtRank2Tensor_), PARAMETER :: TypeVoigtRank2Tensor &
                                      = VoigtRank2Tensor_()

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-14
! summary: Contains the pointer to the [[VoigtRank2Tensor_]] data type.
!
! Use it to build an array of pointers to `VoigtRank2Tensor_`.

TYPE :: VoigtRank2TensorPointer_
  CLASS(VoigtRank2Tensor_), POINTER :: ptr => NULL()
  !! Pointer to a `VoigtRank2Tensor_`, null by default
END TYPE VoigtRank2TensorPointer_

!----------------------------------------------------------------------------
!                                                                  Tensor_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary:  General type for Tensor
!
! Empty base type of all tensor types. It has no components.
! Types such as [[Rank2Tensor_]] extend it.

TYPE :: Tensor_
END TYPE Tensor_

!----------------------------------------------------------------------------
!                                                              Rank2Tensor_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-05
! summary:  Rank 2 tensor
!
! Stores a rank 2 tensor as a full 3 by 3 matrix.
! `TypeRank2Tensor` is a constant instance with default values.

TYPE, EXTENDS(Tensor_) :: Rank2Tensor_
  REAL(DFP) :: T(3, 3) = 0.0_DFP
  !! Components of the tensor, default 0
  LOGICAL(LGT) :: isSym = .FALSE.
  !! True if the tensor is symmetric, default false
END TYPE Rank2Tensor_

TYPE(Rank2Tensor_), PARAMETER :: TypeRank2Tensor = Rank2Tensor_()

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Contains the pointer to the [[Rank2Tensor_]] data type.
!
! Use it to build an array of pointers to `Rank2Tensor_`.

TYPE :: Rank2TensorPointer_
  CLASS(Rank2Tensor_), POINTER :: ptr => NULL()
  !! Pointer to a `Rank2Tensor_`, null by default
END TYPE Rank2TensorPointer_

!----------------------------------------------------------------------------
!                                                       DeformationGradient_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-05
! summary:  Deformation gradient tensor
!
! Stores the deformation gradient `F` as a 3 by 3 matrix.
! `F` maps a small vector in the reference configuration to the same
! vector in the current configuration.
! It is not symmetric in general.
!
! The type extends [[Rank2Tensor_]] and adds no components.
! `TypeDeformationGradient` is a constant instance with default values.

TYPE, EXTENDS(Rank2Tensor_) :: DeformationGradient_
END TYPE DeformationGradient_

TYPE(DeformationGradient_), PARAMETER :: TypeDeformationGradient &
                                         = DeformationGradient_()

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-05
! summary: Contains the pointer to the [[DeformationGradient_]] data type.
!
! Use it to build an array of pointers to `DeformationGradient_`.

TYPE :: DeformationGradientPointer_
  CLASS(DeformationGradient_), POINTER :: ptr => NULL()
  !! Pointer to a `DeformationGradient_`, null by default
END TYPE DeformationGradientPointer_

!----------------------------------------------------------------------------
!                                                           LeftCauchyGreen_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Left Cauchy Green deformation tensor
!
! Stores the left Cauchy Green deformation tensor `b` as a 3 by 3
! matrix.
! It is an Eulerian tensor, which means it lives in the current
! configuration.
! It is symmetric.
!
! The type extends [[Rank2Tensor_]] and adds no components.
! `TypeLeftCauchyGreen` is a constant instance with default values.
!
! Formula:
!   $$ b = F F^{T} = V^2 $$
!
! Here `F` is the deformation gradient and `V` is the left stretch
! tensor.
!
! See also: [[DeformationGradient_]], [[RightCauchyGreen_]]

TYPE, EXTENDS(Rank2Tensor_) :: LeftCauchyGreen_
END TYPE LeftCauchyGreen_

TYPE(LeftCauchyGreen_), PARAMETER :: TypeLeftCauchyGreen &
                                     = LeftCauchyGreen_()

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Contains the pointer to the [[LeftCauchyGreen_]] data type.
!
! Use it to build an array of pointers to `LeftCauchyGreen_`.

TYPE :: LeftCauchyGreenPointer_
  CLASS(LeftCauchyGreen_), POINTER :: ptr => NULL()
  !! Pointer to a `LeftCauchyGreen_`, null by default
END TYPE LeftCauchyGreenPointer_

!----------------------------------------------------------------------------
!                                                          RightCauchyGreen_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Right Cauchy Green deformation tensor
!
! Stores the right Cauchy Green deformation tensor `C` as a 3 by 3
! matrix.
! It is a Lagrangian tensor, which means it lives in the reference
! configuration.
! It is symmetric.
!
! The type extends [[Rank2Tensor_]] and adds no components.
! `TypeRightCauchyGreen` is a constant instance with default values.
!
! Formula:
!   $$ C = F^{T} F = U^2 $$
!
! Here `F` is the deformation gradient and `U` is the right stretch
! tensor.
!
! See also: [[DeformationGradient_]], [[LeftCauchyGreen_]]

TYPE, EXTENDS(Rank2Tensor_) :: RightCauchyGreen_
END TYPE RightCauchyGreen_

TYPE(RightCauchyGreen_), PARAMETER :: TypeRightCauchyGreen &
                                      = RightCauchyGreen_()

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Contains the pointer to the [[RightCauchyGreen_]] data type.
!
! Use it to build an array of pointers to `RightCauchyGreen_`.

TYPE :: RightCauchyGreenPointer_
  CLASS(RightCauchyGreen_), POINTER :: ptr => NULL()
  !! Pointer to a `RightCauchyGreen_`, null by default
END TYPE RightCauchyGreenPointer_

!----------------------------------------------------------------------------
!                                                                    Strain_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-05
! summary: Base type of the strain tensors
!
! Stores a strain tensor as a 3 by 3 matrix.
! Specific strain measures extend this type.
! They are [[AlmansiStrain_]], [[GreenStrain_]] and [[SmallStrain_]].
!
! The type extends [[Rank2Tensor_]] and adds no components.
! `TypeStrain` is a constant instance with default values.

TYPE, EXTENDS(Rank2Tensor_) :: Strain_
END TYPE Strain_

TYPE(Strain_), PARAMETER :: TypeStrain = Strain_()

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-05
! summary: Contains the pointer to the [[Strain_]] data type.
!
! Use it to build an array of pointers to `Strain_`.
! The pointer can also point to an extended type such as
! [[AlmansiStrain_]].

TYPE :: StrainPointer_
  CLASS(Strain_), POINTER :: ptr => NULL()
  !! Pointer to a `Strain_`, null by default
END TYPE StrainPointer_

!----------------------------------------------------------------------------
!                                                             AlmansiStrain_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-05
! summary: Almansi strain tensor
!
! Stores the Almansi strain tensor `e` as a 3 by 3 matrix.
! It is an Eulerian tensor, which means it lives in the current
! configuration.
! It is symmetric.
!
! The type extends [[Strain_]] and adds no components.
! `TypeAlmansiStrain` is a constant instance with default values.
!
! Formula:
!   $$ e = \frac{1}{2} (I - F^{-T} F^{-1}) $$
!
! Here `F` is the deformation gradient and `I` is the identity tensor.
!
! See also: [[GreenStrain_]], [[DeformationGradient_]]

TYPE, EXTENDS(Strain_) :: AlmansiStrain_
END TYPE AlmansiStrain_

TYPE(AlmansiStrain_), PARAMETER :: TypeAlmansiStrain = AlmansiStrain_()

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-05
! summary: Contains the pointer to the [[AlmansiStrain_]] data type.
!
! Use it to build an array of pointers to `AlmansiStrain_`.

TYPE :: AlmansiStrainPointer_
  CLASS(AlmansiStrain_), POINTER :: ptr => NULL()
  !! Pointer to an `AlmansiStrain_`, null by default
END TYPE AlmansiStrainPointer_

!----------------------------------------------------------------------------
!                                                             GreenStrain_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-05
! summary: Green strain tensor
!
! Stores the Green strain tensor `E` as a 3 by 3 matrix.
! It is a Lagrangian tensor, which means it lives in the reference
! configuration.
! It is symmetric.
!
! The type extends [[Strain_]] and adds no components.
! `TypeGreenStrain` is a constant instance with default values.
!
! Formula:
!   $$ E = \frac{1}{2} (F^{T} F - I) $$
!
! Here `F` is the deformation gradient and `I` is the identity tensor.
!
! See also: [[AlmansiStrain_]], [[DeformationGradient_]]

TYPE, EXTENDS(Strain_) :: GreenStrain_
END TYPE GreenStrain_

TYPE(GreenStrain_), PARAMETER :: TypeGreenStrain = GreenStrain_()

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-05
! summary: Contains the pointer to the [[GreenStrain_]] data type.
!
! Use it to build an array of pointers to `GreenStrain_`.

TYPE :: GreenStrainPointer_
  CLASS(GreenStrain_), POINTER :: ptr => NULL()
  !! Pointer to a `GreenStrain_`, null by default
END TYPE GreenStrainPointer_

!----------------------------------------------------------------------------
!                                                             SmallStrain_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-05
! summary: Small (infinitesimal) strain tensor
!
! Stores the small strain tensor `epsilon` as a 3 by 3 matrix.
! It is the symmetric part of the displacement gradient.
! It is accurate only when displacements and rotations are small.
!
! The type extends [[Strain_]] and adds no components.
! `TypeSmallStrain` is a constant instance with default values.
!
! Formula:
!   $$ \epsilon = \frac{1}{2} (\nabla u + \nabla u^{T}) $$
!
! Here `u` is the displacement field.
!
! See also: [[GreenStrain_]], [[AlmansiStrain_]]

TYPE, EXTENDS(Strain_) :: SmallStrain_
END TYPE SmallStrain_

TYPE(SmallStrain_), PARAMETER :: TypeSmallStrain = SmallStrain_()

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-05
! summary: Contains the pointer to the [[SmallStrain_]] data type.
!
! Use it to build an array of pointers to `SmallStrain_`.

TYPE :: SmallStrainPointer_
  CLASS(SmallStrain_), POINTER :: ptr => NULL()
  !! Pointer to a `SmallStrain_`, null by default
END TYPE SmallStrainPointer_

!----------------------------------------------------------------------------
!                                                         VelocityGradient_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Spatial velocity gradient tensor
!
! Stores the spatial velocity gradient `L` as a 3 by 3 matrix.
! It is the derivative of the velocity with respect to the current
! position.
! It is not symmetric in general.
!
! The type extends [[Rank2Tensor_]] and adds no components.
! `TypeVelocityGradient` is a constant instance with default values.
!
! Formula:
!   $$ L = \frac{\partial v}{\partial x} = \dot{F} F^{-1} $$
!
! Here `v` is the velocity, `x` is the current position, and `F` is the
! deformation gradient.
!
! See also: [[StrainRate_]], [[ContinuumSpin_]], [[DeformationGradient_]]

TYPE, EXTENDS(Rank2Tensor_) :: VelocityGradient_
END TYPE VelocityGradient_

TYPE(VelocityGradient_), PARAMETER :: TypeVelocityGradient &
                                      = VelocityGradient_()

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Contains the pointer to the [[VelocityGradient_]] data type.
!
! Use it to build an array of pointers to `VelocityGradient_`.

TYPE :: VelocityGradientPointer_
  CLASS(VelocityGradient_), POINTER :: ptr => NULL()
  !! Pointer to a `VelocityGradient_`, null by default
END TYPE VelocityGradientPointer_

!----------------------------------------------------------------------------
!                                                               StrainRate_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Strain rate (rate of deformation) tensor
!
! Stores the strain rate tensor `D` as a 3 by 3 matrix.
! It is the symmetric part of the velocity gradient.
!
! The type extends [[Rank2Tensor_]] and adds no components.
! `TypeStrainRate` is a constant instance with default values.
!
! Formula:
!   $$ D = \frac{1}{2} (L + L^{T}) $$
!
! Here `L` is the velocity gradient.
!
! See also: [[VelocityGradient_]], [[ContinuumSpin_]]

TYPE, EXTENDS(Rank2Tensor_) :: StrainRate_
END TYPE StrainRate_

TYPE(StrainRate_), PARAMETER :: TypeStrainRate = StrainRate_()

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Contains the pointer to the [[StrainRate_]] data type.
!
! Use it to build an array of pointers to `StrainRate_`.

TYPE :: StrainRatePointer_
  CLASS(StrainRate_), POINTER :: ptr => NULL()
  !! Pointer to a `StrainRate_`, null by default
END TYPE StrainRatePointer_

!----------------------------------------------------------------------------
!                                                            ContinuumSpin_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Continuum spin tensor
!
! Stores the continuum spin tensor `W` as a 3 by 3 matrix.
! It is the skew-symmetric part of the velocity gradient.
!
! The type extends [[Rank2Tensor_]] and adds no components.
! `TypeContinuumSpin` is a constant instance with default values.
!
! Formula:
!   $$ W = \frac{1}{2} (L - L^{T}) $$
!
! Here `L` is the velocity gradient.
!
! See also: [[VelocityGradient_]], [[StrainRate_]]

TYPE, EXTENDS(Rank2Tensor_) :: ContinuumSpin_
END TYPE ContinuumSpin_

TYPE(ContinuumSpin_), PARAMETER :: TypeContinuumSpin = ContinuumSpin_()

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Contains the pointer to the [[ContinuumSpin_]] data type.
!
! Use it to build an array of pointers to `ContinuumSpin_`.

TYPE :: ContinuumSpinPointer_
  CLASS(ContinuumSpin_), POINTER :: ptr => NULL()
  !! Pointer to a `ContinuumSpin_`, null by default
END TYPE ContinuumSpinPointer_

!----------------------------------------------------------------------------
!                                                                   Stress_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Stress tensor with its stress measure
!
! Stores a stress tensor as a 3 by 3 matrix and names its stress measure.
! The type extends [[Rank2Tensor_]], so the components are in `T`.
! `T` holds all nine components.
! This also fits non-symmetric measures, such as first Piola-Kirchhoff
! and Mandel stress.
!
! `stressType` is one of these constants from `GlobalData`.
!
! - `StressMeasureCauchy`, the default
! - `StressMeasureKirchhoff`
! - `StressMeasurePK1`
! - `StressMeasurePK2`
! - `StressMeasureMandel`
!
! `TypeStress` is a constant instance with default values.
!
! Formula:
!   $$ \tau = J\sigma = P F^{T} = F S F^{T}, \quad M = F^{T} P = C S $$
!
! Here `J` is the determinant of the deformation gradient `F`.
! `C` is the right Cauchy-Green tensor.
!
! See also: [[Rank2Tensor_]], [[MaterialJacobian_]]

TYPE, EXTENDS(Rank2Tensor_) :: Stress_
  INTEGER(I4B) :: stressType = StressMeasureCauchy
  !! Stress measure of `T`, one of the `StressMeasure*` constants
END TYPE Stress_

TYPE(Stress_), PARAMETER :: TypeStress = Stress_()

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Contains the pointer to the [[Stress_]] data type.
!
! Use it to build an array of pointers to `Stress_`.

TYPE :: StressPointer_
  CLASS(Stress_), POINTER :: ptr => NULL()
  !! Pointer to a `Stress_`, null by default
END TYPE StressPointer_

!----------------------------------------------------------------------------
!                                                         MaterialJacobian_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Material tangent (rank-4 tensor with minor symmetry)
!
! Stores the material tangent as a 6 by 6 matrix `C` in Voigt notation.
! The tangent relates a stress increment to a strain increment.
!
! The row and column order is `[11, 22, 33, 12, 23, 13]`.
! `C` maps the engineering strain vector to the stress vector.
! In the engineering strain vector, the shear strain is
! $\gamma = 2\varepsilon$.
! Hence `C(I, J)` equals the tensor component $\mathbb{C}_{ijkl}$.
!
! The components `stressType`, `strainType` and `rateType` label the
! tangent.
! They name the stress measure, the strain measure and the objective
! stress rate that the tangent pairs.
! The constants are in `GlobalData`.
!
! `TypeMaterialJacobian` is a constant instance with default values.
!
! Formula:
!   $$ d\sigma = \mathbb{C} : d\varepsilon $$
!
! See also: [[Stress_]]

TYPE :: MaterialJacobian_
  REAL(DFP) :: C(6, 6) = 0.0_DFP
  !! 3D Voigt tangent, order `[11, 22, 33, 12, 23, 13]`.
  !! It maps the engineering strain vector to the stress vector.
  !! Default 0.
  INTEGER(I4B) :: stressType = StressMeasureCauchy
  !! Stress measure, one of the `StressMeasure*` constants
  INTEGER(I4B) :: strainType = StrainMeasureSmall
  !! Strain measure, one of the `StrainMeasure*` constants
  INTEGER(I4B) :: rateType = StressRateNone
  !! Objective stress rate, one of the `StressRate*` constants
END TYPE MaterialJacobian_

TYPE(MaterialJacobian_), PARAMETER :: TypeMaterialJacobian = &
                                      MaterialJacobian_()

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Contains the pointer to the [[MaterialJacobian_]] data type.
!
! Use it to build an array of pointers to `MaterialJacobian_`.

TYPE :: MaterialJacobianPointer_
  CLASS(MaterialJacobian_), POINTER :: ptr => NULL()
  !! Pointer to a `MaterialJacobian_`, null by default
END TYPE MaterialJacobianPointer_

!----------------------------------------------------------------------------
!                                                       ReferenceTopology_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: This data type is defined to handle reference topology
!
! Describes one topological entity of a reference element.
! The entity can be a point, an edge, a face or a cell.
! It stores the entity name, its dimension and its node numbers.
!
! [[ReferenceElement_]] keeps an array of this type in its component
! `topology`.
!
! See also: [[ReferenceElement_]]

TYPE :: ReferenceTopology_
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  !! Node numbers of the entity, not allocated by default
  INTEGER(I4B) :: name = 0
  !! Name (element type) of the entity, default 0
  INTEGER(I4B) :: xiDimension = 0
  !! Dimension of the entity, 0 for a point to 3 for a cell
END TYPE ReferenceTopology_

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Contains the pointer to the [[ReferenceTopology_]] data type.
!
! Use it to build an array of pointers to `ReferenceTopology_`.

TYPE :: ReferenceTopologyPointer_
  CLASS(ReferenceTopology_), POINTER :: ptr => NULL()
  !! Pointer to a `ReferenceTopology_`, null by default
END TYPE ReferenceTopologyPointer_

!----------------------------------------------------------------------------
!                                                      ReferenceElementOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Reference element options
!
! Holds the size limits and the topology tables of the reference
! elements.
! `TypeRefelemOpt` is a constant instance with default values.
!
! You can change the limits `maxFaces`, `maxEdges`, `maxPoints` and
! `maxOrder*` at compile time.
! Define the matching preprocessor macro, for example
! `REFELEM_MAX_FACES` or `REFELEM_MAX_LINE_ORDER`.
! Without the macro, the default value below applies.
!
! The element names have the numbers 1 to 8.
! The order is point, line, triangle, quadrangle, tetrahedron,
! hexahedron, prism and pyramid.
! This number selects the entry in the tables `tCells`, `tFaces`,
! `tEdges` and `tPoints`.
!
! The tables `faceElemType*` give the topology of each face of an
! element. The faces follow the face order of the element in the
! library.
!
! Examples
!
! - [test 1](|base|BaseType/examples/TypeRefelemOpt_test_1.F90)
! - [test 2](|base|BaseType/examples/TypeRefelemOpt_test_2.F90)
!
! See also: [[ReferenceElement_]]

TYPE :: RefelemOpt_
#ifdef REFELEM_MAX_FACES
  INTEGER(I4B) :: maxFaces = REFELEM_MAX_FACES
#else
  INTEGER(I4B) :: maxFaces = 6
#endif
  !! Maximum number of faces of an element, default 6

#ifdef REFELEM_MAX_EDGES
  INTEGER(I4B) :: maxEdges = REFELEM_MAX_EDGES
#else
  INTEGER(I4B) :: maxEdges = 12
#endif
  !! Maximum number of edges of an element, default 12

#ifdef REFELEM_MAX_POINTS
  INTEGER(I4B) :: maxPoints = REFELEM_MAX_POINTS
#else
  INTEGER(I4B) :: maxPoints = 8
#endif
  !! Maximum number of points of an element, default 8

  !! The following are the maximum orders of the elements in a mesh
#ifdef REFELEM_MAX_LINE_ORDER
  INTEGER(I4B) :: maxOrderLine = REFELEM_MAX_LINE_ORDER
#else
  INTEGER(I4B) :: maxOrderLine = 2_I4B
#endif
  !! Maximum order of a line, default 2

#ifdef REFELEM_MAX_TRIANGLE_ORDER
  INTEGER(I4B) :: maxOrderTriangle = REFELEM_MAX_TRIANGLE_ORDER
#else
  INTEGER(I4B) :: maxOrderTriangle = 2_I4B
#endif
  !! Maximum order of a triangle, default 2

#ifdef REFELEM_MAX_QUADRANGLE_ORDER
  INTEGER(I4B) :: maxOrderQuadrangle = REFELEM_MAX_QUADRANGLE_ORDER
#else
  INTEGER(I4B) :: maxOrderQuadrangle = 2_I4B
#endif
  !! Maximum order of a quadrangle, default 2

#ifdef REFELEM_MAX_TETRAHEDRON_ORDER
  INTEGER(I4B) :: maxOrderTetrahedron = REFELEM_MAX_TETRAHEDRON_ORDER
#else
  INTEGER(I4B) :: maxOrderTetrahedron = 2_I4B
#endif
  !! Maximum order of a tetrahedron, default 2

#ifdef REFELEM_MAX_HEXAHEDRON_ORDER
  INTEGER(I4B) :: maxOrderHexahedron = REFELEM_MAX_HEXAHEDRON_ORDER
#else
  INTEGER(I4B) :: maxOrderHexahedron = 2_I4B
#endif
  !! Maximum order of a hexahedron, default 2

#ifdef REFELEM_MAX_PRISM_ORDER
  INTEGER(I4B) :: maxOrderPrism = REFELEM_MAX_PRISM_ORDER
#else
  INTEGER(I4B) :: maxOrderPrism = 2_I4B
#endif
  !! Maximum order of a prism, default 2

#ifdef REFELEM_MAX_PYRAMID_ORDER
  INTEGER(I4B) :: maxOrderPyramid = REFELEM_MAX_PYRAMID_ORDER
#else
  INTEGER(I4B) :: maxOrderPyramid = 2_I4B
#endif
  !! Maximum order of a pyramid, default 2

  INTEGER(I4B) :: point = 1
  !! Number of the point element
  INTEGER(I4B) :: line = 2
  !! Number of the line element
  INTEGER(I4B) :: triangle = 3
  !! Number of the triangle element
  INTEGER(I4B) :: quadrangle = 4
  !! Number of the quadrangle element
  INTEGER(I4B) :: tetrahedron = 5
  !! Number of the tetrahedron element
  INTEGER(I4B) :: hexahedron = 6
  !! Number of the hexahedron element
  INTEGER(I4B) :: prism = 7
  !! Number of the prism element
  INTEGER(I4B) :: pyramid = 8
  !! Number of the pyramid element
  INTEGER(I4B) :: tElemTopologyType_0D = 1
  !! Total number of element topology types with dimension 0
  INTEGER(I4B) :: tElemTopologyType_1D = 1
  !! Total number of element topology types with dimension 1
  INTEGER(I4B) :: tElemTopologyType_2D = 2
  !! Total number of element topology types with dimension 2
  INTEGER(I4B) :: tElemTopologyType_3D = 4
  !! Total number of element topology types with dimension 3
  INTEGER(I4B) :: tElemTopologyType = 8
  !! Total number of element topology types
  INTEGER(I4B) :: elemTopologyname(8) = [Point, Line, Triangle, Quadrangle, &
                                         Tetrahedron, Hexahedron, Prism, &
                                         Pyramid]
  !! Names of the element topologies, in the order of the numbers above

  INTEGER(I4B) :: tCells(8) = [1, 1, 1, 1, 1, 1, 1, 1]
  !! Number of cells of each element topology.
  !! The only cell is the element itself.
  INTEGER(I4B) :: tFaces(8) = [0, 2, 3, 4, 4, 6, 5, 5]
  !! Number of faces of each element topology.
  !! The dimension of a face is one less than that of the element.
  !! For example, the faces of a triangle are its three sides.
  INTEGER(I4B) :: tEdges(8) = [0, 0, 0, 0, 6, 12, 9, 8]
  !! Number of edges of each element topology.
  !! Only 3D elements have edges. The value is 0 for the others, because
  !! their sides count as faces.
  INTEGER(I4B) :: tPoints(8) = [1, 2, 3, 4, 4, 8, 6, 5]
  !! Number of points of each element topology.
  !! A point is a topology entity with `xiDimension` 0.
  INTEGER(I4B) :: faceElemTypeLine(2) = Point
  !! Element types of the faces of a line
  INTEGER(I4B) :: faceElemTypeTriangle(3) = Line
  !! Element types of the faces of a triangle

  INTEGER(I4B) :: faceElemTypeQuadrangle(4) = Line
  !! Element types of the faces of a quadrangle

  INTEGER(I4B) :: faceElemTypeTetrahedron(4) = Triangle
  !! Element types of the faces of a tetrahedron

  INTEGER(I4B) :: faceElemTypeHexahedron(6) = Quadrangle
  !! Element types of the faces of a hexahedron

  INTEGER(I4B) :: faceElemTypePrism(5) = [Triangle, Quadrangle, &
                                          Quadrangle, Quadrangle, Triangle]
  !! Element types of the faces of a prism, in the face order of
  !! `GetFaceConnectivity_Prism`: bottom triangle, three quadrangles,
  !! top triangle
  INTEGER(I4B) :: faceElemTypePyramid(5) = [Quadrangle, Triangle, &
                                            Triangle, Triangle, Triangle]
  !! Element types of the faces of a pyramid, in the face order of
  !! `GetFaceConnectivity_Pyramid`: base quadrangle, four triangles

  REAL(DFP) :: unitTriangleCoord(2, 3) = RESHAPE( &
               [0.0_DFP, 0.0_DFP, &
                1.0_DFP, 0.0_DFP, &
                0.0_DFP, 1.0_DFP], [2, 3])
  !! Unit triangle coordinates
  REAL(DFP) :: biunitTriangleCoord(2, 3) = RESHAPE( &
               [-1.0_DFP, -1.0_DFP, &
                1.0_DFP, -1.0_DFP, &
                -1.0_DFP, 1.0_DFP], [2, 3])
  !! Biunit triangle coordinates
END TYPE RefelemOpt_

TYPE(RefelemOpt_), PARAMETER :: TypeRefelemOpt = RefelemOpt_()

!----------------------------------------------------------------------------
!                                                                   MeshOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-09
! summary: options for mesh
!
! Holds the size limits used by mesh data.
! `TypeMeshOpt` is a constant instance with default values.
!
! You can change each limit at compile time.
! Define the matching preprocessor macro, for example
! `MESH_MAX_NODE_TO_NODE`.
! Without the macro, the default value below applies.
!
! See also: [[RefelemOpt_]]

TYPE :: MeshOpt_
#ifdef MESH_MAX_NODE_TO_NODE
  INTEGER(I4B) :: maxNodeToNode = MESH_MAX_NODE_TO_NODE
#else
  INTEGER(I4B) :: maxNodeToNode = 256
#endif
  !! Maximum number of node neighbours of a node, default 256.
  !! Macro `MESH_MAX_NODE_TO_NODE`.

#ifdef MESH_MAX_NODE_TO_ELEM
  INTEGER(I4B) :: maxNodeToElem = MESH_MAX_NODE_TO_ELEM
#else
  INTEGER(I4B) :: maxNodeToElem = 128
#endif
  !! Maximum number of elements that share a node, default 128.
  !! Macro `MESH_MAX_NODE_TO_ELEM`.

#ifdef MESH_MAX_CONNECTIVITY_SIZE
  INTEGER(I4B) :: maxCon = MESH_MAX_CONNECTIVITY_SIZE
#else
  INTEGER(I4B) :: maxCon = 256
#endif
  !! Maximum size of a connectivity vector, default 256.
  !! Macro `MESH_MAX_CONNECTIVITY_SIZE`.

#ifdef MESH_MAX_NNE
  INTEGER(I4B) :: maxNNE = MESH_MAX_NNE
#else
  INTEGER(I4B) :: maxNNE = 128
#endif
  !! Maximum number of nodes in an element, default 128.
  !! Macro `MESH_MAX_NNE`.
END TYPE MeshOpt_

TYPE(MeshOpt_), PARAMETER :: TypeMeshOpt = MeshOpt_()

!----------------------------------------------------------------------------
!                                                          ReferenceElement_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-02
! summary: An abstract data type for Reference Element
!
! Describes a reference element, such as a line, triangle or
! hexahedron.
! It stores the element name, its order, its node coordinates and the
! topology of its points, edges, faces and cell.
!
! Types such as [[ReferencePoint_]] extend this type.
!
! See also: [[ReferenceTopology_]], [[RefelemOpt_]],
! [[highorder_refelem]]
!
!{!pages/docs-api/ReferenceElement/ReferenceElement_.md!}

TYPE :: ReferenceElement_
  CHARACTER(10) :: domainName = "GENERAL"
  !! Domain of the element, one of `"UNIT"`, `"BIUNIT"` or `"GENERAL"`
  INTEGER(I4B) :: entityCounts(4) = 0
  !! Number of 0D, 1D, 2D and 3D entities.
  !! `entityCounts(1)` is the total number of points.
  !! `entityCounts(2)` is the total number of edges.
  !! `entityCounts(3)` is the total number of faces.
  !! `entityCounts(4)` is the total number of cells.
  INTEGER(I4B) :: xiDimension = 0
  !! Dimension of the element, default 0
  INTEGER(I4B) :: name = 0
  !! Name (element type) of the element, default 0
  INTEGER(I4B) :: order = 0
  !! Order of the element, default 0
  INTEGER(I4B) :: nsd = 0
  !! Number of spatial dimensions, default 0
  INTEGER(I4B) :: interpolationPointType = Equidistance
  !! Type of the interpolation points, default `Equidistance`.
  !! Other values are `GaussLegendre`, `GaussLobatto` and `Chebyshev`.
  TYPE(ReferenceTopology_), ALLOCATABLE :: topology(:)
  !! Topology of the 0D, 1D, 2D and 3D entities, not allocated by default
  REAL(DFP), ALLOCATABLE :: xiJ(:, :)
  !! Node coordinates, not allocated by default.
  !! Each row holds one spatial component.
  !! Each column holds one node.
  PROCEDURE(highorder_refelem), POINTER, PASS(obj) :: &
    highOrderElement => NULL()
  !! Routine that builds a higher order element, null by default
END TYPE ReferenceElement_

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-02
! summary: Contains the pointer to the [[ReferenceElement_]] data type.
!
! Use it to build an array of pointers to `ReferenceElement_`.

TYPE :: ReferenceElementPointer_
  CLASS(ReferenceElement_), POINTER :: ptr => NULL()
  !! Pointer to a `ReferenceElement_`, null by default
END TYPE ReferenceElementPointer_

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Interface of the procedure pointer `highOrderElement`
!
! Defines the shape of a subroutine that builds a higher order element
! from a reference element.
! `ReferenceElement_` uses it for its component `highOrderElement`.
! The pointer is null by default.
! Use `PROCEDURE(highorder_refelem)` to declare your own procedure
! pointer of this shape.
!
! Examples
!
! - [test 1](|base|BaseType/examples/highorder_refelem_test_1.F90)
! - [test 2](|base|BaseType/examples/highorder_refelem_test_2.F90)
!
! See also: [[ReferenceElement_]]

ABSTRACT INTERFACE
  SUBROUTINE highorder_refelem(obj, order, highOrderobj, ipType)
    IMPORT :: ReferenceElement_, I4B
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! the reference element, it is not changed
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the new element
    CLASS(ReferenceElement_), INTENT(INOUT) :: highOrderobj
    !! the new higher order element
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of the interpolation points, see `GlobalData`
  END SUBROUTINE highorder_refelem
END INTERFACE

!----------------------------------------------------------------------------
!                                                          ReferencePoint_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Reference point element
!
! Describes a point, the reference element of dimension 0.
! It extends [[ReferenceElement_]] and adds no components.
! Its own type tells a point apart from the other reference elements.
!
! `TypeReferencePoint` is a constant of this type.
! All its integer components are 0, and `xiJ` and `topology` are not
! allocated.
!
! See also: [[ReferenceElement_]]
!
!{!pages/docs-api/ReferencePoint/ReferencePoint_.md!}

TYPE, EXTENDS(ReferenceElement_) :: ReferencePoint_
END TYPE ReferencePoint_

TYPE(ReferencePoint_), PARAMETER :: &
  TypeReferencePoint = ReferencePoint_(XiJ=NULL(), &
                                       EntityCounts=[0, 0, 0, 0], &
                                       xiDimension=0, NAME=0, &
                                       Topology=NULL(), Order=0, NSD=0)

!----------------------------------------------------------------------------
!                                                          ReferenceLine_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Reference line element
!
! Describes a line, the reference element of dimension 1.
! It extends [[ReferenceElement_]] and adds no components.
! Its own type tells a line apart from the other reference elements.
!
! `TypeReferenceLine` is a constant of this type.
! All its integer components are 0, and `xiJ` and `topology` are not
! allocated.
!
! See also: [[ReferenceElement_]]
!
!{!pages/docs-api/ReferenceLine/ReferenceLine_.md!}

TYPE, EXTENDS(ReferenceElement_) :: ReferenceLine_
END TYPE ReferenceLine_

TYPE(ReferenceLine_), PARAMETER :: &
  TypeReferenceLine = ReferenceLine_( &
  XiJ=NULL(), EntityCounts=[0, 0, 0, 0], &
  xiDimension=0, NAME=0, &
  Topology=NULL(), Order=0, NSD=0)

!----------------------------------------------------------------------------
!                                                      ReferenceTriangle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Reference triangle element
!
! Describes a triangle, a reference element of dimension 2.
! It extends [[ReferenceElement_]] and adds no components.
! Its own type tells a triangle apart from the other reference elements.
!
! `TypeReferenceTriangle` is a constant of this type.
! All its integer components are 0, and `xiJ` and `topology` are not
! allocated.
!
! See also: [[ReferenceElement_]]
!
!{!pages/ReferenceTriangle.md}

TYPE, EXTENDS(ReferenceElement_) :: ReferenceTriangle_
END TYPE ReferenceTriangle_

TYPE(ReferenceTriangle_), PARAMETER :: &
  TypeReferenceTriangle = ReferenceTriangle_(XiJ=NULL(), &
                                             EntityCounts=[0, 0, 0, 0], &
                                             xiDimension=0, NAME=0, &
                                             Topology=NULL(), Order=0, NSD=0)

!----------------------------------------------------------------------------
!                                                       ReferenceQuadrangle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Reference quadrangle element
!
! Describes a quadrangle, a reference element of dimension 2.
! It extends [[ReferenceElement_]] and adds no components.
! Its own type tells a quadrangle apart from the other reference
! elements.
!
! `TypeReferenceQuadrangle` is a constant of this type.
! All its integer components are 0, and `xiJ` and `topology` are not
! allocated.
!
! See also: [[ReferenceElement_]]
!
!{!pages/ReferenceQuadrangle/ReferenceQuadrangle_.md!}

TYPE, EXTENDS(ReferenceElement_) :: ReferenceQuadrangle_
END TYPE ReferenceQuadrangle_

TYPE(ReferenceQuadrangle_), PARAMETER :: &
  TypeReferenceQuadrangle &
  = ReferenceQuadrangle_( &
  XiJ=NULL(), EntityCounts=[0, 0, 0, 0], &
  xiDimension=0, NAME=0, &
  Topology=NULL(), Order=0, NSD=0)

!----------------------------------------------------------------------------
!                                                    ReferenceTetrahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Reference tetrahedron element
!
! Describes a tetrahedron, a reference element of dimension 3.
! It extends [[ReferenceElement_]] and adds no components.
! Its own type tells a tetrahedron apart from the other reference
! elements.
!
! `TypeReferenceTetrahedron` is a constant of this type.
! All its integer components are 0, and `xiJ` and `topology` are not
! allocated.
!
! See also: [[ReferenceElement_]]
!
!{!pages/ReferenceTetrahedron/ReferenceTetrahedron_.md!}

TYPE, EXTENDS(ReferenceElement_) :: ReferenceTetrahedron_
END TYPE ReferenceTetrahedron_

TYPE(ReferenceTetrahedron_), PARAMETER :: &
  TypeReferenceTetrahedron = ReferenceTetrahedron_(XiJ=NULL(), &
                                                   EntityCounts=[0, 0, 0, &
                                                                 0], &
                                                   xiDimension=0, NAME=0, &
                                                   Topology=NULL(), Order=0, &
                                                   NSD=0)

!----------------------------------------------------------------------------
!                                                     ReferenceHexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Reference hexahedron element
!
! Describes a hexahedron, a reference element of dimension 3.
! It extends [[ReferenceElement_]] and adds no components.
! Its own type tells a hexahedron apart from the other reference
! elements.
!
! `TypeReferenceHexahedron` is a constant of this type.
! All its integer components are 0, and `xiJ` and `topology` are not
! allocated.
!
! See also: [[ReferenceElement_]]
!
!{!pages/docs-api/ReferenceHexahedron/ReferenceHexahedron_.md}

TYPE, EXTENDS(ReferenceElement_) :: ReferenceHexahedron_
END TYPE ReferenceHexahedron_

TYPE(ReferenceHexahedron_), PARAMETER :: &
  TypeReferenceHexahedron &
  = ReferenceHexahedron_( &
  XiJ=NULL(), &
  EntityCounts=[0, 0, 0, 0], &
  xiDimension=0, &
  NAME=0, &
  Topology=NULL(), &
  Order=0, &
  NSD=0)

!----------------------------------------------------------------------------
!                                                            ReferencePrism_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Reference prism element
!
! Describes a prism, a reference element of dimension 3.
! It extends [[ReferenceElement_]] and adds no components.
! Its own type tells a prism apart from the other reference elements.
!
! `TypeReferencePrism` is a constant of this type.
! All its integer components are 0, and `xiJ` and `topology` are not
! allocated.
!
! See also: [[ReferenceElement_]]
!
!{!pages/ReferencePrism.md}

TYPE, EXTENDS(ReferenceElement_) :: ReferencePrism_
END TYPE ReferencePrism_

TYPE(ReferencePrism_), PARAMETER :: TypeReferencePrism &
                                    = ReferencePrism_( &
                                    XiJ=NULL(), &
                                    EntityCounts=[0, 0, 0, 0], &
                                    xiDimension=0, &
                                    NAME=0, &
                                    Topology=NULL(), &
                                    Order=0, &
                                    NSD=0)

!----------------------------------------------------------------------------
!                                                          ReferencePyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Reference pyramid element
!
! Describes a pyramid, a reference element of dimension 3.
! It extends [[ReferenceElement_]] and adds no components.
! Its own type tells a pyramid apart from the other reference elements.
!
! `TypeReferencePyramid` is a constant of this type.
! All its integer components are 0, and `xiJ` and `topology` are not
! allocated.
!
! See also: [[ReferenceElement_]]
!
!{!pages/ReferencePyramid.md}

TYPE, EXTENDS(ReferenceElement_) :: ReferencePyramid_
END TYPE ReferencePyramid_

TYPE(ReferencePyramid_), PARAMETER :: TypeReferencePyramid &
                                      = ReferencePyramid_( &
                                      XiJ=NULL(), &
                                      EntityCounts=[0, 0, 0, 0], &
                                      xiDimension=0, &
                                      NAME=0, &
                                      Topology=NULL(), &
                                      Order=0, &
                                      NSD=0)

!----------------------------------------------------------------------------
!                                                                 KeyValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-14
! summary: A simple key and value pair, like one entry of a dictionary
!
! Stores one entry of a dictionary.
! The key is a string and the value is a real matrix.
! Use an array of `KeyValue_` to build a small dictionary.
!
! `TypeKeyValue` is a constant of this type.
! Its `DataType` is 0 and `VALUE` is not allocated.

TYPE :: KeyValue_
  INTEGER(I4B) :: DataType = 0
  !! Integer tag of the data type, default 0
  TYPE(String) :: Key
  !! Key of the entry
  REAL(DFP), ALLOCATABLE :: VALUE(:, :)
  !! Value of the entry, a real matrix, not allocated by default
END TYPE KeyValue_

TYPE(KeyValue_), PARAMETER :: TypeKeyValue = KeyValue_(VALUE=NULL())

!----------------------------------------------------------------------------
!                                                                FEVariable_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-14
! summary: Finite element variable
!
! A finite element variable holds the values of a scalar, vector or
! matrix quantity. The quantity is constant, or varies in space, in
! time, or in space and time.
!
! The values live at nodes when `defineOn` is nodal. They live at
! quadrature points when `defineOn` is quadrature.
!
! The variable keeps all values in the one dimensional array
! `val(1:len)`, in column major (Fortran) order. The shape of the data
! is `s(1:tshape)` and `len = PRODUCT(s(1:tshape))`. `capacity` is the
! allocated size of `val`. It can be larger than `len`.
!
! The shape depends on `rank` and `varType`. Here `ncomp` is the number
! of vector components. `nrow` and `ncol` are the matrix sizes. `ns` is
! the number of nodes or quadrature points in space. `nt` is the number
! of nodes or quadrature points in time.
!
!| `rank` | `varType` | `s` | `tshape` |
!| --- | --- | --- | --- |
!| Scalar | Constant | [1] | 1 |
!| Scalar | Space | [ns] | 1 |
!| Scalar | Time | [nt] | 1 |
!| Scalar | SpaceTime | [ns, nt] | 2 |
!| Vector | Constant | [ncomp] | 1 |
!| Vector | Space | [ncomp, ns] | 2 |
!| Vector | Time | [ncomp, nt] | 2 |
!| Vector | SpaceTime | [ncomp, ns, nt] | 3 |
!| Matrix | Constant | [nrow, ncol] | 2 |
!| Matrix | Space | [nrow, ncol, ns] | 3 |
!| Matrix | Time | [nrow, ncol, nt] | 3 |
!| Matrix | SpaceTime | [nrow, ncol, ns, nt] | 4 |
!
! For example, take a vector space-time variable. The value for
! component `i`, space point `j` and time point `k` sits at
! `val(i + (j - 1) * ncomp + (k - 1) * ncomp * ns)`.

TYPE :: FEVariable_
  LOGICAL(LGT) :: isInit = .FALSE.
  !! True after initiation, default `.FALSE.`
  INTEGER(I4B) :: s(MAX_RANK_FEVARIABLE) = 0
  !! Shape of the data, see the table above.
  !! Only the entries `s(1:tshape)` count.
  INTEGER(I4B) :: tshape = 0
  !! Number of entries of `s` in use.
  !! It follows from `rank` and `varType`, see the table above.
  INTEGER(I4B) :: defineOn = 0
  !! Where the values live.
  !! `Nodal` means at nodes and `Quadrature` means at quadrature points.
  INTEGER(I4B) :: varType = 0
  !! Variation of the values: `Constant`, `Space`, `Time` or `SpaceTime`
  INTEGER(I4B) :: RANK = 0
  !! Rank of the quantity: `Scalar`, `Vector` or `Matrix`
  INTEGER(I4B) :: len = 0_I4B
  !! Current number of values, `PRODUCT(s(1:tshape))`
  INTEGER(I4B) :: capacity = 0_I4B
  !! Allocated size of `val`
  REAL(DFP), ALLOCATABLE :: val(:)
  !! The values, not allocated by default
END TYPE FEVariable_

TYPE(FEVariable_), PARAMETER :: TypeFEVariable = FEVariable_(val=NULL())

!----------------------------------------------------------------------------
!                                                         FEVariableConstant_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-10
! summary: Tag type for a finite element variable constant in space and time
!
! An empty type without components.
! Its constant instance `TypeFEVariableConstant` selects the constant
! variation, for example in generic calls.
! The matching `varType` value of [[FEVariable_]] is `Constant` from
! `GlobalData`.
!
! See also: [[FEVariable_]]

TYPE :: FEVariableConstant_
END TYPE FEVariableConstant_

TYPE(FEVariableConstant_), PARAMETER :: TypeFEVariableConstant = &
                                        FEVariableConstant_()

TYPE(FEVariableConstant_), PARAMETER :: TypeVariableConstant = &
                                        FEVariableConstant_()

!----------------------------------------------------------------------------
!                                                           FEVariableSpace_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-10
! summary: Tag type for a finite element variable that varies in space
!
! An empty type without components.
! Its constant instance `TypeFEVariableSpace` selects the space
! variation, for example in generic calls.
! The matching `varType` value of [[FEVariable_]] is `Space` from
! `GlobalData`.
!
! See also: [[FEVariable_]]

TYPE :: FEVariableSpace_
END TYPE FEVariableSpace_

TYPE(FEVariableSpace_), PARAMETER :: TypeFEVariableSpace = FEVariableSpace_()
TYPE(FEVariableSpace_), PARAMETER :: TypeVariableSpace = FEVariableSpace_()

!----------------------------------------------------------------------------
!                                                       FEVariableSpaceTime_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-10
! summary: Tag type for a finite element variable in space and time
!
! An empty type without components.
! Its constant instance `TypeFEVariableSpaceTime` selects the space-time
! variation, for example in generic calls.
! The matching `varType` value of [[FEVariable_]] is `SpaceTime` from
! `GlobalData`.
!
! See also: [[FEVariable_]]

TYPE :: FEVariableSpaceTime_
END TYPE FEVariableSpaceTime_

TYPE(FEVariableSpaceTime_), PARAMETER :: TypeFEVariableSpaceTime &
                                         = FEVariableSpaceTime_()
TYPE(FEVariableSpaceTime_), PARAMETER :: TypeVariableSpaceTime &
                                         = FEVariableSpaceTime_()

!----------------------------------------------------------------------------
!                                                            FEVariableTime_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-10
! summary: Tag type for a finite element variable that varies in time
!
! An empty type without components.
! Its constant instance `TypeFEVariableTime` selects the time
! variation, for example in generic calls.
! The matching `varType` value of [[FEVariable_]] is `Time` from
! `GlobalData`.
!
! See also: [[FEVariable_]]

TYPE :: FEVariableTime_
END TYPE FEVariableTime_

TYPE(FEVariableTime_), PARAMETER :: TypeFEVariableTime = FEVariableTime_()
TYPE(FEVariableTime_), PARAMETER :: TypeVariableTime = FEVariableTime_()

!----------------------------------------------------------------------------
!                                                          FEVariableScalar_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-10
! summary: Tag type for a scalar finite element variable
!
! An empty type without components.
! Its constant instance `TypeFEVariableScalar` selects the scalar
! rank, for example in generic calls.
! The matching `RANK` value of [[FEVariable_]] is `Scalar` from
! `GlobalData`.
!
! See also: [[FEVariable_]]

TYPE :: FEVariableScalar_
END TYPE FEVariableScalar_

TYPE(FEVariableScalar_), PARAMETER :: TypeFEVariableScalar &
                                      = FEVariableScalar_()

TYPE(FEVariableScalar_), PARAMETER :: TypeVariableScalar &
                                      = FEVariableScalar_()

!----------------------------------------------------------------------------
!                                                          FEVariableVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-10
! summary: Tag type for a vector finite element variable
!
! An empty type without components.
! Its constant instance `TypeFEVariableVector` selects the vector
! rank, for example in generic calls.
! The matching `RANK` value of [[FEVariable_]] is `Vector` from
! `GlobalData`.
!
! See also: [[FEVariable_]]

TYPE :: FEVariableVector_
END TYPE FEVariableVector_

TYPE(FEVariableVector_), PARAMETER :: TypeFEVariableVector &
                                      = FEVariableVector_()

TYPE(FEVariableVector_), PARAMETER :: TypeVariableVector &
                                      = FEVariableVector_()

!----------------------------------------------------------------------------
!                                                          FEVariableMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-10
! summary: Tag type for a matrix finite element variable
!
! An empty type without components.
! Its constant instance `TypeFEVariableMatrix` selects the matrix
! rank, for example in generic calls.
! The matching `RANK` value of [[FEVariable_]] is `Matrix` from
! `GlobalData`.
!
! See also: [[FEVariable_]]

TYPE :: FEVariableMatrix_
END TYPE FEVariableMatrix_

TYPE(FEVariableMatrix_), PARAMETER :: TypeFEVariableMatrix &
                                      = FEVariableMatrix_()
TYPE(FEVariableMatrix_), PARAMETER :: TypeVariableMatrix &
                                      = FEVariableMatrix_()

!----------------------------------------------------------------------------
!                                                           QuadraturePoint_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-10
! summary: Quadrature points for numerical integration
!
! Stores the data of a quadrature rule in the two-dimensional array
! `points`.
! `TypeQuadraturePoint` is a constant instance with default values.
!
!{!pages/docs-api/QuadraturePoint/QuadraturePoint_.md!}

TYPE :: QuadraturePoint_
  LOGICAL(LGT) :: isInit = .FALSE.
  !! True after `Initiate`, default false
  INTEGER(I4B) :: txi = 0
  !! Number of coordinates of a point, `nrow - 1`, default 0
  INTEGER(I4B) :: nrow = 0
  !! Number of rows in points which contains useful data
  INTEGER(I4B) :: ncol = 0
  !! Number of cols in points which contains useful data
  INTEGER(I4B) :: nrowCapacity = 0
  !! Current row capacity of points
  INTEGER(I4B) :: ncolCapacity = 0
  !! Current col capacity of points
  REAL(DFP), ALLOCATABLE :: points(:, :)
  !! Each column is one point, not allocated by default.
  !! Rows `1:txi` hold the coordinates. Row `txi + 1` holds the weight.
END TYPE QuadraturePoint_

TYPE(QuadraturePoint_), PARAMETER :: TypeQuadraturePoint = &
                                     QuadraturePoint_(points=NULL())

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-10
! summary: Contains the pointer to the [[QuadraturePoint_]] data type.
!
! Use it to build an array of pointers to `QuadraturePoint_`.

TYPE :: QuadraturePointPointer_
  CLASS(QuadraturePoint_), POINTER :: ptr => NULL()
  !! Pointer to a `QuadraturePoint_`, null by default
END TYPE QuadraturePointPointer_

!----------------------------------------------------------------------------
!                                                         BaseInterpolation_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-09
! summary: Base type of the interpolation families
!
! An empty type without components.
! [[LagrangeInterpolation_]], [[HermitInterpolation_]],
! [[SerendipityInterpolation_]], [[HierarchyInterpolation_]] and
! [[OrthogonalInterpolation_]] extend it.
! Use it as the common parent when you select an interpolation family.

TYPE :: BaseInterpolation_
END TYPE BaseInterpolation_

!----------------------------------------------------------------------------
!                                                     LagrangeInterpolation_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary: Tag type for Lagrange basis functions
!
! An empty type without components.
! Lagrange basis functions interpolate nodal values.
! `TypeLagrangeInterpolation` is a constant instance, for use in generic
! calls.
!
! See also: [[BaseInterpolation_]]

TYPE, EXTENDS(BaseInterpolation_) :: LagrangeInterpolation_
END TYPE LagrangeInterpolation_

TYPE(LagrangeInterpolation_), PARAMETER :: TypeLagrangeInterpolation &
                                           = LagrangeInterpolation_()

!----------------------------------------------------------------------------
!                                                       HermitInterpolation_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary: Tag type for Hermit basis functions
!
! An empty type without components.
! Hermit basis functions interpolate nodal values and their derivatives.
! `TypeHermitInterpolation` is a constant instance, for use in generic
! calls.
!
! See also: [[BaseInterpolation_]]

TYPE, EXTENDS(BaseInterpolation_) :: HermitInterpolation_
END TYPE HermitInterpolation_

TYPE(HermitInterpolation_), PARAMETER :: TypeHermitInterpolation &
                                         = HermitInterpolation_()

!----------------------------------------------------------------------------
!                                                  SerendipityInterpolation_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary: Tag type for serendipity basis functions
!
! An empty type without components.
! Serendipity basis functions place nodes on the element boundary and
! use few or no interior nodes.
! `TypeSerendipityInterpolation` is a constant instance, for use in
! generic calls.
!
! See also: [[BaseInterpolation_]]

TYPE, EXTENDS(BaseInterpolation_) :: SerendipityInterpolation_
END TYPE SerendipityInterpolation_

TYPE(SerendipityInterpolation_), PARAMETER :: TypeSerendipityInterpolation &
                                              = SerendipityInterpolation_()

!----------------------------------------------------------------------------
!                                                    HierarchyInterpolation_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary: Tag type for hierarchical basis functions
!
! An empty type without components.
! The basis of a lower order is a subset of the basis of a higher order.
! `TypeHierarchyInterpolation` is a constant instance, for use in generic
! calls.
!
! See also: [[BaseInterpolation_]]

TYPE, EXTENDS(BaseInterpolation_) :: HierarchyInterpolation_
END TYPE HierarchyInterpolation_

TYPE(HierarchyInterpolation_), PARAMETER :: TypeHierarchyInterpolation &
                                            = HierarchyInterpolation_()

!----------------------------------------------------------------------------
!                                                    OrthogonalInterpolation_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary: Tag type for orthogonal basis functions
!
! An empty type without components.
! The basis functions are orthogonal polynomials.
! `TypeOrthogonalInterpolation` is a constant instance, for use in generic
! calls.
!
! See also: [[BaseInterpolation_]]

TYPE, EXTENDS(BaseInterpolation_) :: OrthogonalInterpolation_
END TYPE OrthogonalInterpolation_

TYPE(OrthogonalInterpolation_), PARAMETER :: TypeOrthogonalInterpolation &
                                             = OrthogonalInterpolation_()

!----------------------------------------------------------------------------
!                                                          BaseContinuity_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-03
! summary:  Base type of the continuity of basis functions
!
! An empty type without components.
! The continuity, also called conformity, tells how basis functions
! connect across element boundaries.
! The types [[H1_]], [[HDIV_]], [[HCURL_]] and [[DG_]] extend it.
! `TypeBaseContinuity` is a constant instance.

TYPE :: BaseContinuity_
END TYPE BaseContinuity_

TYPE(BaseContinuity_), PARAMETER :: TypeBaseContinuity = BaseContinuity_()

!----------------------------------------------------------------------------
!                                                                     H1_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-03
! summary: Tag type for H1 continuity
!
! An empty type without components.
! Basis functions of this type are continuous across element boundaries.
! `TypeH1` is a constant instance, for use in generic calls.
!
! See also: [[BaseContinuity_]]

TYPE, EXTENDS(BaseContinuity_) :: H1_
END TYPE H1_

TYPE(H1_), PARAMETER :: TypeH1 = H1_()

!----------------------------------------------------------------------------
!                                                                     HDIV_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-03
! summary: Tag type for H(div) continuity
!
! An empty type without components.
! Basis functions of this type have a continuous normal component across
! element boundaries.
! `TypeHDIV` is a constant instance, for use in generic calls.
!
! See also: [[BaseContinuity_]]

TYPE, EXTENDS(BaseContinuity_) :: HDIV_
END TYPE HDIV_

TYPE(HDIV_), PARAMETER :: TypeHDIV = HDIV_()

!----------------------------------------------------------------------------
!                                                                   HCURL_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-03
! summary: Tag type for H(curl) continuity
!
! An empty type without components.
! Basis functions of this type have a continuous tangential component
! across element boundaries.
! `TypeHCURL` is a constant instance, for use in generic calls.
!
! See also: [[BaseContinuity_]]

TYPE, EXTENDS(BaseContinuity_) :: HCURL_
END TYPE HCURL_

TYPE(HCURL_), PARAMETER :: TypeHCURL = HCURL_()

!----------------------------------------------------------------------------
!                                                                      DG_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-03
! summary: Tag type for discontinuous Galerkin continuity
!
! An empty type without components.
! Basis functions of this type are not continuous across element
! boundaries.
! `TypeDG` is a constant instance, for use in generic calls.
!
! See also: [[BaseContinuity_]]

TYPE, EXTENDS(BaseContinuity_) :: DG_
END TYPE DG_

TYPE(DG_), PARAMETER :: TypeDG = DG_()

!----------------------------------------------------------------------------
!                                                                 Derivative
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-06
! summary: Integer codes that name the variable of a derivative
!
! Use these constants to select the variable of a derivative.
! `DEL_NONE` means no derivative.
! `DEL_X`, `DEL_Y` and `DEL_Z` select one space coordinate.
! `DEL_X_ALL` selects all space coordinates.
! `DEL_t` selects time.
!
! See also: [[DerivativeTerm_]]

INTEGER(I4B), PARAMETER :: DEL_NONE = 0
!! no derivative
INTEGER(I4B), PARAMETER :: DEL_X = 1
!! derivative with respect to x
INTEGER(I4B), PARAMETER :: DEL_Y = 2
!! derivative with respect to y
INTEGER(I4B), PARAMETER :: DEL_Z = 3
!! derivative with respect to z
INTEGER(I4B), PARAMETER :: DEL_X_ALL = 4
!! derivative with respect to all space coordinates
INTEGER(I4B), PARAMETER :: DEL_t = -1
!! derivative with respect to time

!----------------------------------------------------------------------------
!                                                             DerivativeTerm_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-06
! summary: Integer codes that name the variable of a derivative
!
! The components hold the same codes as the constants `DEL_NONE`,
! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` and `DEL_t`.
! The constant `TypeDerivativeTerm` holds the default values.
! Use it as `TypeDerivativeTerm%x` to select a derivative in space.

TYPE :: DerivativeTerm_
  INTEGER(I4B) :: NONE = 0
  !! no derivative
  INTEGER(I4B) :: x = 1
  !! derivative with respect to x
  INTEGER(I4B) :: y = 2
  !! derivative with respect to y
  INTEGER(I4B) :: z = 3
  !! derivative with respect to z
  INTEGER(I4B) :: xAll = 4
  !! derivative with respect to all space coordinates
  INTEGER(I4B) :: t = -1
  !! derivative with respect to time
END TYPE DerivativeTerm_

TYPE(DerivativeTerm_), PARAMETER :: TypeDerivativeTerm = DerivativeTerm_()

!----------------------------------------------------------------------------
!                                                            ElementData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Basic data that describes one element
!
! This type stores sizes, topology and type of an element.
! Every component is -1 until you set it.
! The constant `TypeElementData` holds the default values.

TYPE :: ElementData_
  INTEGER(I4B) :: NSD = -1
  !! spatial dimension
  INTEGER(I4B) :: NNE = -1
  !! number of nodes in the element
  INTEGER(I4B) :: NNS = -1
  !! number of nodes in the space element
  INTEGER(I4B) :: NNT = -1
  !! number of nodes in the time element
  INTEGER(I4B) :: xiDimension = -1
  !! dimension of the reference element
  INTEGER(I4B) :: ElemTopology = -1
  !! topology of the element
  INTEGER(I4B) :: SpaceElemTopo = -1
  !! topology of the space element
  INTEGER(I4B) :: TimeElemTopo = -1
  !! topology of the time element
  INTEGER(I4B) :: ElemType = -1
  !! type of the element
  INTEGER(I4B) :: MAT_Type = -1
  !! material type of the element
END TYPE ElementData_

TYPE(ElementData_), PARAMETER :: TypeElementData = ElementData_()

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Pointer to [[ElementData_]]

TYPE :: ElementDataPointer_
  CLASS(ElementData_), POINTER :: ptr => NULL()
  !! pointer to an `ElementData_` object, null by default
END TYPE ElementDataPointer_

!----------------------------------------------------------------------------
!                                                           ElemShapeData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Shape function data at all integration points of an element
!
! This type stores the shape functions, their derivatives and the
! mapping data at every integration point of one element.
! The allocatable components are not allocated by default.
! The constant `TypeElemShapeData` holds the default values.
!
! The sizes below use these symbols.
!
! - `nsd` is the spatial dimension.
! - `xidim` is the dimension of the reference element.
! - `nips` is the number of integration points.
! - `nns` is the number of shape functions.
!
!{!pages/docs-api/ElemShapeData/ElemshapeData_.md!}
!
TYPE :: ElemShapeData_
  INTEGER(I4B) :: nsd = 0
  !! spatial dimension of the element
  INTEGER(I4B) :: xidim = 0
  !! dimension of the reference element
  INTEGER(I4B) :: nips = 0
  !! number of integration points
  INTEGER(I4B) :: nns = 0
  !! number of shape functions, the same as the number of nodes
  REAL(DFP), ALLOCATABLE :: N(:, :)
  !! shape function values `N(I, ips)`, size `(nns, nips)`
  REAL(DFP), ALLOCATABLE :: dNdXi(:, :, :)
  !! derivatives of the shape functions with respect to the reference
  !! coordinates, size `(nns, xidim, nips)`
  REAL(DFP), ALLOCATABLE :: jacobian(:, :, :)
  !! Jacobian matrix `J(:, :, ips)` of the mapping from reference to
  !! physical element, size `(nsd, xidim, nips)`
  REAL(DFP), ALLOCATABLE :: js(:)
  !! determinant of the Jacobian at each integration point, size `nips`
  REAL(DFP), ALLOCATABLE :: ws(:)
  !! weight of each integration point, size `nips`
  REAL(DFP), ALLOCATABLE :: dNdXt(:, :, :)
  !! derivatives of the shape functions with respect to the physical
  !! coordinates, size `(nns, nsd, nips)`
  REAL(DFP), ALLOCATABLE :: NLaplacian(:, :)
  !! Laplacian of the shape functions, size `(nns, nips)`
  REAL(DFP), ALLOCATABLE :: thickness(:)
  !! thickness of the element at each integration point, size `nips`
  REAL(DFP), ALLOCATABLE :: coord(:, :)
  !! coordinates of the integration points, size `(nsd, nips)`
  REAL(DFP), ALLOCATABLE :: normal(:, :)
  !! normal vector, used for a facet element
END TYPE ElemShapeData_

TYPE(ElemShapeData_), PARAMETER :: &
  TypeElemShapeData = ElemShapeData_(N=NULL(), dNdXi=NULL(), &
                                     Jacobian=NULL(), Js=NULL(), Ws=NULL(), &
                                     dNdXt=NULL(), Thickness=NULL(), &
                                     Coord=NULL(), Normal=NULL())

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Pointer to [[ElemShapeData_]]

TYPE :: ElemShapeDataPointer_
  CLASS(ElemShapeData_), POINTER :: ptr => NULL()
  !! pointer to an `ElemShapeData_` object, null by default
END TYPE ElemShapeDataPointer_

!----------------------------------------------------------------------------
!                                                           STElemShapeData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-08
! summary: Shape function data of a space-time element
!
! This type extends [[ElemShapeData_]] with the data of the time
! direction. It keeps all components of `ElemShapeData_`.
! The allocatable components are not allocated by default.
! The constant `TypeSTElemShapeData` holds the default values.
!
! The sizes use `nns`, `nsd` and `nips` of [[ElemShapeData_]].
! Here `nnt` is the number of nodes in the time domain.

TYPE, EXTENDS(ElemShapeData_) :: STElemShapeData_
  REAL(DFP) :: wt = 0.0
  !! weight of the integration point in the time domain
  ! REAL(DFP) :: theta = 0.0
  ! Gauss point in time domain
  REAL(DFP) :: jt = 0.0
  !! Jacobian $\frac{dt}{d\theta}$ of the mapping in time
  INTEGER(I4B) :: nnt = 0
  !! number of nodes in the time domain
  REAL(DFP), ALLOCATABLE :: T(:)
  !! shape functions in the time domain, size `nnt`
  REAL(DFP), ALLOCATABLE :: dTdTheta(:)
  !! derivatives of the time shape functions with respect to the
  !! reference time coordinate, size `nnt`
  REAL(DFP), ALLOCATABLE :: dNTdt(:, :, :)
  !! time derivative of the space-time shape functions,
  !! size `(nns, nnt, nips)`
  REAL(DFP), ALLOCATABLE :: dNTdXt(:, :, :, :)
  !! spatial derivatives of the space-time shape functions,
  !! size `(nns, nnt, nsd, nips)`
END TYPE STElemShapeData_

TYPE(STElemShapeData_), PARAMETER :: &
  TypeSTElemShapeData = STElemShapeData_(N=NULL(), dNdXi=NULL(), &
                                         Jacobian=NULL(), Js=NULL(), &
                                         Ws=NULL(), dNdXt=NULL(), &
                                         Thickness=NULL(), Coord=NULL(), &
                                         Normal=NULL(), T=NULL(), &
                                         dTdTheta=NULL(), dNTdt=NULL(), &
                                         dNTdXt=NULL())

!----------------------------------------------------------------------------
!                                                            CellFEWorkData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Geometry and interpolation data of one cell
!
! This type holds the geometry and interpolation data of one cell. It is
! work space for building finite element matrices and vectors on cells.
! It holds no physical data.
!
! Call `Initiate` of `CellFEWorkData_Method` once to allocate the arrays.
! The fill method of classes then sets the data of one cell. The `t*`,
! `*_nrow` and `*_ncol` components give the part of each array in use.
! The number of quadrature points is `elemsd%nips`.

TYPE :: CellFEWorkData_
  LOGICAL(LGT) :: isInit = .FALSE.
  !! isInit is set to true when we use Initiate method
  INTEGER(I4B) :: globalCell = 0
  !! global number of the cell
  INTEGER(I4B) :: localCell = 0
  !! local number of the cell
  INTEGER(I4B) :: elemTopo = 0
  !! topology of the cell, used for example by the interior penalty
  !! parameter (`PenaltyParamOnDirichletFace`, `PenaltyParamOnInternalFace`)
  INTEGER(I4B) :: order_tsize = 0
  !! number of entries of `order` in use, at most 3
  INTEGER(I4B) :: fecon_tsize = 0
  !! number of entries of `fecon` in use
  INTEGER(I4B) :: geofecon_tsize = 0
  !! number of entries of `geofecon` in use
  INTEGER(I4B) :: xij_nrow = 0
  !! number of rows of `xij` in use, the spatial dimension
  INTEGER(I4B) :: xij_ncol = 0
  !! number of columns of `xij` in use, it equals `geofecon_tsize`
  INTEGER(I4B) :: order(3) = 0
  !! order of the cell in the x, y and z directions
  INTEGER(I4B), ALLOCATABLE :: fecon(:)
  !! degrees of freedom of the solution on the cell, from fedof
  INTEGER(I4B), ALLOCATABLE :: geofecon(:)
  !! degrees of freedom of the geometry on the cell, from geofedof
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  !! nodal coordinates of the cell, one column per node
  TYPE(QuadraturePoint_) :: quad
  !! quadrature points of the cell, the same for `elemsd` and `geoElemsd`
  TYPE(ElemShapeData_) :: elemsd
  !! shape data of the solution, from the finite element of fedof
  TYPE(ElemShapeData_) :: geoElemsd
  !! shape data of the geometry, from the finite element of geofedof
END TYPE CellFEWorkData_

!----------------------------------------------------------------------------
!                                                            FaceFEWorkData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Geometry and interpolation data of one face of a cell
!
! This type holds the geometry and interpolation data of one face of a
! cell, seen from that cell only. It is work space for face integrals
! that need one side, such as Nitsche terms on a boundary face. It holds
! no physical data.
!
! It extends [[CellFEWorkData_]]. The cell data is the same, but the
! inherited `quad`, `elemsd` and `geoElemsd` are at the quadrature points
! of the face, not at the quadrature points of the cell.
!
! Call `Initiate` of `FaceFEWorkData_Method` once to allocate the arrays.

TYPE, EXTENDS(CellFEWorkData_) :: FaceFEWorkData_
  INTEGER(I4B) :: localFace = 0
  !! local number of the face in the cell
  INTEGER(I4B) :: faceOrient_tsize = 0
  !! number of entries of `faceOrient` in use, 1 in 2D and 3 in 3D
  INTEGER(I4B) :: faceOrient(3) = 0
  !! orientation code of the face in the cell
  REAL(DFP) :: faceMeasure = 0.0_DFP
  !! length (2D) or area (3D) of the face, used for example by the
  !! interior penalty parameter
  REAL(DFP) :: cellMeasure = 0.0_DFP
  !! area (2D) or volume (3D) of the cell, used for example by the
  !! interior penalty parameter
  TYPE(QuadraturePoint_) :: facetQuad
  !! quadrature points of the face in facet coordinates
  TYPE(ElemShapeData_) :: facetElemsd
  !! facet shape data of the solution: js, ws, thickness, outward normal
  TYPE(ElemShapeData_) :: geoFacetElemsd
  !! facet shape data of the geometry
END TYPE FaceFEWorkData_

!----------------------------------------------------------------------------
!                                                            JumpFEWorkData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Geometry and interpolation data of an internal face
!
! This type holds the geometry and interpolation data of one internal
! face, seen from its master and its slave cell. It is work space for
! face integrals of jumps and averages in DG methods. It holds no
! physical data.
!
! The master defines the quadrature points of the face. The slave data is
! evaluated at the same physical points, so point q is the same physical
! point on both sides. The weights, the Jacobian and the normal of the
! face come from the master. `slavePointMethod` tells how the slave
! points are found:
!
! 1. inverse of the geometry map of the slave cell
!    (`GetLocalCoordFromGlobalCoord` of `AbstractFE_`),
! 2. face orientation codes of both cells
!    (`GetSlaveFacetQuadraturePoints` of `AbstractFE_`).
!
! Call `Initiate` of `JumpFEWorkData_Method` once to allocate the arrays.

TYPE :: JumpFEWorkData_
  LOGICAL(LGT) :: isInit = .FALSE.
  !! isInit is set to true when we use Initiate method
  INTEGER(I4B) :: facetElement = 0
  !! number of the facet element in the mesh
  INTEGER(I4B) :: slavePointMethod = 2
  !! how the slave points are found
  !! 1: inverse of the geometry map, 2: face orientation codes
  INTEGER(I4B) :: fecon_tsize = 0
  !! number of entries of `fecon` in use
  INTEGER(I4B), ALLOCATABLE :: fecon(:)
  !! degrees of freedom of the face, master then slave
  TYPE(FaceFEWorkData_) :: master
  !! data of the face seen from the master cell, with the face data
  TYPE(FaceFEWorkData_) :: slave
  !! data of the slave cell at the points of the master; `facetQuad`,
  !! `facetElemsd` and `geoFacetElemsd` of slave are not used
END TYPE JumpFEWorkData_

!----------------------------------------------------------------------------
!                                                              Meshquality_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Names of the mesh quality measures
!
! Holds the integer codes of the measures that rate the quality of a
! mesh element.
! Use the parameter `QualityMeasure` to read them.
! For example, `QualityMeasure%AspectRatio` selects the aspect ratio.
! The component `Default` has the same code as `AspectRatio`.

TYPE :: QualityMeasure_
  INTEGER(I4B), PUBLIC :: area = 100
  !! area
  INTEGER(I4B), PUBLIC :: maxAngle = 101
  !! largest angle
  INTEGER(I4B), PUBLIC :: minAngle = 102
  !! smallest angle
  INTEGER(I4B), PUBLIC :: AngleRatio = 103
  !! angle ratio
  INTEGER(I4B), PUBLIC :: RadiusRatio = 104
  !! radius ratio
  INTEGER(I4B), PUBLIC :: EdgeRatio = 105
  !! edge ratio
  INTEGER(I4B), PUBLIC :: AspectRatio = 106
  !! aspect ratio
  INTEGER(I4B), PUBLIC :: ScaledJacobian = 107
  !! scaled Jacobian
  INTEGER(I4B), PUBLIC :: Default = 106
  !! default measure, the aspect ratio
END TYPE QualityMeasure_

TYPE(QualityMeasure_), PARAMETER :: QualityMeasure = QualityMeasure_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-09
! summary: OpenMP and EASIFEM
!
! Holds the OpenMP state of the current thread.
! The module variable `OMP` is of this type and is thread private.
! The parameter `TypeOpenMP` holds the default values.
!
! The defaults describe a serial run with one thread.

TYPE :: OpenMP_
  INTEGER(I4B) :: RANK = 0
  !! rank of the thread, default 0
  INTEGER(I4B) :: NUM_THREADS = 1
  !! number of threads in use, default 1
  INTEGER(I4B) :: MAX_THREADS = 1
  !! maximum number of threads, default 1
  INTEGER(I4B) :: STATE = OMP_THREADS_JOINED
  !! state of the threads, default `OMP_THREADS_JOINED`
  LOGICAL(LGT) :: IS_INIT = .FALSE.
  !! true after the initiation of OpenMP
  LOGICAL(LGT) :: DID_I_INIT = .FALSE.
  !! true if this thread initiated OpenMP
END TYPE OpenMP_

TYPE(OpenMP_), PARAMETER :: TypeOpenMP = OpenMP_()
TYPE(OpenMP_) :: OMP
!$OMP THREADPRIVATE( OMP )

!----------------------------------------------------------------------------
!                                                              MultiIndices_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Multi-indices of a simplex
!
! Stores the dimension `d` of a simplex and the order `n` of a
! polynomial on it.
! Both components are 0 by default.
!
! Examples
!
! - [test 1](|base|BaseType/examples/MultiIndices_test_1.F90)

TYPE :: MultiIndices_
  INTEGER(I4B) :: d = 0_I4B
  !! dimension of the simplex, default 0
  INTEGER(I4B) :: n = 0_I4B
  !! order, default 0
END TYPE MultiIndices_

!----------------------------------------------------------------------------
!                                                                   Range_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-04-09
! summary:  Range denotes the triplet index
!
! A range of indices given by a start, an end and an increment.
! It has the same meaning as the triplet `is:ie:ic` of a Fortran array
! section.

TYPE :: Range_
  INTEGER(I4B) :: is = 0_I4B
  !! first index of the range
  INTEGER(I4B) :: ie = 0_I4B
  !! last index of the range
  INTEGER(I4B) :: ic = 1_I4B
  !! increment between two indices, default 1
END TYPE Range_

!----------------------------------------------------------------------------
!                                                                Interval1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-04-09
! summary:  Interval1D_ denotes the 1d interval
!
! A closed interval on the real line, given by its two end points.
! Both end points are 0 by default.

TYPE :: Interval1D_
  REAL(DFP) :: lower = 0.0_DFP
  !! lower limit, default 0
  REAL(DFP) :: upper = 0.0_DFP
  !! upper limit, default 0
END TYPE Interval1D_

!----------------------------------------------------------------------------
!                                                         SpaceTimeFunction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Abstract interface of a scalar function of space and time
!
! Defines the shape of a pure function that takes a point `x` and a time
! `t`, and returns one real number.
! Use it to declare procedure pointers or dummy procedures.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `x` and `t`
!
! Examples
!
! - [test 1](|base|BaseType/examples/iface_SpaceTimeFunction_test_1.F90)
!
! See also: [[iface_SpaceFunction]], [[iface_TimeFunction]]

ABSTRACT INTERFACE
  PURE FUNCTION iface_SpaceTimeFunction(x, t) RESULT(ans)
    IMPORT :: DFP
    REAL(DFP), INTENT(IN) :: x(:)
    !! coordinates of the point
    REAL(DFP), INTENT(IN) :: t
    !! time
    REAL(DFP) :: ans
    !! value of the function
  END FUNCTION iface_SpaceTimeFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                              SpaceFunction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Abstract interface of a scalar function of space
!
! Defines the shape of a pure function that takes a point `x` and
! returns one real number.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `x`
!
! Examples
!
! - [test 1](|base|BaseType/examples/iface_SpaceFunction_test_1.F90)
!
! See also: [[iface_SpaceTimeFunction]], [[iface_ScalarFunction]]

ABSTRACT INTERFACE
  PURE FUNCTION iface_SpaceFunction(x) RESULT(ans)
    IMPORT :: DFP
    REAL(DFP), INTENT(IN) :: x(:)
    !! coordinates of the point
    REAL(DFP) :: ans
    !! value of the function
  END FUNCTION iface_SpaceFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                              TimeFunction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Abstract interface of a scalar function of time
!
! Defines the shape of a pure function that takes a time `t` and
! returns one real number.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `t`
!
! Examples
!
! - [test 1](|base|BaseType/examples/iface_TimeFunction_test_1.F90)
!
! See also: [[iface_SpaceTimeFunction]]

ABSTRACT INTERFACE
  PURE FUNCTION iface_TimeFunction(t) RESULT(ans)
    IMPORT :: DFP
    REAL(DFP), INTENT(IN) :: t
    !! time
    REAL(DFP) :: ans
    !! value of the function
  END FUNCTION iface_TimeFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                               1DFunction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Abstract interface of a scalar function of one variable
!
! Defines the shape of a pure function that takes one real number `x`
! and returns one real number.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `x`
!
! Examples
!
! - [test 1](|base|BaseType/examples/iface_1DFunction_test_1.F90)
!
! See also: [[iface_2DFunction]], [[iface_3DFunction]]

ABSTRACT INTERFACE
  PURE FUNCTION iface_1DFunction(x) RESULT(ans)
    IMPORT :: DFP
    REAL(DFP), INTENT(IN) :: x
    !! coordinate
    REAL(DFP) :: ans
    !! value of the function
  END FUNCTION iface_1DFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                               2DFunction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Abstract interface of a scalar function of two variables
!
! Defines the shape of a pure function that takes two real numbers `x`
! and `y`, and returns one real number.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `(x, y)`
!
! Examples
!
! - [test 1](|base|BaseType/examples/iface_2DFunction_test_1.F90)
!
! See also: [[iface_1DFunction]], [[iface_3DFunction]]

ABSTRACT INTERFACE
  PURE FUNCTION iface_2DFunction(x, y) RESULT(ans)
    IMPORT :: DFP
    REAL(DFP), INTENT(IN) :: x, y
    !! first and second coordinates
    REAL(DFP) :: ans
    !! value of the function
  END FUNCTION iface_2DFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                               3DFunction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Abstract interface of a scalar function of three variables
!
! Defines the shape of a pure function that takes three real numbers
! `x`, `y` and `z`, and returns one real number.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `(x, y, z)`
!
! Examples
!
! - [test 1](|base|BaseType/examples/iface_3DFunction_test_1.F90)
!
! See also: [[iface_1DFunction]], [[iface_2DFunction]]

ABSTRACT INTERFACE
  PURE FUNCTION iface_3DFunction(x, y, z) RESULT(ans)
    IMPORT :: DFP
    REAL(DFP), INTENT(IN) :: x, y, z
    !! first, second and third coordinates
    REAL(DFP) :: ans
    !! value of the function
  END FUNCTION iface_3DFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ScalarFunction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-21
! summary: Abstract interface of a scalar function with optional point
!
! Defines the shape of a pure function that returns one real number.
! The point `x` is optional, so the function may be a constant.
!
! Returns:
!   ans : REAL(DFP) - value of the function
!
! Examples
!
! - [test 1](|base|BaseType/examples/iface_ScalarFunction_test_1.F90)
!
! See also: [[iface_VectorFunction]], [[iface_MatrixFunction]]

ABSTRACT INTERFACE
  PURE FUNCTION iface_ScalarFunction(x) RESULT(ans)
    IMPORT :: DFP
    REAL(DFP), INTENT(IN), OPTIONAL :: x(:)
    !! coordinates of the point
    REAL(DFP) :: ans
    !! value of the function
  END FUNCTION iface_ScalarFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                             VectorFunction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-21
! summary: Abstract interface of a vector function with optional point
!
! Defines the shape of a pure function that returns a real vector.
! The point `x` is optional, so the function may be a constant.
! The function allocates the size of the result.
!
! Returns:
!   ans : REAL(DFP) - allocatable vector, the value of the function
!
! Examples
!
! - [test 1](|base|BaseType/examples/iface_VectorFunction_test_1.F90)
!
! See also: [[iface_ScalarFunction]], [[iface_MatrixFunction]]

ABSTRACT INTERFACE
  PURE FUNCTION iface_VectorFunction(x) RESULT(ans)
    IMPORT :: DFP
    REAL(DFP), INTENT(IN), OPTIONAL :: x(:)
    !! coordinates of the point
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! value of the function
  END FUNCTION iface_VectorFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                             MatrixFunction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-21
! summary: Abstract interface of a matrix function with optional point
!
! Defines the shape of a pure function that returns a real matrix.
! The point `x` is optional, so the function may be a constant.
! The function allocates the shape of the result.
!
! Returns:
!   ans : REAL(DFP) - allocatable matrix, the value of the function
!
! Examples
!
! - [test 1](|base|BaseType/examples/iface_MatrixFunction_test_1.F90)
!
! See also: [[iface_ScalarFunction]], [[iface_VectorFunction]]

ABSTRACT INTERFACE
  PURE FUNCTION iface_MatrixFunction(x) RESULT(ans)
    IMPORT :: DFP
    REAL(DFP), INTENT(IN), OPTIONAL :: x(:)
    !! coordinates of the point
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! value of the function
  END FUNCTION iface_MatrixFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                    InterfaceScalarSubroutine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-20
! summary: Abstract interface of a subroutine that returns one real number
!
! Defines the shape of a subroutine that reads a list of real arguments
! and stores one real number in `ans`.
! Only the first `nargs` entries of `args` are meaningful.
!
! Examples
!
! - [test 1](|base|BaseType/examples/InterfaceScalarSubroutine_test_1.F90)
!
! See also: [[InterfaceVectorSubroutine]]

ABSTRACT INTERFACE
  SUBROUTINE InterfaceScalarSubroutine(args, nargs, ans)
    IMPORT :: DFP, I4B
    REAL(DFP), INTENT(IN) :: args(:)
    !! input arguments
    INTEGER(I4B), INTENT(IN) :: nargs
    !! number of arguments in `args`
    REAL(DFP), INTENT(INOUT) :: ans
    !! output value
  END SUBROUTINE InterfaceScalarSubroutine
END INTERFACE

!----------------------------------------------------------------------------
!                                                   InterfaceVectorSubroutine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-20
! summary: Abstract interface of a subroutine that returns a real vector
!
! Defines the shape of a subroutine that reads a list of real arguments
! and stores a real vector in `ans`.
! Only the first `nargs` entries of `args` are meaningful.
! The subroutine writes `ans(1:tsize)` and sets `tsize`.
!
! Examples
!
! - [test 1](|base|BaseType/examples/InterfaceVectorSubroutine_test_1.F90)
!
! See also: [[InterfaceScalarSubroutine]], [[InterfaceMatrixSubroutine]]

ABSTRACT INTERFACE
  SUBROUTINE InterfaceVectorSubroutine(args, nargs, ans, tsize)
    IMPORT :: DFP, I4B
    REAL(DFP), INTENT(IN) :: args(:)
    !! input arguments
    INTEGER(I4B), INTENT(IN) :: nargs
    !! number of arguments in `args`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! output vector, the values are in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
  END SUBROUTINE InterfaceVectorSubroutine
END INTERFACE

!----------------------------------------------------------------------------
!                                                   InterfaceMatrixSubroutine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-20
! summary: Abstract interface of a subroutine that returns a real matrix
!
! Defines the shape of a subroutine that reads a list of real arguments
! and stores a real matrix in `ans`.
! Only the first `nargs` entries of `args` are meaningful.
! The subroutine writes `ans(1:nrow, 1:ncol)` and sets `nrow` and `ncol`.
!
! Examples
!
! - [test 1](|base|BaseType/examples/InterfaceMatrixSubroutine_test_1.F90)
!
! See also: [[InterfaceScalarSubroutine]], [[InterfaceVectorSubroutine]]

ABSTRACT INTERFACE
  SUBROUTINE InterfaceMatrixSubroutine(args, nargs, ans, nrow, ncol)
    IMPORT :: DFP, I4B
    REAL(DFP), INTENT(IN) :: args(:)
    !! input arguments
    INTEGER(I4B), INTENT(IN) :: nargs
    !! number of arguments in `args`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! output matrix, the values are in `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE InterfaceMatrixSubroutine
END INTERFACE

!----------------------------------------------------------------------------
!                                                              TypePreconOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-23
! summary: Options of the preconditioner of a linear solver
!
! Holds the integer codes that choose the side of the preconditioner and
! its algorithm.
! Use the parameter `TypePrecondOpt` to read them.
! For example, `TypePrecondOpt%ilu` selects the ILU preconditioner.
! The codes come from the `GlobalData` module.
!
! See also: [[SolverNameOpt_]]

TYPE :: PrecondOpt_
  INTEGER(I4B) :: NONE = NO_PRECONDITION
  !! no preconditioner
  INTEGER(I4B) :: left = LEFT_PRECONDITION
  !! precondition from the left
  INTEGER(I4B) :: right = RIGHT_PRECONDITION
  !! precondition from the right
  INTEGER(I4B) :: both = LEFT_RIGHT_PRECONDITION
  !! precondition from both sides
  INTEGER(I4B) :: jacobi = PRECOND_JACOBI
  !! Jacobi preconditioner
  INTEGER(I4B) :: ilu = PRECOND_ILU
  !! ILU preconditioner
  INTEGER(I4B) :: ssor = PRECOND_SSOR
  !! SSOR preconditioner
  INTEGER(I4B) :: hybrid = PRECOND_HYBRID
  !! hybrid preconditioner
  INTEGER(I4B) :: is = PRECOND_IS
  !! I+S preconditioner
  INTEGER(I4B) :: sainv = PRECOND_SAINV
  !! sparse approximate inverse preconditioner
  INTEGER(I4B) :: saamg = PRECOND_SAAMG
  !! smoothed aggregation algebraic multigrid preconditioner
  INTEGER(I4B) :: iluc = PRECOND_ILUC
  !! crout ILU preconditioner
  INTEGER(I4B) :: adds = PRECOND_ADDS
  !! additive Schwarz preconditioner
  INTEGER(I4B) :: ilutp = PRECOND_ILUTP
  !! ILUT preconditioner with pivoting
  INTEGER(I4B) :: ilud = PRECOND_ILUD
  !! ILUD preconditioner
  INTEGER(I4B) :: iludp = PRECOND_ILUDP
  !! ILUD preconditioner with pivoting
  INTEGER(I4B) :: ilu0 = PRECOND_ILU0
  !! ILU(0) preconditioner
  INTEGER(I4B) :: iluk = PRECOND_ILUK
  !! ILU(k) preconditioner
  INTEGER(I4B) :: ilut = PRECOND_ILUT
  !! ILUT preconditioner
  INTEGER(I4B) :: milu0 = PRECOND_MILU0
  !! modified ILU(0) preconditioner
END TYPE PrecondOpt_

TYPE(PrecondOpt_), PARAMETER :: TypePrecondOpt = PrecondOpt_()

!----------------------------------------------------------------------------
!                                                              TypePreconOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-23
! summary: Options of the convergence test of an iterative solver
!
! Holds the integer codes that choose the test for convergence of an
! iteration.
! Use the parameter `TypeConvergenceOpt` to read them.
! For example, `TypeConvergenceOpt%relative` selects a relative test.
! The codes come from the `GlobalData` module.
!
! See also: [[SolverNameOpt_]]

TYPE :: ConvergenceOpt_
  INTEGER(I4B) :: res = convergenceInRes
  !! test the residual
  INTEGER(I4B) :: sol = convergenceInSol
  !! test the solution
  INTEGER(I4B) :: both = convergenceInResSol
  !! test both the residual and the solution
  INTEGER(I4B) :: relative = relativeConvergence
  !! relative tolerance
  INTEGER(I4B) :: absolute = absoluteConvergence
  !! absolute tolerance
  INTEGER(I4B) :: normL1 = NormL1
  !! measure the error in the L1 norm
  INTEGER(I4B) :: normL2 = NormL2
  !! measure the error in the L2 norm
  INTEGER(I4B) :: normInfinity = NormInfinity
  !! measure the error in the infinity norm
END TYPE ConvergenceOpt_

TYPE(ConvergenceOpt_), PARAMETER :: TypeConvergenceOpt = ConvergenceOpt_()

!----------------------------------------------------------------------------
!                                                           SolverNameOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-23
! summary: Names of the linear solvers
!
! Holds the integer codes of the linear solvers of the LIS library.
! Use the parameter `TypeSolverNameOpt` to read them.
! For example, `TypeSolverNameOpt%gmres` is the code of GMRES.
! The component names are the solver names in lower case.
! Some solvers have two names with the same code.
! The codes come from the `GlobalData` module.
!
! See also: [[PrecondOpt_]], [[ConvergenceOpt_]]

TYPE SolverNameOpt_
  INTEGER(I4B) :: cg = LIS_CG
  !! code of the conjugate gradient solver
  INTEGER(I4B) :: bcg = LIS_BCG
  !! code of the bi-conjugate gradient (BiCG) solver
  INTEGER(I4B) :: bicg = LIS_BICG
  !! same code as `bcg`
  INTEGER(I4B) :: cgs = LIS_CGS
  !! code of the conjugate gradient squared (CGS) solver
  INTEGER(I4B) :: bcgstab = LIS_BCGSTAB
  !! code of the BiCGSTAB solver
  INTEGER(I4B) :: bicgstab = LIS_BICGSTAB
  !! same code as `bcgstab`
  INTEGER(I4B) :: bicgstabl = LIS_BICGSTABL
  !! code of the BiCGSTAB(l) solver
  INTEGER(I4B) :: gpbicg = LIS_GPBICG
  !! code of the GPBiCG solver
  INTEGER(I4B) :: tfqmr = LIS_TFQMR
  !! code of the TFQMR solver
  INTEGER(I4B) :: omn = LIS_OMN
  !! code of the Orthomin(m) solver
  INTEGER(I4B) :: fom = LIS_FOM
  !! same code as `omn`
  INTEGER(I4B) :: orthomin = LIS_ORTHOMIN
  !! same code as `omn`
  INTEGER(I4B) :: gmres = LIS_GMRES
  !! code of the GMRES(m) solver
  INTEGER(I4B) :: gmr = LIS_GMR
  !! same code as `gmres`
  INTEGER(I4B) :: jacobi = LIS_JACOBI
  !! code of the Jacobi solver
  INTEGER(I4B) :: gs = LIS_GS
  !! code of the Gauss-Seidel solver
  INTEGER(I4B) :: sor = LIS_SOR
  !! code of the successive over-relaxation (SOR) solver
  INTEGER(I4B) :: bicgsafe = LIS_BICGSAFE
  !! code of the BiCGSafe solver
  INTEGER(I4B) :: cr = LIS_CR
  !! code of the conjugate residual (CR) solver
  INTEGER(I4B) :: bicr = LIS_BICR
  !! code of the bi-conjugate residual (BiCR) solver
  INTEGER(I4B) :: crs = LIS_CRS
  !! code of the conjugate residual squared (CRS) solver
  INTEGER(I4B) :: bicrstab = LIS_BICRSTAB
  !! code of the BiCRSTAB solver
  INTEGER(I4B) :: gpbicr = LIS_GPBICR
  !! code of the GPBiCR solver
  INTEGER(I4B) :: bicrsafe = LIS_BICRSAFE
  !! code of the BiCRSafe solver
  INTEGER(I4B) :: fgmres = LIS_FGMRES
  !! code of the flexible GMRES (FGMRES) solver
  INTEGER(I4B) :: idrs = LIS_IDRS
  !! code of the IDR(s) solver
  INTEGER(I4B) :: idr1 = LIS_IDR1
  !! code of the IDR(1) solver
  INTEGER(I4B) :: minres = LIS_MINRES
  !! code of the MINRES solver
  INTEGER(I4B) :: cocg = LIS_COCG
  !! code of the COCG solver
  INTEGER(I4B) :: cocr = LIS_COCR
  !! code of the COCR solver
  INTEGER(I4B) :: cgnr = LIS_CGNR
  !! code of the CGNR solver
  INTEGER(I4B) :: cgn = LIS_CGN
  !! same code as `cgnr`
  INTEGER(I4B) :: dbcg = LIS_DBCG
  !! code of the DBCG solver
  INTEGER(I4B) :: dbicg = LIS_DBICG
  !! same code as `dbcg`
  INTEGER(I4B) :: dqgmres = LIS_DQGMRES
  !! code of the DQGMRES solver
  INTEGER(I4B) :: superlu = LIS_SUPERLU
  !! code of the SuperLU direct solver
END TYPE SolverNameOpt_

TYPE(SolverNameOpt_), PARAMETER :: TypeSolverNameOpt = SolverNameOpt_()

!----------------------------------------------------------------------------
!                                                            TypeElemNameOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-27
! summary: Names of the element shapes
!
! Holds the integer codes of the basic element shapes.
! Use the parameter `TypeElemNameOpt` to read them.
! For example, `TypeElemNameOpt%triangle` is the code of a triangle.
! The codes come from the `GlobalData` module.
!
! See also: [[PointNameOpt_]]

TYPE :: ElemNameOpt_
  INTEGER(I4B) :: point = Point
  !! point
  INTEGER(I4B) :: line = Line
  !! line
  INTEGER(I4B) :: triangle = Triangle
  !! triangle
  INTEGER(I4B) :: quadrangle = Quadrangle
  !! quadrangle
  INTEGER(I4B) :: tetrahedron = Tetrahedron
  !! tetrahedron
  INTEGER(I4B) :: hexahedron = Hexahedron
  !! hexahedron
  INTEGER(I4B) :: prism = Prism
  !! prism
  INTEGER(I4B) :: pyramid = Pyramid
  !! pyramid
END TYPE ElemNameOpt_

TYPE(ElemNameOpt_), PARAMETER :: TypeElemNameOpt = ElemNameOpt_()

!----------------------------------------------------------------------------
!                                                               PointNameOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Names of the point element types
!
! Holds the integer codes of the point elements.
! Use the parameter `TypePointNameOpt` to read them.
! For example, `TypePointNameOpt%point1` is the code of a one-node point.
! The codes come from the `GlobalData` module.

TYPE :: PointNameOpt_
  INTEGER(I4B) :: point = Point
  !! generic point element
  INTEGER(I4B) :: point1 = Point1
  !! point element with one node
END TYPE PointNameOpt_

TYPE(PointNameOpt_), PARAMETER :: TypePointNameOpt = PointNameOpt_()

!----------------------------------------------------------------------------
!                                                         LineNameOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Names of the line element types
!
! Holds the integer codes of the line elements.
! Use the parameter `TypeLineNameOpt` to read them.
! For example, `TypeLineNameOpt%line3` is the code of a three-node line.
! The number in a component name is the number of nodes.
! The codes come from the `GlobalData` module.

TYPE :: LineNameOpt_
  INTEGER(I4B) :: line = Line
  !! generic line element
  INTEGER(I4B) :: line2 = Line2
  !! line element with 2 nodes
  INTEGER(I4B) :: line3 = Line3
  !! line element with 3 nodes
  INTEGER(I4B) :: line4 = Line4
  !! line element with 4 nodes
  INTEGER(I4B) :: line5 = Line5
  !! line element with 5 nodes
  INTEGER(I4B) :: line6 = Line6
  !! line element with 6 nodes
  INTEGER(I4B) :: line7 = Line7
  !! line element with 7 nodes
  INTEGER(I4B) :: line8 = Line8
  !! line element with 8 nodes
  INTEGER(I4B) :: line9 = Line9
  !! line element with 9 nodes
  INTEGER(I4B) :: line10 = Line10
  !! line element with 10 nodes
  INTEGER(I4B) :: line11 = Line11
  !! line element with 11 nodes
END TYPE LineNameOpt_

TYPE(LineNameOpt_), PARAMETER :: TypeLineNameOpt = LineNameOpt_()

!----------------------------------------------------------------------------
!                                                         TriangleNameOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Names of the triangle element types
!
! Holds the integer codes of the triangle elements.
! Use the parameter `TypeTriangleNameOpt` to read them.
! For example, `TypeTriangleNameOpt%triangle6` is the code of a
! six-node triangle.
! The number in a component name is the number of nodes.
! The suffixes `a` and `b` mark two node layouts with the same number
! of nodes.
! The codes come from the `GlobalData` module.

TYPE :: TriangleNameOpt_
  INTEGER(I4B) :: triangle = Triangle
  !! generic triangle element
  INTEGER(I4B) :: triangle3 = Triangle3
  !! triangle element with 3 nodes
  INTEGER(I4B) :: triangle6 = Triangle6
  !! triangle element with 6 nodes
  INTEGER(I4B) :: triangle9 = Triangle9
  !! triangle element with 9 nodes
  INTEGER(I4B) :: triangle10 = Triangle10
  !! triangle element with 10 nodes
  INTEGER(I4B) :: triangle12 = Triangle12
  !! triangle element with 12 nodes
  INTEGER(I4B) :: triangle15 = Triangle15
  !! triangle element with 15 nodes
  INTEGER(I4B) :: triangle15a = Triangle15a
  !! triangle element with 15 nodes, layout a
  INTEGER(I4B) :: triangle15b = Triangle15b
  !! triangle element with 15 nodes, layout b
  INTEGER(I4B) :: triangle18 = Triangle18
  !! triangle element with 18 nodes
  INTEGER(I4B) :: triangle21 = Triangle21
  !! triangle element with 21 nodes
  INTEGER(I4B) :: triangle21a = Triangle21a
  !! triangle element with 21 nodes, layout a
  INTEGER(I4B) :: triangle21b = Triangle21b
  !! triangle element with 21 nodes, layout b
  INTEGER(I4B) :: triangle24 = Triangle24
  !! triangle element with 24 nodes
  INTEGER(I4B) :: triangle27 = Triangle27
  !! triangle element with 27 nodes
  INTEGER(I4B) :: triangle28 = Triangle28
  !! triangle element with 28 nodes
  INTEGER(I4B) :: triangle30 = Triangle30
  !! triangle element with 30 nodes
  INTEGER(I4B) :: triangle36 = Triangle36
  !! triangle element with 36 nodes
  INTEGER(I4B) :: triangle45 = Triangle45
  !! triangle element with 45 nodes
  INTEGER(I4B) :: triangle55 = Triangle55
  !! triangle element with 55 nodes
  INTEGER(I4B) :: triangle66 = Triangle66
  !! triangle element with 66 nodes
END TYPE TriangleNameOpt_

TYPE(TriangleNameOpt_), PARAMETER :: TypeTriangleNameOpt = TriangleNameOpt_()

!----------------------------------------------------------------------------
!                                                         QuadrangleNameOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Names of the quadrangle element types
!
! Holds the integer codes of the quadrangle elements.
! Use the parameter `TypeQuadrangleNameOpt` to read them.
! For example, `TypeQuadrangleNameOpt%quadrangle8` is the code of an
! eight-node quadrangle.
! The number in a component name is the number of nodes.
! The suffixes `a` and `b` mark two node layouts with the same number
! of nodes.
! The codes come from the `GlobalData` module.

TYPE :: QuadrangleNameOpt_
  INTEGER(I4B) :: quadrangle = Quadrangle
  !! generic quadrangle element
  INTEGER(I4B) :: quadrangle4 = Quadrangle4
  !! quadrangle element with 4 nodes
  INTEGER(I4B) :: quadrangle8 = Quadrangle8
  !! quadrangle element with 8 nodes
  INTEGER(I4B) :: quadrangle9 = Quadrangle9
  !! quadrangle element with 9 nodes
  INTEGER(I4B) :: quadrangle16 = Quadrangle16
  !! quadrangle element with 16 nodes
  INTEGER(I4B) :: quadrangle16a = Quadrangle16a
  !! quadrangle element with 16 nodes, layout a
  INTEGER(I4B) :: quadrangle16b = Quadrangle16b
  !! quadrangle element with 16 nodes, layout b
  INTEGER(I4B) :: quadrangle20 = Quadrangle20
  !! quadrangle element with 20 nodes
  INTEGER(I4B) :: quadrangle24 = Quadrangle24
  !! quadrangle element with 24 nodes
  INTEGER(I4B) :: quadrangle25 = Quadrangle25
  !! quadrangle element with 25 nodes
  INTEGER(I4B) :: quadrangle28 = Quadrangle28
  !! quadrangle element with 28 nodes
  INTEGER(I4B) :: quadrangle32 = Quadrangle32
  !! quadrangle element with 32 nodes
  INTEGER(I4B) :: quadrangle36 = Quadrangle36
  !! quadrangle element with 36 nodes
  INTEGER(I4B) :: quadrangle36a = Quadrangle36a
  !! quadrangle element with 36 nodes, layout a
  INTEGER(I4B) :: quadrangle36b = Quadrangle36b
  !! quadrangle element with 36 nodes, layout b
  INTEGER(I4B) :: quadrangle40 = Quadrangle40
  !! quadrangle element with 40 nodes
  INTEGER(I4B) :: quadrangle49 = Quadrangle49
  !! quadrangle element with 49 nodes
  INTEGER(I4B) :: quadrangle64 = Quadrangle64
  !! quadrangle element with 64 nodes
  INTEGER(I4B) :: quadrangle81 = Quadrangle81
  !! quadrangle element with 81 nodes
  INTEGER(I4B) :: quadrangle100 = Quadrangle100
  !! quadrangle element with 100 nodes
  INTEGER(I4B) :: quadrangle121 = Quadrangle121
  !! quadrangle element with 121 nodes
END TYPE QuadrangleNameOpt_

TYPE(QuadrangleNameOpt_), PARAMETER :: TypeQuadrangleNameOpt = &
                                       QuadrangleNameOpt_()

!----------------------------------------------------------------------------
!                                                         TetrahedronNameOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Names of the tetrahedron element types
!
! Holds the integer codes of the tetrahedron elements.
! Use the parameter `TypeTetrahedronNameOpt` to read them.
! For example, `TypeTetrahedronNameOpt%tetrahedron10` is the code of a
! ten-node tetrahedron.
! The number in a component name is the number of nodes.
! The codes come from the `GlobalData` module.

TYPE :: TetrahedronNameOpt_
  INTEGER(I4B) :: tetrahedron = Tetrahedron
  !! generic tetrahedron element
  INTEGER(I4B) :: tetrahedron4 = Tetrahedron4
  !! tetrahedron element with 4 nodes
  INTEGER(I4B) :: tetrahedron10 = Tetrahedron10
  !! tetrahedron element with 10 nodes
  INTEGER(I4B) :: tetrahedron20 = Tetrahedron20
  !! tetrahedron element with 20 nodes
  INTEGER(I4B) :: tetrahedron35 = Tetrahedron35
  !! tetrahedron element with 35 nodes
  INTEGER(I4B) :: tetrahedron56 = Tetrahedron56
  !! tetrahedron element with 56 nodes
END TYPE TetrahedronNameOpt_

TYPE(TetrahedronNameOpt_), PARAMETER :: TypeTetrahedronNameOpt = &
                                        TetrahedronNameOpt_()

!----------------------------------------------------------------------------
!                                                         HexahedronNameOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Names of the hexahedron element types
!
! Holds the integer codes of the hexahedron elements.
! Use the parameter `TypeHexahedronNameOpt` to read them.
! For example, `TypeHexahedronNameOpt%hexahedron27` is the code of a
! 27-node hexahedron.
! The number in a component name is the number of nodes.
! The codes come from the `GlobalData` module.

TYPE :: HexahedronNameOpt_
  INTEGER(I4B) :: hexahedron = Hexahedron
  !! generic hexahedron element
  INTEGER(I4B) :: hexahedron8 = Hexahedron8
  !! hexahedron element with 8 nodes
  INTEGER(I4B) :: hexahedron20 = Hexahedron20
  !! hexahedron element with 20 nodes
  INTEGER(I4B) :: hexahedron27 = Hexahedron27
  !! hexahedron element with 27 nodes
  INTEGER(I4B) :: hexahedron64 = Hexahedron64
  !! hexahedron element with 64 nodes
  INTEGER(I4B) :: hexahedron125 = Hexahedron125
  !! hexahedron element with 125 nodes
END TYPE HexahedronNameOpt_

TYPE(HexahedronNameOpt_), PARAMETER :: TypeHexahedronNameOpt = &
                                       HexahedronNameOpt_()

!----------------------------------------------------------------------------
!                                                         PrismNameOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Names of the prism element types
!
! Holds the integer codes of the prism elements.
! Use the parameter `TypePrismNameOpt` to read them.
! For example, `TypePrismNameOpt%prism6` is the code of a six-node prism.
! The number in a component name is the number of nodes.
! The codes come from the `GlobalData` module.

TYPE :: PrismNameOpt_
  INTEGER(I4B) :: prism = Prism
  !! generic prism element
  INTEGER(I4B) :: prism6 = Prism6
  !! prism element with 6 nodes
  INTEGER(I4B) :: prism15 = Prism15
  !! prism element with 15 nodes
  INTEGER(I4B) :: prism18 = Prism18
  !! prism element with 18 nodes
END TYPE PrismNameOpt_

TYPE(PrismNameOpt_), PARAMETER :: TypePrismNameOpt = PrismNameOpt_()

!----------------------------------------------------------------------------
!                                                         PyramidNameOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-08
! summary: Names of the pyramid element types
!
! Holds the integer codes of the pyramid elements.
! Use the parameter `TypePyramidNameOpt` to read them.
! For example, `TypePyramidNameOpt%pyramid5` is the code of a five-node
! pyramid.
! The number in a component name is the number of nodes.
! The codes come from the `GlobalData` module.

TYPE :: PyramidNameOpt_
  INTEGER(I4B) :: pyramid = Pyramid
  !! generic pyramid element
  INTEGER(I4B) :: pyramid5 = Pyramid5
  !! pyramid element with 5 nodes
  INTEGER(I4B) :: pyramid13 = Pyramid13
  !! pyramid element with 13 nodes
  INTEGER(I4B) :: pyramid14 = Pyramid14
  !! pyramid element with 14 nodes
END TYPE PyramidNameOpt_

TYPE(PyramidNameOpt_), PARAMETER :: TypePyramidNameOpt = PyramidNameOpt_()

!----------------------------------------------------------------------------
!                                                          TypePolynomialOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-27
! summary: Names of the polynomial families
!
! Holds the integer codes of the polynomial families.
! Use the parameter `TypePolynomialOpt` to read them.
! For example, `TypePolynomialOpt%legendre` is the code of the Legendre
! polynomials.
! The component `default` is the family used when the caller gives none.
! It equals `monomial`.
! The codes come from the `GlobalData` module.

TYPE :: PolynomialOpt_
  INTEGER(I4B) :: monomial = Monomial
  !! monomial basis
  INTEGER(I4B) :: lagrange = LagrangePolynomial
  !! Lagrange polynomials
  INTEGER(I4B) :: serendipity = SerendipityPolynomial
  !! serendipity polynomials
  INTEGER(I4B) :: hierarchical = HierarchicalPolynomial
  !! hierarchical polynomials
  INTEGER(I4B) :: orthogonal = OrthogonalPolynomial
  !! orthogonal polynomials
  INTEGER(I4B) :: jacobi = JacobiPolynomial
  !! Jacobi polynomials
  INTEGER(I4B) :: legendre = LegendrePolynomial
  !! Legendre polynomials
  INTEGER(I4B) :: chebyshev = ChebyshevPolynomial
  !! Chebyshev polynomials
  INTEGER(I4B) :: lobatto = LobattoPolynomial
  !! Lobatto polynomials
  INTEGER(I4B) :: unscaledLobatto = UnscaledLobattoPolynomial
  !! Lobatto polynomials without scaling
  INTEGER(I4B) :: hermit = HermitPolynomial
  !! Hermite polynomials
  INTEGER(I4B) :: ultraspherical = UltrasphericalPolynomial
  !! ultraspherical polynomials
  INTEGER(I4B) :: default = Monomial
  !! default family, `monomial`
END TYPE PolynomialOpt_

TYPE(PolynomialOpt_), PARAMETER :: TypePolynomialOpt = PolynomialOpt_()

!----------------------------------------------------------------------------
!                                                         TypeQuadratureOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-27
! summary: Names of the quadrature and interpolation point types
!
! Holds the integer codes of the families of quadrature points.
! The same codes name the families of interpolation points.
! Use the parameters `TypeQuadratureOpt` or `TypeInterpolationOpt` to
! read them.
! For example, `TypeQuadratureOpt%GaussLegendre` is the code of the
! Gauss-Legendre points.
! The component `default` is the family used when the caller gives none.
! It equals `GaussLegendre`.
! The codes come from the `GlobalData` module.
!
! @note
! The components `ChenBabuska`, `Hesthaven` and `Feket` are for triangle
! nodes. The components `BlythPozLegendre`, `BlythPozChebyshev`,
! `IsaacLegendre` and `IsaacChebyshev` are for triangle and tetrahedron
! nodes.
! @endnote
!
! Examples
!
! - [test 1](|base|BaseType/examples/TypeQuadratureOpt_test_1.F90)

TYPE :: QuadratureOpt_
  INTEGER(I4B) :: Equidistance = EquidistanceQP
  !! equally spaced points
  INTEGER(I4B) :: Gauss = GaussQP
  !! Gauss points
  INTEGER(I4B) :: GaussLegendre = GaussLegendreQP
  !! Gauss-Legendre points
  INTEGER(I4B) :: GaussLegendreLobatto = GaussLegendreLobattoQP
  !! Gauss-Legendre-Lobatto points
  INTEGER(I4B) :: GaussLegendreRadau = GaussLegendreRadau
  !! Gauss-Legendre-Radau points
  INTEGER(I4B) :: GaussLegendreRadauLeft = GaussLegendreRadauLeft
  !! Gauss-Legendre-Radau points, left end included
  INTEGER(I4B) :: GaussLegendreRadauRight = GaussLegendreRadauRight
  !! Gauss-Legendre-Radau points, right end included
  INTEGER(I4B) :: GaussRadau = GaussRadauQP
  !! Gauss-Radau points
  INTEGER(I4B) :: GaussRadauLeft = GaussRadauLeftQP
  !! Gauss-Radau points, left end included
  INTEGER(I4B) :: GaussRadauRight = GaussRadauRightQP
  !! Gauss-Radau points, right end included
  INTEGER(I4B) :: GaussLobatto = GaussLobattoQP
  !! Gauss-Lobatto points
  INTEGER(I4B) :: GaussChebyshev = GaussChebyshevQP
  !! Gauss-Chebyshev points
  INTEGER(I4B) :: GaussChebyshevLobatto = GaussChebyshevLobattoQP
  !! Gauss-Chebyshev-Lobatto points
  INTEGER(I4B) :: GaussChebyshevRadau = GaussChebyshevRadau
  !! Gauss-Chebyshev-Radau points
  INTEGER(I4B) :: GaussChebyshevRadauLeft = GaussChebyshevRadauLeft
  !! Gauss-Chebyshev-Radau points, left end included
  INTEGER(I4B) :: GaussChebyshevRadauRight = GaussChebyshevRadauRight
  !! Gauss-Chebyshev-Radau points, right end included
  INTEGER(I4B) :: GaussJacobi = GaussJacobiQP
  !! Gauss-Jacobi points
  INTEGER(I4B) :: GaussJacobiLobatto = GaussJacobiLobattoQP
  !! Gauss-Jacobi-Lobatto points
  INTEGER(I4B) :: GaussJacobiRadau = GaussJacobiRadau
  !! Gauss-Jacobi-Radau points
  INTEGER(I4B) :: GaussJacobiRadauLeft = GaussJacobiRadauLeft
  !! Gauss-Jacobi-Radau points, left end included
  INTEGER(I4B) :: GaussJacobiRadauRight = GaussJacobiRadauRight
  !! Gauss-Jacobi-Radau points, right end included
  INTEGER(I4B) :: GaussUltraSpherical = GaussUltraSphericalQP
  !! Gauss-ultraspherical points
  INTEGER(I4B) :: GaussUltraSphericalLobatto = GaussUltraSphericalLobattoQP
  !! Gauss-ultraspherical-Lobatto points
  INTEGER(I4B) :: GaussUltraSphericalRadau = GaussUltraSphericalRadau
  !! Gauss-ultraspherical-Radau points
  INTEGER(I4B) :: GaussUltraSphericalRadauLeft = GaussUltraSphericalRadauLeft
  !! Gauss-ultraspherical-Radau points, left end included
  INTEGER(I4B) :: GaussUltraSphericalRadauRight = &
                  GaussUltraSphericalRadauRight
  !! Gauss-ultraspherical-Radau points, right end included
  INTEGER(I4B) :: ChenBabuska = ChenBabuskaQP
  !! Chen-Babuska points, for triangles
  INTEGER(I4B) :: Hesthaven = HesthavenQP
  !! Hesthaven points, for triangles
  INTEGER(I4B) :: Feket = FeketQP
  !! Fekete points, for triangles
  INTEGER(I4B) :: BlythPozLegendre = BlythPozLegendreQP
  !! Blyth-Pozrikidis points from Legendre-Lobatto points,
  !! for triangles and tetrahedra
  INTEGER(I4B) :: BlythPozChebyshev = BlythPozChebyshevQP
  !! Blyth-Pozrikidis points from Chebyshev-Lobatto points,
  !! for triangles and tetrahedra
  INTEGER(I4B) :: IsaacLegendre = IsaacLegendreQP
  !! Isaac recursive points from Legendre-Lobatto points,
  !! for triangles and tetrahedra
  INTEGER(I4B) :: IsaacChebyshev = IsaacChebyshevQP
  !! Isaac recursive points from Chebyshev-Lobatto points,
  !! for triangles and tetrahedra
  INTEGER(I4B) :: Center = CenterQP
  !! the center point
  INTEGER(I4B) :: default = GaussLegendreQP
  !! default family, `GaussLegendre`
END TYPE QuadratureOpt_

TYPE(QuadratureOpt_), PARAMETER :: TypeQuadratureOpt = QuadratureOpt_()
TYPE(QuadratureOpt_), PARAMETER :: TypeInterpolationOpt = QuadratureOpt_()

!----------------------------------------------------------------------------
!                                                           TypeFeVariableOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-11
! summary: Options of the finite element variable
!
! Holds the integer codes that describe a finite element variable.
! Use the parameter `TypeFEVariableOpt` to read them.
! For example, `TypeFEVariableOpt%vector` is the code of a vector
! variable.
! The codes fall into three groups.
!
! 1. The rank: `scalar`, `vector` and `matrix`.
! 2. The storage: `nodal` and `quadrature`.
! 3. The dependence: `constant`, `space`, `time`, `spacetime`,
!    `solutionDependent` and `randomSpace`.
!
! The other components are sizes.
! The codes come from the `GlobalData` module.

TYPE :: FEVariableOpt_
  INTEGER(I4B) :: scalar = scalar
  !! rank code of a scalar variable
  INTEGER(I4B) :: vector = vector
  !! rank code of a vector variable
  INTEGER(I4B) :: matrix = matrix
  !! rank code of a matrix variable
  INTEGER(I4B) :: nodal = nodal
  !! storage code, values at the nodes
  INTEGER(i4b) :: quadrature = quadrature
  !! storage code, values at the quadrature points
  INTEGER(I4B) :: constant = constant
  !! the variable is constant
  INTEGER(I4B) :: space = space
  !! the variable depends on space
  INTEGER(I4B) :: time = time
  !! the variable depends on time
  INTEGER(I4B) :: spacetime = spacetime
  !! the variable depends on space and time
  INTEGER(I4B) :: solutionDependent = solutionDependent
  !! the variable depends on the solution
  INTEGER(I4B) :: randomSpace = randomSpace
  !! the variable is random in space
  INTEGER(I4B) :: maxRank = MAX_RANK_FEVARIABLE
  !! largest number of dimensions of the values, 6
  INTEGER(I4B) :: capacityExpandFactor = 1
  !! factor that scales the capacity of the value array, default 1
  INTEGER(I4B) :: defaultVectorSize = 3
  !! default size of a vector value, 3
  INTEGER(I4B) :: defaultMatrixSize = 3
  !! default number of rows and columns of a matrix value, 3
END TYPE FEVariableOpt_

TYPE(FEVariableOpt_), PARAMETER :: TypeFEVariableOpt = FEVariableOpt_()

!----------------------------------------------------------------------------
!                                                             UserFunctionOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary: Limits, default sizes and engine codes of user functions
!
! Holds the limits, default sizes and engine codes of the user function
! classes.
! Use the parameter `TypeUserFunctionOpt` to read them.
! For example, `TypeUserFunctionOpt%luaEngine` is the code of the Lua
! engine.
!
! The macros `USER_FUNCTION_MAX_LEN`, `USER_FUNCTION_MAX_VAR_LEN`,
! `USER_FUNCTION_MAX_VEC_VAL` and `USER_FUNCTION_MAX_MAT_VAL` set the
! four limits at compile time.
! Without them, the limits are 1024, 16, 16 and 16.

TYPE :: UserFunctionOpt_
#ifdef USER_FUNCTION_MAX_LEN
  INTEGER(I4B) :: maxlen = USER_FUNCTION_MAX_LEN
  !! maximum length of function string
#else
  INTEGER(I4B) :: maxlen = 1024
  !! maximum length of function string
#endif

#ifdef USER_FUNCTION_MAX_VAR_LEN
  INTEGER(I4B) :: maxVarLen = USER_FUNCTION_MAX_VAR_LEN
  !! max length of variable name in user function
#else
  INTEGER(I4B) :: maxVarLen = 16
  !! max length of variable name in user function
#endif

#ifdef USER_FUNCTION_MAX_VEC_VAL
  INTEGER(I4B) :: maxVectorValue = USER_FUNCTION_MAX_VEC_VAL
  !! maximum size of vector returned by user function
#else
  INTEGER(I4B) :: maxVectorValue = 16
  !! maximum size of vector returned by user function
#endif

#ifdef USER_FUNCTION_MAX_MAT_VAL
  INTEGER(I4B) :: maxMatrixValue = USER_FUNCTION_MAX_MAT_VAL
  !! maximum size of matrix returned by user function
  !! this denotes both upper bound for rows and columns
#else
  INTEGER(I4B) :: maxMatrixValue = 16
  !! maximum size of matrix returned by user function
  !! this denotes both upper bound for rows and columns
#endif

  INTEGER(I4B) :: constFuncArgs = 0
  !! default number of arguments for constant functions
  INTEGER(I4B) :: spaceFuncArgs = 3
  !! default number of arguments for space functions
  INTEGER(I4B) :: timeFuncArgs = 1
  !! default number of arguments for time functions
  INTEGER(I4B) :: spaceTimeFuncArgs = 4
  !! default number of arguments for space-time functions
  INTEGER(I4B) :: scalarFuncNumReturns = 1
  !! default number of return values for scalar functions
  INTEGER(I4B) :: vectorFuncNumReturns = 3
  !! default number of return values for vector functions
  INTEGER(I4B) :: matrixFuncNumReturns = 9
  !! default number of return values for matrix functions
  INTEGER(I4B) :: constEngine = 1
  !! the user function is constant
  INTEGER(I4B) :: externalEngine = 2
  !! procedure pointers define the user function
  INTEGER(I4B) :: specialFuncEngine = 3
  !! special functions define the user function
  INTEGER(I4B) :: luaEngine = 4
  !! a Lua script defines the user function
  INTEGER(I4B) :: equationParserEngine = 5
  !! an equation parser defines the user function
  INTEGER(I4B) :: symEngineEngine = 6
  !! SymEngine defines the user function
END TYPE UserFunctionOpt_

TYPE(UserFunctionOpt_), PARAMETER :: TypeUserFunctionOpt = UserFunctionOpt_()

!----------------------------------------------------------------------------
!                                                                    FileOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Keyword values for file `OPEN`, `INQUIRE` and `CLOSE`
!
! Holds the character values used in the specifiers of `OPEN`,
! `INQUIRE` and `CLOSE` statements.
! It also holds a few limits and single characters.
! Use the parameter `TypeFileOpt` to read them.
! For example, `TypeFileOpt%readwrite` is `"READWRITE"`.
!
! Examples
!
! - [test 1](|base|BaseType/examples/TypeFileOpt_test_1.F90)

TYPE :: FileOpt_
  ! values for the status specifier
  CHARACTER(3) :: new = "NEW"
  !! the file must not exist
  CHARACTER(3) :: old = "OLD"
  !! the file must exist
  CHARACTER(7) :: replace = "REPLACE"
  !! replace the file if it exists, otherwise create it
  CHARACTER(7) :: scratch = "SCRATCH"
  !! temporary file that disappears on close
  CHARACTER(7) :: unknown = "UNKNOWN"
  !! processor dependent status

  ! values for the access specifier
  CHARACTER(10) :: sequential = "SEQUENTIAL"
  !! sequential access
  CHARACTER(6) :: direct = "DIRECT"
  !! direct access
  CHARACTER(6) :: stream = "STREAM"
  !! stream access

  ! values for the form specifier
  CHARACTER(9) :: formatted = "FORMATTED"
  !! file is txt file
  CHARACTER(11) :: unformatted = "UNFORMATTED"
  !! file is a binary file

  ! values for the position specifier
  CHARACTER(6) :: REWIND = "REWIND"
  !! position at the start of the file
  CHARACTER(6) :: append = "APPEND"
  !! position at the end of the file
  CHARACTER(4) :: asis = "ASIS"
  !! keep the position unchanged

  ! values for the action specifier
  CHARACTER(4) :: READ = "READ"
  !! open file with read access
  CHARACTER(5) :: WRITE = "WRITE"
  !! open file with write access
  CHARACTER(9) :: readwrite = "READWRITE"
  !! open file with read and write access

  ! values for the pad specifier
  CHARACTER(3) :: yes = "YES"
  !! pad formatted input records with blanks
  CHARACTER(2) :: no = "NO"
  !! do not pad formatted input records

  ! values for the status specifier of CLOSE, and limits
  CHARACTER(4) :: keep = "KEEP"
  !! keep the file after closing it
  CHARACTER(6) :: delete = "DELETE"
  !! delete the file after closing it
  INTEGER(I4B) :: maxStrLen = 256
  !! default length of a string, 256
  INTEGER(I4B) :: fortranLineLen = 160
  !! this used when we generate docs from fortran source code

  ! single characters
  CHARACTER(1) :: slash = CHAR_SLASH
  !! the slash character
  CHARACTER(1) :: hash = "#"
  !! the hash character
  CHARACTER(1) :: comma = ","
  !! the comma character
  CHARACTER(1) :: lf = CHAR_LF
  !! the line feed character
  CHARACTER(1) :: space = " "
  !! the blank character

END TYPE FileOpt_

TYPE(FileOpt_), PARAMETER :: TypeFileOpt = FileOpt_()

!----------------------------------------------------------------------------
!                                                                   FFTOpt_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Options of the fast Fourier transforms in `FFT_Method`
!
! Holds the integer codes that choose the scaling of a transform.
! Use the parameter `TypeFFTOpt` to read them.
! For example, `TypeFFTOpt%ortho` scales both directions by `1/SQRT(N)`.
! Here `N` is the total number of points of the transform.
!
! The three codes have the same meaning as the `norm` argument of NumPy.
!
! - `backward` scales only the inverse transform, by `1/N`.
! - `ortho` scales both transforms by `1/SQRT(N)`.
! - `forward` scales only the forward transform, by `1/N`.
!
! The codes `type1` to `type4` choose the type of a cosine or sine
! transform, as in `DCT(x, dctType=TypeFFTOpt%type2)`.
! Their values are the numbers 1 to 4.
!
! The codes `fft`, `ifft`, `rfft` and `irfft` choose the transform of
! an `FFTPlan_`.
! The codes `estimate`, `measure` and `patient` choose how long FFTW
! searches for a fast plan.

TYPE :: FFTOpt_
  INTEGER(I4B) :: backward = 1
  !! scale the inverse transform by `1/N`; the default
  INTEGER(I4B) :: ortho = 2
  !! scale both transforms by `1/SQRT(N)`
  INTEGER(I4B) :: forward = 3
  !! scale the forward transform by `1/N`
  INTEGER(I4B) :: type1 = 1
  !! type I of a cosine or sine transform
  INTEGER(I4B) :: type2 = 2
  !! type II of a cosine or sine transform; the default
  INTEGER(I4B) :: type3 = 3
  !! type III of a cosine or sine transform
  INTEGER(I4B) :: type4 = 4
  !! type IV of a cosine or sine transform
  INTEGER(I4B) :: fft = 11
  !! forward complex transform, as `FFT`
  INTEGER(I4B) :: ifft = 12
  !! inverse complex transform, as `IFFT`
  INTEGER(I4B) :: rfft = 13
  !! real data to half spectrum, as `RFFT`
  INTEGER(I4B) :: irfft = 14
  !! half spectrum to real data, as `IRFFT`
  INTEGER(I4B) :: estimate = 21
  !! make a plan at once from a guess; the default
  INTEGER(I4B) :: measure = 22
  !! time several plans and keep the fastest
  INTEGER(I4B) :: patient = 23
  !! time more plans than `measure`; slower to make, faster to run
END TYPE FFTOpt_

TYPE(FFTOpt_), PARAMETER :: TypeFFTOpt = FFTOpt_()

!----------------------------------------------------------------------------
!                                                                   FFTPlan_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: A reusable FFTW plan of `FFT_Method`
!
! A plan tells FFTW how to compute one transform of one shape.
! Making a plan costs much more than running it.
! This type keeps a plan, so a loop can run the same transform many
! times.
!
! 1. `Initiate` makes the plan for a shape and a transform.
! 2. `Execute` runs it on the data of the caller.
! 3. `DEALLOCATE` frees the plan.
!
! The plan owns work arrays of double precision.
! `Execute` copies the data in and the result out.
!
! @warning
! Do not copy an `FFTPlan_` with `=`.
! Both copies would share one FFTW plan, and `DEALLOCATE` frees it twice.
! @endwarning
!
! @note
! A plan has one set of work arrays.
! So two threads must not run the same plan at the same time.
! Make one plan for each thread.
! @endnote

TYPE :: FFTPlan_
  TYPE(C_PTR) :: plan = C_NULL_PTR
  !! the FFTW plan
  INTEGER(I4B) :: RANK = 0
  !! rank of the transform, 1 to 3; zero before `Initiate`
  INTEGER(I4B) :: dims(3) = 0
  !! shape of the transform; for `rfft` and `irfft` the real shape
  INTEGER(I4B) :: transform = 0
  !! a code of `TypeFFTOpt`: `fft`, `ifft`, `rfft` or `irfft`
  INTEGER(I4B) :: scale = 1
  !! a code of `TypeFFTOpt`: `backward`, `ortho` or `forward`
  INTEGER(I4B) :: planner = 21
  !! a code of `TypeFFTOpt`: `estimate`, `measure` or `patient`
  COMPLEX(C_DOUBLE_COMPLEX), ALLOCATABLE :: cin(:)
  !! complex input of `fft`, `ifft` and `irfft`
  COMPLEX(C_DOUBLE_COMPLEX), ALLOCATABLE :: cout(:)
  !! complex output of `fft`, `ifft` and `rfft`
  REAL(C_DOUBLE), ALLOCATABLE :: rin(:)
  !! real input of `rfft`
  REAL(C_DOUBLE), ALLOCATABLE :: rout(:)
  !! real output of `irfft`
END TYPE FFTPlan_

!----------------------------------------------------------------------------
!                                                         InteriorPenaltyOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Options of the interior penalty method
!
! Holds the integer codes of the interior penalty methods and of the
! penalty methods.
! `TypeInteriorPenaltyOpt` is a constant instance with default values.
!
! The module `InteriorPenaltyUtility` converts a name to its code.
! It also computes the penalty parameter on a face.
!
! See also: [[MethodNameToInteger]], [[PenaltyNameToInteger]]

TYPE :: InteriorPenaltyOpt_
  INTEGER(I4B) :: unknownMethod = 0
  !! code of an unknown option
  INTEGER(I4B) :: sipgMethod = 1
  !! symmetric interior penalty, epsilon = -1
  INTEGER(I4B) :: iipgMethod = 2
  !! incomplete interior penalty, epsilon = 0
  INTEGER(I4B) :: nipgMethod = 3
  !! nonsymmetric interior penalty, epsilon = 1
  INTEGER(I4B) :: elementMeasurePenalty = 1
  !! penalty from the trace inequality and the measure of the cell
  INTEGER(I4B) :: meshSizeOrderPenalty = 2
  !! penalty factor * k * order**2 / h
  INTEGER(I4B) :: classicalPenalty = 3
  !! penalty factor / h
END TYPE InteriorPenaltyOpt_

TYPE(InteriorPenaltyOpt_), PARAMETER :: TypeInteriorPenaltyOpt = &
                                        InteriorPenaltyOpt_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE BaseType
