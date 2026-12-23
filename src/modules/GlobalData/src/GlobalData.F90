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
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Global constants of EASIFEM: kinds, formats, limits, names
!
! This module holds named constants shared by all EASIFEM libraries.
! It has no procedures. The constants fall into these groups.
!
! 1. Input and output units, and the byte order.
! 2. Kind parameters for reals, integers and logicals.
! 3. Format strings and field widths for printing numbers.
! 4. Largest, smallest and zero values of each kind.
! 5. Memory size of each kind in bits and bytes.
! 6. Mathematical constants and identity matrices.
! 7. Integer codes for polynomials, quadrature, interpolation points
!    and element shapes.
! 8. Integer codes for tensors, stress, strain and Voigt forms.
! 9. Integer codes for linear solvers, preconditioners and engines.
! 10. Integer codes for boundary conditions and field types.
! 11. Character constants.
!
! The preprocessor flags `USE_Real64` and `USE_Int64` select the default
! kinds. Without `USE_Real64`, `DFP` is single precision. Without
! `USE_Int64`, `I4B` is a 32-bit integer. The flags `USE_Real128` and
! `USE_Int128` add the 128-bit kinds.
!
! @warning
! The CMake build does not define `USE_Real128` or `USE_Int128` yet.
! `REAL128` is then the kind of `REAL64`, and `INT128` does not exist.
! @endwarning
!
! @note
! `stderr` equals `ERROR_UNIT`. Error messages written to `stderr` go
! to standard error, so `2>` can separate them from standard output.
! @endnote
!
! Examples
!
! - [test 1](|base|GlobalData/examples/Units_test_1.F90)
!   input and output units
! - [test 1](|base|GlobalData/examples/Kinds_test_1.F90)
!   kind parameters
! - [test 1](|base|GlobalData/examples/FormatParameters_test_1.F90)
!   format parameters
! - [test 1](|base|GlobalData/examples/MathConstants_test_1.F90)
!   mathematical constants
! - [test 2](|base|GlobalData/examples/MathConstants_test_2.F90)
!   accuracy of pi
! - [test 1](|base|GlobalData/examples/ElementNames_test_1.F90)
!   element names
! - [test 1](|base|GlobalData/examples/PolynomialNames_test_1.F90)
!   polynomial names
! - [test 2](|base|GlobalData/examples/PolynomialNames_test_2.F90)
!   triangle node codes
! - [test 3](|base|GlobalData/examples/PolynomialNames_test_3.F90)
!   Lagrange interpolation point names
! - [test 1](|base|GlobalData/examples/SpellingAliases_test_1.F90)
!   correct spellings and old aliases
! - [test 1](|base|GlobalData/examples/VoigtForm_test_1.F90)
!   Voigt forms

MODULE GlobalData
USE ISO_FORTRAN_ENV, ONLY: INPUT_UNIT
USE ISO_FORTRAN_ENV, ONLY: OUTPUT_UNIT
USE ISO_FORTRAN_ENV, ONLY: ERROR_UNIT
IMPLICIT NONE
PUBLIC

#include "./ElementNames.txt"

SAVE
! Input and output units, and byte order
INTEGER, PARAMETER :: stdin = INPUT_UNIT
!! Unit of standard input
INTEGER, PARAMETER :: stdout = OUTPUT_UNIT
!! Unit of standard output
INTEGER, PARAMETER :: stderr = ERROR_UNIT
!! Unit of standard error, used for error messages
INTEGER, PARAMETER :: endianL = 1
!! Code for little-endian byte order
INTEGER, PARAMETER :: endianB = 0
!! Code for big-endian byte order
INTEGER :: endian = endianL
!! Byte order in use. This is a variable, not a parameter.
!! It starts as `endianL`.

! Kind parameters
#ifdef USE_Real128
INTEGER, PARAMETER :: REAL128 = SELECTED_REAL_KIND(33, 4931)
!! Kind of quadruple precision reals
#else
INTEGER, PARAMETER :: REAL128 = SELECTED_REAL_KIND(15, 307)
!! Kind of reals with 15 digits. Without `USE_Real128` it equals `REAL64`.
#endif
INTEGER, PARAMETER :: REAL64 = SELECTED_REAL_KIND(15, 307)
!! Kind of double precision reals
INTEGER, PARAMETER :: REAL32 = SELECTED_REAL_KIND(6, 37)
!! Kind of single precision reals
#ifdef USE_Real64
INTEGER, PARAMETER :: Float = REAL64
!! Default real kind. It is `REAL64` with `USE_Real64`.
#else
INTEGER, PARAMETER :: Float = REAL32
!! Default real kind. It is `REAL32` without `USE_Real64`.
#endif
#ifdef USE_Real64
INTEGER, PARAMETER :: DFP = REAL64
!! Default floating point kind. It is `REAL64` with `USE_Real64`.
#else
INTEGER, PARAMETER :: DFP = REAL32
!! Default floating point kind. It is `REAL32` without `USE_Real64`.
#endif
INTEGER, PARAMETER :: INT64 = SELECTED_INT_KIND(18)
!! Kind of 64-bit integers
INTEGER, PARAMETER :: INT32 = SELECTED_INT_KIND(9)
!! Kind of 32-bit integers
INTEGER, PARAMETER :: INT16 = SELECTED_INT_KIND(4)
!! Kind of 16-bit integers
INTEGER, PARAMETER :: INT8 = SELECTED_INT_KIND(2)
!! Kind of 8-bit integers
#ifdef USE_Int128
INTEGER, PARAMETER :: INT128 = SELECTED_INT_KIND(38)
!! Kind of 128-bit integers. It exists only with `USE_Int128`.
#endif
#ifdef USE_Int64
INTEGER, PARAMETER :: I4B = INT64
!! Default integer kind. It is `INT64` with `USE_Int64`.
INTEGER, PARAMETER :: DIP = INT64
!! Same as `I4B`
#else
INTEGER, PARAMETER :: I4B = INT32
!! Default integer kind. It is `INT32` without `USE_Int64`.
INTEGER, PARAMETER :: DIP = INT32
!! Same as `I4B`
#endif
INTEGER, PARAMETER :: SP = REAL32
!! Single precision real kind
INTEGER, PARAMETER :: DP = REAL64
!! Double precision real kind
INTEGER, PARAMETER :: SPC = KIND((1.0_REAL32, 1.0_REAL32))
!! Kind of single precision complex numbers
INTEGER, PARAMETER :: DPC = KIND((1.0_REAL64, 1.0_REAL64))
!! Kind of double precision complex numbers
#ifdef USE_Real64
INTEGER, PARAMETER :: DFPC = KIND((1.0_REAL64, 1.0_REAL64))
!! Default complex kind. It is double precision with `USE_Real64`.
#else
INTEGER, PARAMETER :: DFPC = KIND((1.0_REAL32, 1.0_REAL32))
!! Default complex kind. It is single precision without `USE_Real64`.
#endif
INTEGER, PARAMETER :: LGT = KIND(.TRUE.)
!! Default logical kind

! Format parameters
#ifdef USE_Real128
CHARACTER(*), PARAMETER :: FReal128 = '(E42.33E4)'
!! Format of a `REAL128` number
#else
CHARACTER(*), PARAMETER :: FReal128 = '(E23.15E3)'
!! Format of a `REAL128` number. Without `USE_Real128` it equals `FReal64`.
#endif
CHARACTER(*), PARAMETER :: FReal64 = '(E23.15E3)'
!! Format of a `REAL64` number
CHARACTER(*), PARAMETER :: FReal32 = '(E13.6E2)'
!! Format of a `REAL32` number
#ifdef USE_Real64
CHARACTER(*), PARAMETER :: FReal = FReal64
!! Format of the default real. It is `FReal64` with `USE_Real64`.
CHARACTER(*), PARAMETER :: FFloat = FReal64
!! Same as `FReal`
#else
CHARACTER(*), PARAMETER :: FReal = FReal32
!! Format of the default real. It is `FReal32` without `USE_Real64`.
CHARACTER(*), PARAMETER :: FFloat = FReal32
!! Same as `FReal`
#endif
#ifdef USE_Real64
CHARACTER(*), PARAMETER :: FDFP = FReal64
!! Format of a `DFP` number. It is `FReal64` with `USE_Real64`.
#else
CHARACTER(*), PARAMETER :: FDFP = FReal32
!! Format of a `DFP` number. It is `FReal32` without `USE_Real64`.
#endif
CHARACTER(*), PARAMETER :: FInt64 = '(I20)'
!! Format of an `INT64` number
CHARACTER(*), PARAMETER :: FInt64ZP = '(I20.19)'
!! Format of an `INT64` number, padded with leading zeros
CHARACTER(*), PARAMETER :: FInt32 = '(I11)'
!! Format of an `INT32` number
CHARACTER(*), PARAMETER :: FInt32ZP = '(I11.10)'
!! Format of an `INT32` number, padded with leading zeros
CHARACTER(*), PARAMETER :: FInt16 = '(I6)'
!! Format of an `INT16` number
CHARACTER(*), PARAMETER :: FInt16ZP = '(I6.5)'
!! Format of an `INT16` number, padded with leading zeros
CHARACTER(*), PARAMETER :: FInt8 = '(I4)'
!! Format of an `INT8` number
CHARACTER(*), PARAMETER :: FInt8ZP = '(I4.3)'
!! Format of an `INT8` number, padded with leading zeros
#ifdef USE_Int64
CHARACTER(*), PARAMETER :: FInt = FInt64
!! Format of the default integer. It is `FInt64` with `USE_Int64`.
CHARACTER(*), PARAMETER :: FI4B = FInt64
!! Same as `FInt`
CHARACTER(*), PARAMETER :: FI4BZP = FInt64ZP
!! Format of the default integer, padded with leading zeros
CHARACTER(*), PARAMETER :: FIntZP = FInt64ZP
!! Same as `FI4BZP`
#else
CHARACTER(*), PARAMETER :: FInt = FInt32
!! Format of the default integer. It is `FInt32` without `USE_Int64`.
CHARACTER(*), PARAMETER :: FI4B = FInt32
!! Same as `FInt`
CHARACTER(*), PARAMETER :: FI4BZP = FInt32ZP
!! Format of the default integer, padded with leading zeros
CHARACTER(*), PARAMETER :: FIntZP = FInt32ZP
!! Same as `FI4BZP`
#endif

! Width of formatted numbers, in characters
#ifdef USE_Real128
INTEGER, PARAMETER :: DReal128 = 42
!! Width of a formatted `REAL128` number
#else
INTEGER, PARAMETER :: DReal128 = 23
!! Width of a formatted `REAL128` number
#endif
INTEGER, PARAMETER :: DReal64 = 23
!! Width of a formatted `REAL64` number
INTEGER, PARAMETER :: DReal32 = 13
!! Width of a formatted `REAL32` number
#ifdef USE_Real64
INTEGER, PARAMETER :: DReal = DReal64
!! Width of a formatted default real
INTEGER, PARAMETER :: DFloat = DReal64
!! Same as `DReal`
INTEGER, PARAMETER :: DDFP = DReal64
!! Same as `DReal`
#else
INTEGER, PARAMETER :: DReal = DReal32
!! Width of a formatted default real
INTEGER, PARAMETER :: DFloat = DReal32
!! Same as `DReal`
INTEGER, PARAMETER :: DDFP = DReal32
!! Same as `DReal`
#endif
INTEGER, PARAMETER :: DInt64 = 20
!! Width of a formatted `INT64` number
INTEGER, PARAMETER :: DInt32 = 11
!! Width of a formatted `INT32` number
INTEGER, PARAMETER :: DInt16 = 6
!! Width of a formatted `INT16` number
INTEGER, PARAMETER :: DInt8 = 4
!! Width of a formatted `INT8` number
#ifdef USE_Int64
INTEGER, PARAMETER :: DInt = DInt64
!! Width of a formatted default integer
INTEGER, PARAMETER :: DI4B = DInt64
!! Same as `DInt`
#else
INTEGER, PARAMETER :: DInt = DInt32
!! Width of a formatted default integer
INTEGER, PARAMETER :: DI4B = DInt32
!! Same as `DInt`
#endif
! Largest and lowest values, and type markers.
! A type marker is the value one of the given kind. It is used to pass
! a kind to a generic procedure.
REAL(REAL128), PARAMETER :: TypeReal128 = 1.0
!! Type marker of `REAL128`
REAL(REAL128), PARAMETER :: MinReal128 = -HUGE(1._REAL128)
!! Lowest finite `REAL128` value
REAL(REAL128), PARAMETER :: MaxReal128 = HUGE(1._REAL128)
!! Largest finite `REAL128` value
REAL(REAL64), PARAMETER :: TypeReal64 = 1.0
!! Type marker of `REAL64`
REAL(REAL64), PARAMETER :: MinReal64 = -HUGE(1._REAL64)
!! Lowest finite `REAL64` value
REAL(REAL64), PARAMETER :: MaxReal64 = HUGE(1._REAL64)
!! Largest finite `REAL64` value
REAL(REAL32), PARAMETER :: TypeReal32 = 1.0
!! Type marker of `REAL32`
REAL(REAL32), PARAMETER :: MinReal32 = -HUGE(1._REAL32)
!! Lowest finite `REAL32` value
REAL(REAL32), PARAMETER :: MaxReal32 = HUGE(1._REAL32)
!! Largest finite `REAL32` value
#ifdef USE_Real64
REAL(Float), PARAMETER :: MinFloat = MinReal64
!! Lowest finite default real. It is `MinReal64` with `USE_Real64`.
REAL(Float), PARAMETER :: MinReal = MinReal64
!! Same as `MinFloat`
REAL(Float), PARAMETER :: MaxFloat = MaxReal64
!! Largest finite default real. It is `MaxReal64` with `USE_Real64`.
REAL(Float), PARAMETER :: MaxReal = MaxReal64
!! Same as `MaxFloat`
REAL(Float), PARAMETER :: MinDFP = MinReal64
!! Same as `MinFloat`
REAL(Float), PARAMETER :: MaxDFP = MaxReal64
!! Same as `MaxFloat`
#else
REAL(Float), PARAMETER :: MinFloat = MinReal32
!! Lowest finite default real. It is `MinReal32` without `USE_Real64`.
REAL(Float), PARAMETER :: MinReal = MinReal32
!! Same as `MinFloat`
REAL(Float), PARAMETER :: MaxFloat = MaxReal32
!! Largest finite default real. It is `MaxReal32` without `USE_Real64`.
REAL(Float), PARAMETER :: MaxReal = MaxReal32
!! Same as `MaxFloat`
REAL(Float), PARAMETER :: MinDFP = MinReal32
!! Same as `MinFloat`
REAL(Float), PARAMETER :: MaxDFP = MaxReal32
!! Same as `MaxFloat`
#endif
REAL(DFP), PARAMETER :: TypeReal = 1.0_DFP
!! Type marker of the default real
REAL(DFP), PARAMETER :: TypeDFP = 1.0_DFP
!! Same as `TypeReal`
REAL(Float), PARAMETER :: TypeFloat = 1.0_FLOAT
!! Same as `TypeReal`
! The MinInt names equal `-HUGE`, the negative of the MaxInt names.
! This is one more than the lowest two's complement value.
INTEGER(INT64), PARAMETER :: MinInt64 = -HUGE(1_INT64), TypeInt64 = 1_INT64
!! `MinInt64` is the negative of `MaxInt64`. `TypeInt64` is the type
!! marker of `INT64`.
INTEGER(INT32), PARAMETER :: MinInt32 = -HUGE(1_INT32), TypeInt32 = 1_INT32
!! `MinInt32` is the negative of `MaxInt32`. `TypeInt32` is the type
!! marker of `INT32`.
INTEGER(INT16), PARAMETER :: MinInt16 = -HUGE(1_INT16), TypeInt16 = 1_INT16
!! `MinInt16` is the negative of `MaxInt16`. `TypeInt16` is the type
!! marker of `INT16`.
INTEGER(INT8), PARAMETER :: MinInt8 = -HUGE(1_INT8), TypeInt8 = 1_INT8
!! `MinInt8` is the negative of `MaxInt8`. `TypeInt8` is the type
!! marker of `INT8`.
#ifdef USE_Int64
INTEGER(DIP), PARAMETER :: MinInt = MinInt64
!! Negative of `MaxInt`. It is `MinInt64` with `USE_Int64`.
INTEGER(I4B), PARAMETER :: MinI4B = MinInt64
!! Same as `MinInt`
#else
INTEGER(DIP), PARAMETER :: MinInt = MinInt32
!! Negative of `MaxInt`. It is `MinInt32` without `USE_Int64`.
INTEGER(I4B), PARAMETER :: MinI4B = MinInt32
!! Same as `MinInt`
#endif
INTEGER(DIP), PARAMETER :: TypeInt = 1
!! Type marker of the default integer
INTEGER(DIP), PARAMETER :: TypeIntI4B = 1
!! Same as `TypeInt`
INTEGER(INT64), PARAMETER :: MaxInt64 = HUGE(1_INT64)
!! Largest `INT64` value
INTEGER(INT32), PARAMETER :: MaxInt32 = HUGE(1_INT32)
!! Largest `INT32` value
INTEGER(INT16), PARAMETER :: MaxInt16 = HUGE(1_INT16)
!! Largest `INT16` value
INTEGER(INT8), PARAMETER :: MaxInt8 = HUGE(1_INT8)
!! Largest `INT8` value
#ifdef USE_Int64
INTEGER(DIP), PARAMETER :: MaxI4B = MaxInt64
!! Largest default integer value. It is `MaxInt64` with `USE_Int64`.
INTEGER(DIP), PARAMETER :: MaxInt = MaxInt64
!! Same as `MaxI4B`
#else
INTEGER(DIP), PARAMETER :: MaxI4B = MaxInt32
!! Largest default integer value. It is `MaxInt32` without `USE_Int64`.
INTEGER(DIP), PARAMETER :: MaxInt = MaxInt32
!! Same as `MaxI4B`
#endif

! Smallest positive normal real values
REAL(REAL128), PARAMETER :: smallReal128 = TINY(1._REAL128)
!! Smallest positive normal `REAL128` value
REAL(REAL64), PARAMETER :: smallReal64 = TINY(1._REAL64)
!! Smallest positive normal `REAL64` value
REAL(REAL32), PARAMETER :: smallReal32 = TINY(1._REAL32)
!! Smallest positive normal `REAL32` value
#ifdef USE_Real64
REAL(Float), PARAMETER :: smallFloat = smallReal64
!! Smallest positive normal default real. It is `smallReal64` with
!! `USE_Real64`.
REAL(Float), PARAMETER :: smallReal = smallReal64
!! Same as `smallFloat`
REAL(Float), PARAMETER :: smallDFP = smallReal64
!! Same as `smallFloat`
#else
REAL(Float), PARAMETER :: smallFloat = smallReal32
!! Smallest positive normal default real. It is `smallReal32` without
!! `USE_Real64`.
REAL(Float), PARAMETER :: smallReal = smallReal32
!! Same as `smallFloat`
REAL(Float), PARAMETER :: smallDFP = smallReal32
!! Same as `smallFloat`
#endif

! Gap between the two reals next to 1.0 of each kind.
! The value is 1.5 times `EPSILON` of the kind. It is not zero; the
! names are used as a small tolerance.
REAL(REAL128), PARAMETER :: ZeroReal128 = &
  & NEAREST(1._REAL128, 1._REAL128) - NEAREST(1._REAL128, -1._REAL128)
!! Gap between the two `REAL128` values next to 1.0
REAL(REAL64), PARAMETER :: ZeroReal64 = &
  & NEAREST(1._REAL64, 1._REAL64) - NEAREST(1._REAL64, -1._REAL64)
!! Gap between the two `REAL64` values next to 1.0
REAL(REAL32), PARAMETER :: ZeroReal32 = &
  & NEAREST(1._REAL32, 1._REAL32) - NEAREST(1._REAL32, -1._REAL32)
!! Gap between the two `REAL32` values next to 1.0
#ifdef USE_Real64
REAL(Float), PARAMETER :: Zero = ZeroReal64
!! Tolerance for the default real, 1.5 times `EPSILON(1.0_DFP)`.
!! It is `ZeroReal64` with `USE_Real64`.
#else
REAL(Float), PARAMETER :: Zero = ZeroReal32
!! Tolerance for the default real, 1.5 times `EPSILON(1.0_DFP)`.
!! It is `ZeroReal32` without `USE_Real64`.
#endif

! Memory size of each kind. BI is in bits, BY is in bytes.
#ifdef USE_Real128
INTEGER(INT16), PARAMETER :: BIReal128 = INT(STORAGE_SIZE(MaxReal128), &
                                             kind=INT16)
!! Size of a `REAL128` number in bits
#else
INTEGER(INT16), PARAMETER :: BIReal128 = INT(STORAGE_SIZE(MaxReal64), &
                                             kind=INT16)
!! Size of a `REAL128` number in bits. Without `USE_Real128` it equals
!! `BIReal64`.
#endif
INTEGER(INT8), PARAMETER :: BIReal64 = INT(STORAGE_SIZE(MaxReal64), kind=INT8)
!! Size of a `REAL64` number in bits
INTEGER(INT8), PARAMETER :: BIReal32 = INT(STORAGE_SIZE(MaxReal32), kind=INT8)
!! Size of a `REAL32` number in bits
#ifdef USE_Real64
INTEGER(INT8), PARAMETER :: BIFloat = BIReal64
!! Size of the default real in bits
INTEGER(INT8), PARAMETER :: BIReal = BIReal64
!! Same as `BIFloat`
INTEGER(INT8), PARAMETER :: BIDFP = BIReal64
!! Same as `BIFloat`
#else
INTEGER(INT8), PARAMETER :: BIFloat = BIReal32
!! Size of the default real in bits
INTEGER(INT8), PARAMETER :: BIReal = BIReal32
!! Same as `BIFloat`
INTEGER(INT8), PARAMETER :: BIDFP = BIReal32
!! Same as `BIFloat`
#endif
INTEGER(INT16), PARAMETER :: BYReal128 = INT(BIReal128 / 8_INT16, kind=INT16)
!! Size of a `REAL128` number in bytes
INTEGER(INT8), PARAMETER :: BYReal64 = INT(BIReal64 / 8_INT16, kind=INT8)
!! Size of a `REAL64` number in bytes
INTEGER(INT8), PARAMETER :: BYReal32 = INT(BIReal32 / 8_INT16, kind=INT8)
!! Size of a `REAL32` number in bytes
#ifdef USE_Real64
INTEGER(INT8), PARAMETER :: BYFloat = INT(BYReal64, kind=INT8)
!! Size of the default real in bytes
INTEGER(INT8), PARAMETER :: BYReal = INT(BYReal64, kind=INT8)
!! Same as `BYFloat`
INTEGER(INT8), PARAMETER :: BYDFP = INT(BYReal64, kind=INT8)
!! Same as `BYFloat`
#else
INTEGER(INT8), PARAMETER :: BYFloat = INT(BYReal32, kind=INT8)
!! Size of the default real in bytes
INTEGER(INT8), PARAMETER :: BYReal = INT(BYReal32, kind=INT8)
!! Same as `BYFloat`
INTEGER(INT8), PARAMETER :: BYDFP = INT(BYReal32, kind=INT8)
!! Same as `BYFloat`
#endif
INTEGER(INT64), PARAMETER :: BIInt64 = INT(BIT_SIZE(MaxInt64), kind=INT64)
!! Size of an `INT64` number in bits
INTEGER(INT32), PARAMETER :: BIInt32 = INT(BIT_SIZE(MaxInt32), kind=INT32)
!! Size of an `INT32` number in bits
INTEGER(INT16), PARAMETER :: BIInt16 = INT(BIT_SIZE(MaxInt16), kind=INT16)
!! Size of an `INT16` number in bits
INTEGER(INT8), PARAMETER :: BIInt8 = INT(BIT_SIZE(MaxInt8), kind=INT8)
!! Size of an `INT8` number in bits
INTEGER(DIP), PARAMETER :: BIInt = INT(BIT_SIZE(MaxInt), kind=DIP)
!! Size of the default integer in bits
INTEGER(DIP), PARAMETER :: BII4B = INT(BIT_SIZE(MaxInt), kind=DIP)
!! Same as `BIInt`
INTEGER(INT64), PARAMETER :: BYInt64 = INT(BIT_SIZE(MaxInt64) / 8_INT64, &
                                           kind=INT64)
!! Size of an `INT64` number in bytes
INTEGER(INT32), PARAMETER :: BYInt32 = INT(BIT_SIZE(MaxInt32) / 8_INT32, &
                                           kind=INT32)
!! Size of an `INT32` number in bytes
INTEGER(INT16), PARAMETER :: BYInt16 = INT(BIT_SIZE(MaxInt16) / 8_INT16, &
                                           kind=INT16)
!! Size of an `INT16` number in bytes
INTEGER(INT8), PARAMETER :: BYInt8 = INT(BIT_SIZE(MaxInt8) / &
                                         8_INT8, kind=INT8)
!! Size of an `INT8` number in bytes
INTEGER(DIP), PARAMETER :: BYInt = INT(BIT_SIZE(MaxInt) / 8_DIP, kind=DIP)
!! Size of the default integer in bytes
INTEGER(DIP), PARAMETER :: BYI4B = INT(BIT_SIZE(MaxInt) / 8_DIP, kind=DIP)
!! Same as `BYInt`

! Mathematical constants
REAL(DFP), PARAMETER :: Pi = 3.14159265358979323846264338327950288_DFP
!! The number pi, rounded to the precision of `DFP`
REAL(DFP), PARAMETER :: Eye3(3, 3) = RESHAPE( &
  & [1.0_DFP, 0.0_DFP, 0.0_DFP, &
  & 0.0_DFP, 1.0_DFP, 0.0_DFP, &
  & 0.0_DFP, 0.0_DFP, 1.0_DFP], [3, 3])
!! Identity matrix of size 3 by 3
REAL(DFP), PARAMETER :: Eye2(2, 2) = RESHAPE( &
  & [1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])
!! Identity matrix of size 2 by 2
! Parameters for iteration data
INTEGER(I4B), PARAMETER :: RelativeConvergence = 1
!! Stop when the relative error is small
INTEGER(I4B), PARAMETER :: AbsoluteConvergence = 2
!! Stop when the absolute error is small
INTEGER(I4B), PARAMETER :: ConvergenceInRes = 1
!! Check convergence of the residual
INTEGER(I4B), PARAMETER :: ConvergenceInSol = 2
!! Check convergence of the solution
INTEGER(I4B), PARAMETER :: ConvergenceInResSol = 3
!! Check convergence of both the residual and the solution
INTEGER(I4B), PARAMETER :: ConvergenceInSolRes = 3
!! Same as `ConvergenceInResSol`
INTEGER(I4B), PARAMETER :: NormL1 = 1
!! The L1 norm
INTEGER(I4B), PARAMETER :: NormL2 = 2
!! The L2 norm
INTEGER(I4B), PARAMETER :: NormInfinity = 3
!! The infinity norm

! Type of polynomial for scale interpolation.
! Spelling variants such as `Heirarchical` are kept for old code.
INTEGER(I4B), PARAMETER :: Monomial = 0
!! Monomial basis
INTEGER(I4B), PARAMETER :: LagrangePolynomial = 1
!! Lagrange polynomials
INTEGER(I4B), PARAMETER :: Lagrange = LagrangePolynomial
!! Same as `LagrangePolynomial`
INTEGER(I4B), PARAMETER :: SerendipityPolynomial = 2
!! Serendipity polynomials
INTEGER(I4B), PARAMETER :: Serendipity = SerendipityPolynomial
!! Same as `SerendipityPolynomial`
INTEGER(I4B), PARAMETER :: HeirarchicalPolynomial = 3
!! Hierarchical polynomials, with the old spelling
INTEGER(I4B), PARAMETER :: Heirarchical = HeirarchicalPolynomial
!! Same as `HeirarchicalPolynomial`
INTEGER(I4B), PARAMETER :: HierarchicalPolynomial = 3
!! Hierarchical polynomials
INTEGER(I4B), PARAMETER :: Hierarchical = HierarchicalPolynomial
!! Same as `HierarchicalPolynomial`
INTEGER(I4B), PARAMETER :: HeirarchyPolynomial = 3
!! Same as `HierarchicalPolynomial`, with the old spelling
INTEGER(I4B), PARAMETER :: Heirarchy = HeirarchyPolynomial
!! Same as `HeirarchyPolynomial`
INTEGER(I4B), PARAMETER :: HierarchyPolynomial = 3
!! Same as `HierarchicalPolynomial`
INTEGER(I4B), PARAMETER :: Hierarchy = HierarchyPolynomial
!! Same as `HierarchyPolynomial`
INTEGER(I4B), PARAMETER :: Jacobi = 4
!! Jacobi polynomials
INTEGER(I4B), PARAMETER :: JacobiPolynomial = Jacobi
!! Same as `Jacobi`
INTEGER(I4B), PARAMETER :: Ultraspherical = 5
!! Ultraspherical polynomials
INTEGER(I4B), PARAMETER :: UltrasphericalPolynomial = Ultraspherical
!! Same as `Ultraspherical`
INTEGER(I4B), PARAMETER :: Legendre = 6
!! Legendre polynomials
INTEGER(I4B), PARAMETER :: LegendrePolynomial = 6
!! Same as `Legendre`
INTEGER(I4B), PARAMETER :: Chebyshev = 7
!! Chebyshev polynomials
INTEGER(I4B), PARAMETER :: ChebyshevPolynomial = 7
!! Same as `Chebyshev`
INTEGER(I4B), PARAMETER :: Lobatto = 8
!! Lobatto polynomials
INTEGER(I4B), PARAMETER :: LobattoPolynomial = 8
!! Same as `Lobatto`
INTEGER(I4B), PARAMETER :: Orthogonal = 9
!! Orthogonal polynomials
INTEGER(I4B), PARAMETER :: OrthogonalPolynomial = Orthogonal
!! Same as `Orthogonal`
INTEGER(I4B), PARAMETER :: UnscaledLobatto = 10
!! Lobatto polynomials without scaling
INTEGER(I4B), PARAMETER :: UnscaledLobattoPolynomial = 10
!! Same as `UnscaledLobatto`
INTEGER(I4B), PARAMETER :: HermitePolynomial = 11
!! Hermite polynomials
INTEGER(I4B), PARAMETER :: HermitPolynomial = HermitePolynomial
!! Same as `HermitePolynomial`, with the old spelling

! Quadrature types
INTEGER(I4B), PARAMETER :: Equidistance = 1
!! Equally spaced points
INTEGER(I4B), PARAMETER :: Gauss = 2
!! Gauss points
INTEGER(I4B), PARAMETER :: GaussRadau = 3
!! Gauss-Radau points
INTEGER(I4B), PARAMETER :: GaussRadauLeft = 4
!! Gauss-Radau points that include the left end
INTEGER(I4B), PARAMETER :: GaussRadauRight = 5
!! Gauss-Radau points that include the right end
INTEGER(I4B), PARAMETER :: GaussLobatto = 6
!! Gauss-Lobatto points
INTEGER(I4B), PARAMETER :: GaussLegendre = 7
!! Gauss-Legendre points
INTEGER(I4B), PARAMETER :: GaussLegendreLobatto = 8
!! Gauss-Legendre-Lobatto points
INTEGER(I4B), PARAMETER :: GaussLegendreRadau = 9
!! Gauss-Legendre-Radau points
INTEGER(I4B), PARAMETER :: GaussLegendreRadauLeft = 10
!! Gauss-Legendre-Radau points that include the left end
INTEGER(I4B), PARAMETER :: GaussLegendreRadauRight = 11
!! Gauss-Legendre-Radau points that include the right end
INTEGER(I4B), PARAMETER :: GaussChebyshev = 12
!! Gauss-Chebyshev points
INTEGER(I4B), PARAMETER :: GaussChebyshevRadau = 13
!! Gauss-Chebyshev-Radau points
INTEGER(I4B), PARAMETER :: GaussChebyshevRadauLeft = 14
!! Gauss-Chebyshev-Radau points that include the left end
INTEGER(I4B), PARAMETER :: GaussChebyshevRadauRight = 15
!! Gauss-Chebyshev-Radau points that include the right end
INTEGER(I4B), PARAMETER :: GaussChebyshevLobatto = 16
!! Gauss-Chebyshev-Lobatto points
INTEGER(I4B), PARAMETER :: GaussJacobi = 17
!! Gauss-Jacobi points
INTEGER(I4B), PARAMETER :: GaussJacobiRadau = 18
!! Gauss-Jacobi-Radau points
INTEGER(I4B), PARAMETER :: GaussJacobiRadauLeft = 19
!! Gauss-Jacobi-Radau points that include the left end
INTEGER(I4B), PARAMETER :: GaussJacobiRadauRight = 20
!! Gauss-Jacobi-Radau points that include the right end
INTEGER(I4B), PARAMETER :: GaussJacobiLobatto = 21
!! Gauss-Jacobi-Lobatto points
INTEGER(I4B), PARAMETER :: GaussUltraspherical = 22
!! Gauss-Ultraspherical points
INTEGER(I4B), PARAMETER :: GaussUltrasphericalRadau = 23
!! Gauss-Ultraspherical-Radau points
INTEGER(I4B), PARAMETER :: GaussUltrasphericalRadauLeft = 24
!! Gauss-Ultraspherical-Radau points that include the left end
INTEGER(I4B), PARAMETER :: GaussUltrasphericalRadauRight = 25
!! Gauss-Ultraspherical-Radau points that include the right end
INTEGER(I4B), PARAMETER :: GaussUltrasphericalLobatto = 26
!! Gauss-Ultraspherical-Lobatto points

! Type of quadrature points.
! Each name ending in `QP` equals the quadrature type of the same name.
INTEGER(I4B), PARAMETER :: CenterQP = 0
!! Quadrature type with the center point
INTEGER(I4B), PARAMETER :: EquidistanceQP = Equidistance
!! Same as `Equidistance`
INTEGER(I4B), PARAMETER :: GaussQP = Gauss
!! Same as `Gauss`
INTEGER(I4B), PARAMETER :: GaussLegendreQP = GaussLegendre
!! Same as `GaussLegendre`
INTEGER(I4B), PARAMETER :: GaussLegendreLobattoQP = GaussLegendreLobatto
!! Same as `GaussLegendreLobatto`
INTEGER(I4B), PARAMETER :: GaussRadauQP = GaussRadau
!! Same as `GaussRadau`
INTEGER(I4B), PARAMETER :: GaussRadauLeftQP = GaussRadauLeft
!! Same as `GaussRadauLeft`
INTEGER(I4B), PARAMETER :: GaussRadauRightQP = GaussRadauRight
!! Same as `GaussRadauRight`
INTEGER(I4B), PARAMETER :: GaussLobattoQP = GaussLobatto
!! Same as `GaussLobatto`
INTEGER(I4B), PARAMETER :: GaussChebyshevQP = GaussChebyshev
!! Same as `GaussChebyshev`
INTEGER(I4B), PARAMETER :: GaussChebyshevLobattoQP = GaussChebyshevLobatto
!! Same as `GaussChebyshevLobatto`
INTEGER(I4B), PARAMETER :: GaussJacobiQP = GaussJacobi
!! Same as `GaussJacobi`
INTEGER(I4B), PARAMETER :: GaussJacobiLobattoQP = GaussJacobiLobatto
!! Same as `GaussJacobiLobatto`
INTEGER(I4B), PARAMETER :: GaussUltrasphericalQP = GaussUltraspherical
!! Same as `GaussUltraspherical`
INTEGER(I4B), PARAMETER :: GaussUltrasphericalLobattoQP = &
                           GaussUltrasphericalLobatto
!! Same as `GaussUltrasphericalLobatto`
! Triangle node families. Their codes start after the line families,
! so that no code names two families.
INTEGER(I4B), PARAMETER :: ChenBabuska = 27
!! Chen-Babuska nodes for the triangle
INTEGER(I4B), PARAMETER :: ChenBabuskaQP = ChenBabuska
!! Same as `ChenBabuska`
INTEGER(I4B), PARAMETER :: Hesthaven = 28
!! Hesthaven nodes for the triangle
INTEGER(I4B), PARAMETER :: HesthavenQP = Hesthaven
!! Same as `Hesthaven`
INTEGER(I4B), PARAMETER :: Fekete = 29
!! Fekete nodes for the triangle
INTEGER(I4B), PARAMETER :: FeketeQP = Fekete
!! Same as `Fekete`
INTEGER(I4B), PARAMETER :: Feket = Fekete
!! Same as `Fekete`, with the old spelling
INTEGER(I4B), PARAMETER :: FeketQP = Fekete
!! Same as `Fekete`, with the old spelling
INTEGER(I4B), PARAMETER :: BlythPozLegendre = 30
!! Blyth-Pozrikidis nodes for the triangle and the tetrahedron,
!! from Gauss-Legendre-Lobatto points
INTEGER(I4B), PARAMETER :: BlythPozLegendreQP = BlythPozLegendre
!! Same as `BlythPozLegendre`
INTEGER(I4B), PARAMETER :: BlythPozChebyshev = 31
!! Blyth-Pozrikidis nodes for the triangle and the tetrahedron,
!! from Gauss-Chebyshev-Lobatto points
INTEGER(I4B), PARAMETER :: BlythPozChebyshevQP = BlythPozChebyshev
!! Same as `BlythPozChebyshev`
INTEGER(I4B), PARAMETER :: IsaacLegendre = 32
!! Isaac nodes for the triangle and the tetrahedron,
!! from Gauss-Legendre-Lobatto points
INTEGER(I4B), PARAMETER :: IsaacLegendreQP = IsaacLegendre
!! Same as `IsaacLegendre`
INTEGER(I4B), PARAMETER :: IsaacChebyshev = 33
!! Isaac nodes for the triangle and the tetrahedron,
!! from Gauss-Chebyshev-Lobatto points
INTEGER(I4B), PARAMETER :: IsaacChebyshevQP = IsaacChebyshev
!! Same as `IsaacChebyshev`

! Type of Lagrange interpolation points
INTEGER(I4B), PARAMETER :: EquidistanceLIP = Equidistance
!! Equally spaced interpolation points
INTEGER(I4B), PARAMETER :: GaussLobattoLIP = GaussLobatto
!! Gauss-Lobatto interpolation points
INTEGER(I4B), PARAMETER :: GaussLegendreLIP = GaussLegendre
!! Gauss-Legendre interpolation points
INTEGER(I4B), PARAMETER :: ChebyshevLIP = GaussChebyshev
!! Gauss-Chebyshev interpolation points

! Types of element. The codes come from the Gmsh element names in
! `ElementNames.txt`. Each name ends in the number of nodes.
! A suffix `a` or `b` tells apart two element types with the same
! number of nodes. The suffix `b` is the incomplete (serendipity) type.
INTEGER(I4B), PARAMETER :: Line = MSH_LIN_2
!! Line with 2 nodes
INTEGER(I4B), PARAMETER :: Line2 = Line
!! Same as `Line`
INTEGER(I4B), PARAMETER :: Line3 = MSH_LIN_3
!! Line with 3 nodes
INTEGER(I4B), PARAMETER :: Line4 = MSH_LIN_4
!! Line with 4 nodes
INTEGER(I4B), PARAMETER :: Line5 = MSH_LIN_5
!! Line with 5 nodes
INTEGER(I4B), PARAMETER :: Line6 = MSH_LIN_6
!! Line with 6 nodes
INTEGER(I4B), PARAMETER :: Line7 = MSH_LIN_7
!! Line with 7 nodes
INTEGER(I4B), PARAMETER :: Line8 = MSH_LIN_8
!! Line with 8 nodes
INTEGER(I4B), PARAMETER :: Line9 = MSH_LIN_9
!! Line with 9 nodes
INTEGER(I4B), PARAMETER :: Line10 = MSH_LIN_10
!! Line with 10 nodes
INTEGER(I4B), PARAMETER :: Line11 = MSH_LIN_11
!! Line with 11 nodes

INTEGER(I4B), PARAMETER :: Triangle = MSH_TRI_3
!! Triangle with 3 nodes
INTEGER(I4B), PARAMETER :: Triangle3 = MSH_TRI_3
!! Same as `Triangle`
INTEGER(I4B), PARAMETER :: Triangle6 = MSH_TRI_6
!! Triangle with 6 nodes
INTEGER(I4B), PARAMETER :: Triangle9 = MSH_TRI_9
!! Triangle with 9 nodes
INTEGER(I4B), PARAMETER :: Triangle10 = MSH_TRI_10
!! Triangle with 10 nodes
INTEGER(I4B), PARAMETER :: Triangle12 = MSH_TRI_12
!! Triangle with 12 nodes
INTEGER(I4B), PARAMETER :: Triangle15a = MSH_TRI_15
!! Triangle with 15 nodes
INTEGER(I4B), PARAMETER :: Triangle15b = MSH_TRI_15I
!! Incomplete triangle with 15 nodes
INTEGER(I4B), PARAMETER :: Triangle15 = MSH_TRI_15
!! Same as `Triangle15a`
INTEGER(I4B), PARAMETER :: Triangle18 = MSH_TRI_18
!! Triangle with 18 nodes
INTEGER(I4B), PARAMETER :: Triangle21 = MSH_TRI_21
!! Triangle with 21 nodes
INTEGER(I4B), PARAMETER :: Triangle21a = MSH_TRI_21
!! Same as `Triangle21`
INTEGER(I4B), PARAMETER :: Triangle21b = MSH_TRI_21I
!! Incomplete triangle with 21 nodes
INTEGER(I4B), PARAMETER :: Triangle24 = MSH_TRI_24
!! Triangle with 24 nodes
INTEGER(I4B), PARAMETER :: Triangle27 = MSH_TRI_27
!! Triangle with 27 nodes
INTEGER(I4B), PARAMETER :: Triangle28 = MSH_TRI_28
!! Triangle with 28 nodes
INTEGER(I4B), PARAMETER :: Triangle30 = MSH_TRI_30
!! Triangle with 30 nodes
INTEGER(I4B), PARAMETER :: Triangle36 = MSH_TRI_36
!! Triangle with 36 nodes
INTEGER(I4B), PARAMETER :: Triangle45 = MSH_TRI_45
!! Triangle with 45 nodes
INTEGER(I4B), PARAMETER :: Triangle55 = MSH_TRI_55
!! Triangle with 55 nodes
INTEGER(I4B), PARAMETER :: Triangle66 = MSH_TRI_66
!! Triangle with 66 nodes

INTEGER(I4B), PARAMETER :: Quadrangle = MSH_QUA_4
!! Quadrangle with 4 nodes
INTEGER(I4B), PARAMETER :: Quadrangle16 = MSH_QUA_16
!! Quadrangle with 16 nodes
INTEGER(I4B), PARAMETER :: Quadrangle16a = MSH_QUA_16
!! Same as `Quadrangle16`
INTEGER(I4B), PARAMETER :: Quadrangle16b = MSH_QUA_16I
!! Incomplete quadrangle with 16 nodes
INTEGER(I4B), PARAMETER :: Quadrangle20 = MSH_QUA_20
!! Quadrangle with 20 nodes
INTEGER(I4B), PARAMETER :: Quadrangle24 = MSH_QUA_24
!! Quadrangle with 24 nodes
INTEGER(I4B), PARAMETER :: Quadrangle25 = MSH_QUA_25
!! Quadrangle with 25 nodes
INTEGER(I4B), PARAMETER :: Quadrangle28 = MSH_QUA_28
!! Quadrangle with 28 nodes
INTEGER(I4B), PARAMETER :: Quadrangle32 = MSH_QUA_32
!! Quadrangle with 32 nodes
INTEGER(I4B), PARAMETER :: Quadrangle36 = MSH_QUA_36
!! Quadrangle with 36 nodes
INTEGER(I4B), PARAMETER :: Quadrangle36a = MSH_QUA_36
!! Same as `Quadrangle36`
INTEGER(I4B), PARAMETER :: Quadrangle36b = MSH_QUA_36I
!! Incomplete quadrangle with 36 nodes
INTEGER(I4B), PARAMETER :: Quadrangle40 = MSH_QUA_40
!! Quadrangle with 40 nodes
INTEGER(I4B), PARAMETER :: Quadrangle49 = MSH_QUA_49
!! Quadrangle with 49 nodes
INTEGER(I4B), PARAMETER :: Quadrangle64 = MSH_QUA_64
!! Quadrangle with 64 nodes
INTEGER(I4B), PARAMETER :: Quadrangle81 = MSH_QUA_81
!! Quadrangle with 81 nodes
INTEGER(I4B), PARAMETER :: Quadrangle4 = MSH_QUA_4
!! Same as `Quadrangle`
INTEGER(I4B), PARAMETER :: Quadrangle8 = MSH_QUA_8
!! Quadrangle with 8 nodes
INTEGER(I4B), PARAMETER :: Quadrangle9 = MSH_QUA_9
!! Quadrangle with 9 nodes
INTEGER(I4B), PARAMETER :: Quadrangle100 = MSH_QUA_100
!! Quadrangle with 100 nodes
INTEGER(I4B), PARAMETER :: Quadrangle121 = MSH_QUA_121
!! Quadrangle with 121 nodes

! The codes below are Gmsh numbers, written without the Gmsh names.
INTEGER(I4B), PARAMETER :: Tetrahedron = 4
!! Tetrahedron with 4 nodes
INTEGER(I4B), PARAMETER :: Tetrahedron4 = 4
!! Same as `Tetrahedron`
INTEGER(I4B), PARAMETER :: Tetrahedron10 = 11
!! Tetrahedron with 10 nodes
INTEGER(I4B), PARAMETER :: Tetrahedron20 = 29
!! Tetrahedron with 20 nodes
INTEGER(I4B), PARAMETER :: Tetrahedron35 = 30
!! Tetrahedron with 35 nodes
INTEGER(I4B), PARAMETER :: Tetrahedron56 = 31
!! Tetrahedron with 56 nodes
INTEGER(I4B), PARAMETER :: Hexahedron = 5
!! Hexahedron with 8 nodes
INTEGER(I4B), PARAMETER :: Hexahedron8 = 5
!! Same as `Hexahedron`
INTEGER(I4B), PARAMETER :: Hexahedron27 = 12
!! Hexahedron with 27 nodes
INTEGER(I4B), PARAMETER :: Hexahedron20 = 17
!! Hexahedron with 20 nodes
INTEGER(I4B), PARAMETER :: Hexahedron64 = 92
!! Hexahedron with 64 nodes
INTEGER(I4B), PARAMETER :: Hexahedron125 = 93
!! Hexahedron with 125 nodes
INTEGER(I4B), PARAMETER :: Prism = 6
!! Prism with 6 nodes
INTEGER(I4B), PARAMETER :: Prism6 = 6
!! Same as `Prism`
INTEGER(I4B), PARAMETER :: Prism18 = 13
!! Prism with 18 nodes
INTEGER(I4B), PARAMETER :: Prism15 = 18
!! Prism with 15 nodes
INTEGER(I4B), PARAMETER :: Pyramid = 7
!! Pyramid with 5 nodes
INTEGER(I4B), PARAMETER :: Pyramid5 = 7
!! Same as `Pyramid`
INTEGER(I4B), PARAMETER :: Pyramid14 = 14
!! Pyramid with 14 nodes
INTEGER(I4B), PARAMETER :: Pyramid13 = 19
!! Pyramid with 13 nodes
INTEGER(I4B), PARAMETER :: Point = 15
!! Point with 1 node
INTEGER(I4B), PARAMETER :: Point1 = 15
!! Same as `Point`
INTEGER(I4B), PARAMETER :: Line1 = 15
!! Same as `Point`. It is not a line.

! Read material data from ?
INTEGER(I4B), PARAMETER :: PhysicalTag = 1
!! Tag of a physical entity
INTEGER(I4B), PARAMETER :: GeometryTag = 2
!! Tag of a geometry entity

! ScalarDOF
INTEGER(I4B), PARAMETER :: ScalarDOF = -1
!! Marks a degree of freedom that is a scalar

! Following are used in ErrorHandling.F90
INTEGER(I4B), PARAMETER, PUBLIC :: OPT_OPEN = 1
!! Option to open a file
INTEGER(I4B), PARAMETER, PUBLIC :: OPT_READ = 2
!! Option to read a file
INTEGER(I4B), PARAMETER, PUBLIC :: OPT_WRITE = 3
!! Option to write a file
INTEGER(I4B), PARAMETER, PUBLIC :: OPT_CLOSE = 4
!! Option to close a file
INTEGER(I4B), PARAMETER, PUBLIC :: OPT_ALLOC = 1
!! Option to allocate
INTEGER(I4B), PARAMETER, PUBLIC :: OPT_DEALLOC = 2
!! Option to deallocate

! For matrix conversion from dense to dense, the element matrix
! storage may differ from the global matrix storage format.
INTEGER(I4B), PARAMETER, PUBLIC :: DofToNodes = 0
!! Convert from the degree of freedom format to the nodes format.
!! Used in [[RealVector_]] and [[RealMatrix_]].
INTEGER(I4B), PARAMETER, PUBLIC :: NONE = -1
!! No conversion. Used in [[RealVector_]] and [[RealMatrix_]].
INTEGER(I4B), PARAMETER, PUBLIC :: NodesToDOF = 1
!! Convert from the nodes format to the degree of freedom format.
!! Used in [[RealVector_]] and [[RealMatrix_]].
INTEGER(I4B), PARAMETER, PUBLIC :: DOF_FMT = 0
!! Degree of freedom storage format
INTEGER(I4B), PARAMETER, PUBLIC :: NODES_FMT = 1
!! Nodes storage format
INTEGER(I4B), PARAMETER, PUBLIC :: FMT_DOF = 0
!! Same as `DOF_FMT`
INTEGER(I4B), PARAMETER, PUBLIC :: FMT_NODES = 1
!! Same as `NODES_FMT`
INTEGER(I4B), PARAMETER, PUBLIC :: Matrix_ROW = 1
!! Selects a row of a matrix
INTEGER(I4B), PARAMETER, PUBLIC :: Matrix_COLUMN = 2
!! Selects a column of a matrix
INTEGER(I4B), PARAMETER, PUBLIC :: Matrix_DIAGONAL = 0
!! Selects the diagonal of a matrix
! The three SMALL_ constants below are not used in easifemBase.
INTEGER(I4B), PARAMETER, PUBLIC :: SMALL_MATRIX_ROW = 10
!! Length of a small matrix in the row dimension
INTEGER(I4B), PARAMETER, PUBLIC :: SMALL_MATRIX_LEN_COL = 10
!! Length of a small matrix in the column dimension
INTEGER(I4B), PARAMETER, PUBLIC :: SMALL_VECTOR_LEN = 100
!! Length of a small vector
INTEGER(I4B), PARAMETER, PUBLIC :: OMP_THREADS_FORKED = 1
!! The OpenMP threads have forked
INTEGER(I4B), PARAMETER, PUBLIC :: OMP_THREADS_JOINED = 2
!! The OpenMP threads have joined

! Related to tensors
INTEGER(I4B), PARAMETER, PUBLIC :: SymTensor = 1
!! Symmetric tensor
INTEGER(I4B), PARAMETER, PUBLIC :: SkewSymTensor = -1
!! Skew-symmetric tensor
INTEGER(I4B), PARAMETER, PUBLIC :: GeneralTensor = 0
!! General tensor, with no symmetry
INTEGER(I4B), PARAMETER, PUBLIC :: StressTypeVoigt = 1
!! Voigt form of a stress
INTEGER(I4B), PARAMETER, PUBLIC :: StrainTypeVoigt = -1
!! Voigt form of a strain
INTEGER(I4B), PARAMETER, PUBLIC :: WithSpectral = 1
!! Use the spectral decomposition
INTEGER(I4B), PARAMETER, PUBLIC :: WithoutSpectral = -1
!! Do not use the spectral decomposition
INTEGER(I4B), PARAMETER, PUBLIC :: SineLode = 1
!! Lode angle given by its sine
INTEGER(I4B), PARAMETER, PUBLIC :: CosineLode = 0
!! Lode angle given by its cosine

! Stress measures, see [[Stress_]]
INTEGER(I4B), PARAMETER, PUBLIC :: StressMeasureCauchy = 1
!! Cauchy stress
INTEGER(I4B), PARAMETER, PUBLIC :: StressMeasureKirchhoff = 2
!! Kirchhoff stress
INTEGER(I4B), PARAMETER, PUBLIC :: StressMeasurePK1 = 3
!! First Piola-Kirchhoff stress
INTEGER(I4B), PARAMETER, PUBLIC :: StressMeasurePK2 = 4
!! Second Piola-Kirchhoff stress
INTEGER(I4B), PARAMETER, PUBLIC :: StressMeasureMandel = 5
!! Mandel stress

! Strain measures, see [[MaterialJacobian_]]
INTEGER(I4B), PARAMETER, PUBLIC :: StrainMeasureSmall = 1
!! Small (linear) strain
INTEGER(I4B), PARAMETER, PUBLIC :: StrainMeasureGreen = 2
!! Green strain
INTEGER(I4B), PARAMETER, PUBLIC :: StrainMeasureAlmansi = 3
!! Almansi strain
INTEGER(I4B), PARAMETER, PUBLIC :: StrainMeasureRateOfDeformation = 4
!! Rate of deformation

! Objective stress rates, see [[MaterialJacobian_]]
INTEGER(I4B), PARAMETER, PUBLIC :: StressRateNone = 0
!! No objective stress rate
INTEGER(I4B), PARAMETER, PUBLIC :: StressRateJaumann = 1
!! Jaumann stress rate
INTEGER(I4B), PARAMETER, PUBLIC :: StressRateTruesdell = 2
!! Truesdell stress rate
INTEGER(I4B), PARAMETER, PUBLIC :: StressRateGreenNaghdi = 3
!! Green-Naghdi stress rate

! Voigt forms: 3D [11,22,33,12,23,13], plane strain and plane stress
! [11,22,12], axisymmetric [11,22,12,33], uniaxial strain [11].
! The Full forms keep the out-of-plane components of stress or strain:
! plane strain and plane stress [11,22,12,33], uniaxial strain [11,22,33].
! See GetVoigtIndex_ and VoigtSize of VoigtUtility.
INTEGER(I4B), PARAMETER, PUBLIC :: VoigtForm3D = 0
!! Voigt form for 3D: 11, 22, 33, 12, 23, 13
INTEGER(I4B), PARAMETER, PUBLIC :: VoigtFormPlaneStrain = 1
!! Voigt form for plane strain: 11, 22, 12
INTEGER(I4B), PARAMETER, PUBLIC :: VoigtFormPlaneStress = 2
!! Voigt form for plane stress: 11, 22, 12
INTEGER(I4B), PARAMETER, PUBLIC :: VoigtFormAxisymmetric = 3
!! Voigt form for axisymmetric: 11, 22, 12, 33
INTEGER(I4B), PARAMETER, PUBLIC :: VoigtFormUniaxialStrain = 4
!! Voigt form for uniaxial strain: 11
INTEGER(I4B), PARAMETER, PUBLIC :: VoigtFormPlaneStrainFull = 5
!! Full Voigt form for plane strain: 11, 22, 12, 33
INTEGER(I4B), PARAMETER, PUBLIC :: VoigtFormUniaxialStrainFull = 6
!! Full Voigt form for uniaxial strain: 11, 22, 33
INTEGER(I4B), PARAMETER, PUBLIC :: VoigtFormPlaneStressFull = 7
!! Full Voigt form for plane stress: 11, 22, 12, 33
! Related to vectors, matrices, and linear solver
! Iterative solvers of the Lis library. Codes 1 to 25 follow Lis.
! Names with two spellings, such as `LIS_BCG` and `LIS_BICG`, share a code.
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_CG = 1
!! Conjugate gradient
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BCG = 2
!! Bi-conjugate gradient
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BICG = 2
!! Same as `LIS_BCG`
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_CGS = 3
!! Conjugate gradient squared
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BCGSTAB = 4
!! Bi-conjugate gradient stabilized
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BICGSTAB = 4
!! Same as `LIS_BCGSTAB`
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BCGSTABL = 5
!! Bi-conjugate gradient stabilized with polynomial of degree l
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BICGSTABL = 5
!! Same as `LIS_BCGSTABL`
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_GPBICG = 6
!! Generalized product bi-conjugate gradient
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_TFQMR = 7
!! Transpose-free quasi-minimal residual
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_OMN = 8
!! Orthomin
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_FOM = 8
!! Same as `LIS_OMN`. Lis has no full orthogonalization method (FOM),
!! so this code selects Orthomin.
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_ORTHOMIN = 8
!! Same as `LIS_OMN`
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_GMRES = 9
!! Generalized minimal residual
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_GMR = 9
!! Same as `LIS_GMRES`
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_JACOBI = 10
!! Jacobi method
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_GS = 11
!! Gauss-Seidel method
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_SOR = 12
!! Successive over-relaxation
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BICGSAFE = 13
!! Bi-conjugate gradient safe
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_CR = 14
!! Conjugate residual
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BICR = 15
!! Bi-conjugate residual
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_CRS = 16
!! Conjugate residual squared
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BICRSTAB = 17
!! Bi-conjugate residual stabilized
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_GPBICR = 18
!! Generalized product bi-conjugate residual
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_BICRSAFE = 19
!! Bi-conjugate residual safe
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_FGMRES = 20
!! Flexible generalized minimal residual
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_IDRS = 21
!! Induced dimension reduction, IDR(s)
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_IDR1 = 22
!! Induced dimension reduction, IDR(1)
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_MINRES = 23
!! Minimal residual
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_COCG = 24
!! Conjugate orthogonal conjugate gradient
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_COCR = 25
!! Conjugate orthogonal conjugate residual
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_CGNR = 26
!! Conjugate gradient on the normal equations
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_CGN = 26
!! Same as `LIS_CGNR`
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_DBCG = 27
!! Bi-conjugate gradient with delayed breakdown
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_DBICG = 27
!! Same as `LIS_DBCG`
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_DQGMRES = 28
!! Direct quasi-generalized minimal residual
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_SUPERLU = 29
!! Direct solver SuperLU

! Precondition sides
INTEGER(I4B), PARAMETER :: NoPrecond = 0
!! No preconditioning
INTEGER(I4B), PARAMETER :: PrecondLeft = 1
!! Precondition from the left
INTEGER(I4B), PARAMETER :: PrecondRight = 2
!! Precondition from the right
INTEGER(I4B), PARAMETER, PUBLIC :: NO_PRECONDITION = NoPrecond
!! Same as `NoPrecond`
INTEGER(I4B), PARAMETER, PUBLIC :: LEFT_PRECONDITION = 1
!! Same as `PrecondLeft`
INTEGER(I4B), PARAMETER, PUBLIC :: RIGHT_PRECONDITION = 2
!! Same as `PrecondRight`
INTEGER(I4B), PARAMETER, PUBLIC :: LEFT_RIGHT_PRECONDITION = 3
!! Precondition from both sides

! Preconditioners
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_NONE = NoPrecond
!! No preconditioner
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_JACOBI = 1
!! Jacobi
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_ILU = 2
!! Incomplete LU
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_SSOR = 3
!! Symmetric successive over-relaxation
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_HYBRID = 4
!! Hybrid
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_IS = 5
!! I+S
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_SAINV = 6
!! Sparse approximate inverse
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_SAAMG = 7
!! Smoothed aggregation algebraic multigrid
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_ILUC = 8
!! Crout incomplete LU
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_ADDS = 9
!! Additive Schwarz
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_ILUTP = 10
!! Incomplete LU with threshold and pivoting
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_ILUD = 11
!! Incomplete LU with dropping
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_ILUDP = 12
!! Incomplete LU with dropping and pivoting
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_ILU0 = 13
!! Incomplete LU with no fill-in
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_ILUK = 14
!! Incomplete LU with fill-in level k
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_ILUT = 15
!! Incomplete LU with threshold
INTEGER(I4B), PARAMETER, PUBLIC :: PRECOND_MILU0 = 16
!! Modified incomplete LU with no fill-in

! Linear solver and linear algebra engines
INTEGER(I4B), PARAMETER, PUBLIC :: NATIVE_SERIAL = 1
!! Native serial engine
INTEGER(I4B), PARAMETER, PUBLIC :: NATIVE_OMP = 2
!! Native OpenMP engine
INTEGER(I4B), PARAMETER, PUBLIC :: NATIVE_MPI = 3
!! Native MPI engine
INTEGER(I4B), PARAMETER, PUBLIC :: PETSC = 4
!! PETSc engine
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_SERIAL = 5
!! Lis serial engine
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_OMP = 6
!! Lis OpenMP engine
INTEGER(I4B), PARAMETER, PUBLIC :: LIS_MPI = 7
!! Lis MPI engine

! Constraint type
INTEGER(I4B), PARAMETER :: StrongBC = 1
!! Impose the boundary condition strongly
INTEGER(I4B), PARAMETER :: NitscheBC = 2
!! Impose the boundary condition by the Nitsche method
INTEGER(I4B), PARAMETER :: LagrangeMultiplierBC = 3
!! Impose the boundary condition with Lagrange multipliers
INTEGER(I4B), PARAMETER :: PenaltyBC = 4
!! Impose the boundary condition by a penalty method
INTEGER(I4B), PARAMETER :: AugmentedBC = 5
!! Impose the boundary condition by an augmented method

! Symmetric and skew-symmetric Nitsche formulation
INTEGER(I4B), PARAMETER :: SkewSymNitsche = 1
!! Skew-symmetric Nitsche formulation
INTEGER(I4B), PARAMETER :: SkewSymNitsch = SkewSymNitsche
!! Same as `SkewSymNitsche`, with the old spelling
INTEGER(I4B), PARAMETER :: SymNitsche = 2
!! Symmetric Nitsche formulation

! Character constants
CHARACTER(*), PARAMETER :: CHAR_BLANK = " "
!! Character representing a space symbol
CHARACTER(*), PARAMETER :: CHAR_BANG = "!"
!! Character representing a comment symbol
CHARACTER(*), PARAMETER :: CHAR_DOT = "."
!! Character representing a period
CHARACTER(*), PARAMETER :: CHAR_FSLASH = "/"
!! Character representing a forward slash
CHARACTER(*), PARAMETER :: CHAR_BSLASH = ACHAR(92)
!! Character representing a backward slash
CHARACTER(*), PARAMETER :: CHAR_COLON = ":"
!! Character representing a colon
#ifdef WIN32
CHARACTER(*), PARAMETER :: CHAR_SLASH = CHAR_BSLASH
!! The slash symbol used by the file system.
!! It is the backward slash on Windows.
#else
CHARACTER(*), PARAMETER :: CHAR_SLASH = CHAR_FSLASH
!! The slash symbol used by the file system.
!! It is the forward slash everywhere except on Windows.
#endif
CHARACTER(1), PUBLIC, PARAMETER :: CHAR_SPACE = ' '
!! Character constant for a single space
CHARACTER(1), PUBLIC, PARAMETER :: CHAR_CR = CHAR(13)
!! Character constant for a carriage return
CHARACTER(1), PUBLIC, PARAMETER :: CHAR_LF = CHAR(10)
!! Character constant for a line feed
CHARACTER(2), PUBLIC, PARAMETER :: CHAR_LF2 = char_lf//char_lf
!! Two line feeds
CHARACTER(3), PUBLIC, PARAMETER :: CHAR_LF3 = char_lf2//char_lf
!! Three line feeds
CHARACTER(1), PUBLIC, PARAMETER :: CHAR_TAB = CHAR(9)
!! Character constant for a tab

! Dependence of a quantity
INTEGER(I4B), PARAMETER, PUBLIC :: Constant = 1
!! Does not change
INTEGER(I4B), PARAMETER, PUBLIC :: Space = 2
!! Depends on space
INTEGER(I4B), PARAMETER, PUBLIC :: Time = 3
!! Depends on time
INTEGER(I4B), PARAMETER, PUBLIC :: SpaceTime = 4
!! Depends on space and time
INTEGER(I4B), PARAMETER, PUBLIC :: SolutionDependent = 5
!! Depends on the solution
INTEGER(I4B), PARAMETER, PUBLIC :: RandomSpace = 6
!! Depends on space and is random

! Rank of a quantity and place of a field value
INTEGER(I4B), PARAMETER, PUBLIC :: Scalar = 1
!! Scalar quantity
INTEGER(I4B), PARAMETER, PUBLIC :: Vector = 2
!! Vector quantity
INTEGER(I4B), PARAMETER, PUBLIC :: Matrix = 3
!! Matrix quantity
INTEGER(I4B), PARAMETER, PUBLIC :: Nodal = 1
!! Values at nodes
INTEGER(I4B), PARAMETER, PUBLIC :: Quadrature = 2
!! Values at quadrature points

INTEGER(I4B), PARAMETER, PUBLIC :: MAX_CHUNK_SIZE = 1024
!! Largest chunk size

END MODULE GlobalData
