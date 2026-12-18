! This program is a part of EASIFEM library
! Copyright (C) 2020-2026 Vikas Sharma, Ph.D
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
! date: 2026-12-23
! summary: Fast Fourier transforms of arrays, computed by FFTW
!
! This module gives simple routines for the discrete Fourier transform.
! The caller passes an array and gets the transform back.
! The routines create and destroy the FFTW plans themselves.
!
! The module has two kinds of transforms.
!
! - `FFT` and `IFFT` transform complex data to complex data.
! - `RFFT` and `IRFFT` transform real data to half of its spectrum.
!
! Each function has a subroutine twin whose name ends with `_`.
! The twin writes into an array of the caller and allocates nothing.
!
! The routines work for arrays of rank 1, 2 and 3.
! A transform of rank 2 or 3 runs along all dimensions.
!
! The optional argument `scale` chooses the scaling of the result.
! Its values are in `TypeFFTOpt` of `BaseType`.
! By default, the forward transform is not scaled.
! The inverse transform multiplies the result by `1/N`.
! Then `IFFT(FFT(x))` returns `x`.
!
! @note
! FFTW computes in double precision.
! If `DFP` is single precision, the routines copy the data to double
! precision and back.
! @endnote
!
! @note
! Build `easifemBase` with `USE_FFTW` to use this module.
! Without it, each routine prints an error and stops.
! @endnote

MODULE FFT_Method
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: FFT
PUBLIC :: FFT_
PUBLIC :: IFFT
PUBLIC :: IFFT_
PUBLIC :: IRFFT
PUBLIC :: IRFFT_
PUBLIC :: RFFT
PUBLIC :: RFFT_

!----------------------------------------------------------------------------
!                                                                       FFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward discrete Fourier transform of a complex vector
!
! Returns the discrete Fourier transform of `x`.
! The length `n` of `x` can be any positive number.
! FFTW is fastest when `n` has only small prime factors.
!
! The entry `ans(k + 1)` belongs to the frequency `k`.
! The first half of `ans` holds the frequencies `0, 1, 2, ...`.
! The second half holds the negative frequencies `..., -2, -1`.
!
! Returns:
!   ans : COMPLEX(DFPC) - transform of `x`, same size as `x`
!
! Formula:
!   $$ X_k = s \sum_{j=0}^{n-1} x_j e^{-2 \pi i j k / n} $$
!   The factor $s$ is 1 by default.
!   It is $1/\sqrt{n}$ for `ortho` and $1/n$ for `forward`.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFT_test_1.F90)
!   vectors of even and odd length
!
! See also: [[IFFT]], [[RFFT]], [[FFT_]]

INTERFACE FFT
  MODULE FUNCTION FFT1(x, scale) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! data to transform
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    COMPLEX(DFPC) :: ans(SIZE(x))
    !! transform of `x`
  END FUNCTION FFT1
END INTERFACE FFT

!----------------------------------------------------------------------------
!                                                                       FFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward discrete Fourier transform of a complex matrix
!
! Returns the two-dimensional transform of `x`.
! It transforms along both dimensions.
! Along each dimension, the frequencies follow the order of [[FFT1]].
!
! Returns:
!   ans : COMPLEX(DFPC) - transform of `x`, same shape as `x`
!
! Examples
!
! - [test 2](|base|FFT/examples/FFT_test_2.F90)
!   matrices and arrays of rank 3
!
! See also: [[FFT1]]

INTERFACE FFT
  MODULE FUNCTION FFT2(x, scale) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! data to transform
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    COMPLEX(DFPC) :: ans(SIZE(x, 1), SIZE(x, 2))
    !! transform of `x`
  END FUNCTION FFT2
END INTERFACE FFT

!----------------------------------------------------------------------------
!                                                                       FFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward discrete Fourier transform of a complex rank 3 array
!
! Returns the three-dimensional transform of `x`.
! It transforms along all three dimensions.
! Along each dimension, the frequencies follow the order of [[FFT1]].
!
! Returns:
!   ans : COMPLEX(DFPC) - transform of `x`, same shape as `x`
!
! Examples
!
! - [test 2](|base|FFT/examples/FFT_test_2.F90)
!   matrices and arrays of rank 3
!
! See also: [[FFT1]]

INTERFACE FFT
  MODULE FUNCTION FFT3(x, scale) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! data to transform
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    COMPLEX(DFPC) :: ans(SIZE(x, 1), SIZE(x, 2), SIZE(x, 3))
    !! transform of `x`
  END FUNCTION FFT3
END INTERFACE FFT

!----------------------------------------------------------------------------
!                                                                      FFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward transform of a complex vector, without allocation
!
! Computes the same transform as [[FFT1]].
! It writes the result into `ans`, which the caller allocates.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFT_test_1.F90)
!
! See also: [[FFT1]]

INTERFACE FFT_
  MODULE SUBROUTINE FFT_1(x, ans, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! data to transform
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:)
    !! transform of `x`, SIZE(ans) = SIZE(x)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE FFT_1
END INTERFACE FFT_

!----------------------------------------------------------------------------
!                                                                      FFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward transform of a complex matrix, without allocation
!
! Computes the same transform as [[FFT2]].
! It writes the result into `ans`, which the caller allocates.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFT_test_2.F90)
!
! See also: [[FFT2]]

INTERFACE FFT_
  MODULE SUBROUTINE FFT_2(x, ans, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! data to transform
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :)
    !! transform of `x`, same shape as `x`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE FFT_2
END INTERFACE FFT_

!----------------------------------------------------------------------------
!                                                                      FFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward transform of a complex rank 3 array, without allocation
!
! Computes the same transform as [[FFT3]].
! It writes the result into `ans`, which the caller allocates.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFT_test_2.F90)
!
! See also: [[FFT3]]

INTERFACE FFT_
  MODULE SUBROUTINE FFT_3(x, ans, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! data to transform
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :, :)
    !! transform of `x`, same shape as `x`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE FFT_3
END INTERFACE FFT_

!----------------------------------------------------------------------------
!                                                                      IFFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse discrete Fourier transform of a complex vector
!
! Returns the inverse discrete Fourier transform of `x`.
! It undoes [[FFT1]] when both use the same `scale`.
! The entries of `x` follow the order of the output of [[FFT1]].
!
! Returns:
!   ans : COMPLEX(DFPC) - inverse transform of `x`, same size as `x`
!
! Formula:
!   $$ x_j = s \sum_{k=0}^{n-1} X_k e^{2 \pi i j k / n} $$
!   The factor $s$ is $1/n$ by default.
!   It is $1/\sqrt{n}$ for `ortho` and 1 for `forward`.
!
! Examples
!
! - [test 1](|base|FFT/examples/IFFT_test_1.F90)
!   round trips with each scaling
!
! See also: [[FFT]], [[IRFFT]], [[IFFT_]]

INTERFACE IFFT
  MODULE FUNCTION IFFT1(x, scale) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! spectrum to transform back
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    COMPLEX(DFPC) :: ans(SIZE(x))
    !! inverse transform of `x`
  END FUNCTION IFFT1
END INTERFACE IFFT

!----------------------------------------------------------------------------
!                                                                      IFFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse discrete Fourier transform of a complex matrix
!
! Returns the two-dimensional inverse transform of `x`.
! It undoes [[FFT2]] when both use the same `scale`.
!
! Returns:
!   ans : COMPLEX(DFPC) - inverse transform of `x`, same shape as `x`
!
! Examples
!
! - [test 1](|base|FFT/examples/IFFT_test_1.F90)
!
! See also: [[IFFT1]]

INTERFACE IFFT
  MODULE FUNCTION IFFT2(x, scale) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! spectrum to transform back
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    COMPLEX(DFPC) :: ans(SIZE(x, 1), SIZE(x, 2))
    !! inverse transform of `x`
  END FUNCTION IFFT2
END INTERFACE IFFT

!----------------------------------------------------------------------------
!                                                                      IFFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse discrete Fourier transform of a complex rank 3 array
!
! Returns the three-dimensional inverse transform of `x`.
! It undoes [[FFT3]] when both use the same `scale`.
!
! Returns:
!   ans : COMPLEX(DFPC) - inverse transform of `x`, same shape as `x`
!
! Examples
!
! - [test 1](|base|FFT/examples/IFFT_test_1.F90)
!
! See also: [[IFFT1]]

INTERFACE IFFT
  MODULE FUNCTION IFFT3(x, scale) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! spectrum to transform back
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    COMPLEX(DFPC) :: ans(SIZE(x, 1), SIZE(x, 2), SIZE(x, 3))
    !! inverse transform of `x`
  END FUNCTION IFFT3
END INTERFACE IFFT

!----------------------------------------------------------------------------
!                                                                     IFFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse transform of a complex vector, without allocation
!
! Computes the same transform as [[IFFT1]].
! It writes the result into `ans`, which the caller allocates.
!
! Examples
!
! - [test 1](|base|FFT/examples/IFFT_test_1.F90)
!
! See also: [[IFFT1]]

INTERFACE IFFT_
  MODULE SUBROUTINE IFFT_1(x, ans, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! spectrum to transform back
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:)
    !! inverse transform of `x`, SIZE(ans) = SIZE(x)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE IFFT_1
END INTERFACE IFFT_

!----------------------------------------------------------------------------
!                                                                     IFFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse transform of a complex matrix, without allocation
!
! Computes the same transform as [[IFFT2]].
! It writes the result into `ans`, which the caller allocates.
!
! Examples
!
! - [test 1](|base|FFT/examples/IFFT_test_1.F90)
!
! See also: [[IFFT2]]

INTERFACE IFFT_
  MODULE SUBROUTINE IFFT_2(x, ans, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! spectrum to transform back
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :)
    !! inverse transform of `x`, same shape as `x`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE IFFT_2
END INTERFACE IFFT_

!----------------------------------------------------------------------------
!                                                                     IFFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse transform of a complex rank 3 array, without allocation
!
! Computes the same transform as [[IFFT3]].
! It writes the result into `ans`, which the caller allocates.
!
! Examples
!
! - [test 1](|base|FFT/examples/IFFT_test_1.F90)
!
! See also: [[IFFT3]]

INTERFACE IFFT_
  MODULE SUBROUTINE IFFT_3(x, ans, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! spectrum to transform back
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :, :)
    !! inverse transform of `x`, same shape as `x`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE IFFT_3
END INTERFACE IFFT_

!----------------------------------------------------------------------------
!                                                                      RFFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward transform of a real vector, half spectrum
!
! Returns the discrete Fourier transform of the real vector `x`.
! The transform of real data has a symmetry.
! The entry for frequency `-k` is the complex conjugate of the entry
! for `k`.
! The routine returns the frequencies `0, 1, ..., n/2`.
! Thus `ans` has `n/2 + 1` entries, with integer division.
!
! This takes about half the time and memory of [[FFT1]].
! Use [[IRFFT1]] to get `x` back.
!
! Returns:
!   ans : COMPLEX(DFPC) - first `n/2 + 1` entries of the transform
!
! Examples
!
! - [test 1](|base|FFT/examples/RFFT_test_1.F90)
!   compared with `FFT` of the same data
!
! See also: [[IRFFT]], [[FFT]], [[RFFT_]]

INTERFACE RFFT
  MODULE FUNCTION RFFT1(x, scale) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data to transform, SIZE(x) = n
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    COMPLEX(DFPC) :: ans(SIZE(x) / 2 + 1)
    !! frequencies `0` to `n/2` of the transform
  END FUNCTION RFFT1
END INTERFACE RFFT

!----------------------------------------------------------------------------
!                                                                      RFFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward transform of a real matrix, half spectrum
!
! Returns the two-dimensional transform of the real matrix `x`.
! The routine halves the first dimension, and keeps the others.
! If `x` has the shape `(n1, n2)`, then `ans` has the shape
! `(n1/2 + 1, n2)`.
! The second dimension holds all frequencies, ordered as in [[FFT1]].
!
! Returns:
!   ans : COMPLEX(DFPC) - transform of `x`, first dimension halved
!
! Examples
!
! - [test 1](|base|FFT/examples/RFFT_test_1.F90)
!
! See also: [[RFFT1]]

INTERFACE RFFT
  MODULE FUNCTION RFFT2(x, scale) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! real data to transform, shape `(n1, n2)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    COMPLEX(DFPC) :: ans(SIZE(x, 1) / 2 + 1, SIZE(x, 2))
    !! transform of `x`, shape `(n1/2 + 1, n2)`
  END FUNCTION RFFT2
END INTERFACE RFFT

!----------------------------------------------------------------------------
!                                                                      RFFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward transform of a real rank 3 array, half spectrum
!
! Returns the three-dimensional transform of the real array `x`.
! The routine halves the first dimension, and keeps the others.
! If `x` has the shape `(n1, n2, n3)`, then `ans` has the shape
! `(n1/2 + 1, n2, n3)`.
!
! Returns:
!   ans : COMPLEX(DFPC) - transform of `x`, first dimension halved
!
! Examples
!
! - [test 1](|base|FFT/examples/RFFT_test_1.F90)
!
! See also: [[RFFT1]]

INTERFACE RFFT
  MODULE FUNCTION RFFT3(x, scale) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! real data to transform, shape `(n1, n2, n3)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    COMPLEX(DFPC) :: ans(SIZE(x, 1) / 2 + 1, SIZE(x, 2), SIZE(x, 3))
    !! transform of `x`, shape `(n1/2 + 1, n2, n3)`
  END FUNCTION RFFT3
END INTERFACE RFFT

!----------------------------------------------------------------------------
!                                                                     RFFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward transform of a real vector, without allocation
!
! Computes the same transform as [[RFFT1]].
! It writes the result into `ans`, which the caller allocates.
!
! Examples
!
! - [test 1](|base|FFT/examples/RFFT_test_1.F90)
!
! See also: [[RFFT1]]

INTERFACE RFFT_
  MODULE SUBROUTINE RFFT_1(x, ans, scale)
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data to transform, SIZE(x) = n
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:)
    !! frequencies `0` to `n/2`, SIZE(ans) = n/2 + 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE RFFT_1
END INTERFACE RFFT_

!----------------------------------------------------------------------------
!                                                                     RFFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward transform of a real matrix, without allocation
!
! Computes the same transform as [[RFFT2]].
! It writes the result into `ans`, which the caller allocates.
!
! Examples
!
! - [test 1](|base|FFT/examples/RFFT_test_1.F90)
!
! See also: [[RFFT2]]

INTERFACE RFFT_
  MODULE SUBROUTINE RFFT_2(x, ans, scale)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! real data to transform, shape `(n1, n2)`
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :)
    !! transform of `x`, shape `(n1/2 + 1, n2)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE RFFT_2
END INTERFACE RFFT_

!----------------------------------------------------------------------------
!                                                                     RFFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Forward transform of a real rank 3 array, without allocation
!
! Computes the same transform as [[RFFT3]].
! It writes the result into `ans`, which the caller allocates.
!
! Examples
!
! - [test 1](|base|FFT/examples/RFFT_test_1.F90)
!
! See also: [[RFFT3]]

INTERFACE RFFT_
  MODULE SUBROUTINE RFFT_3(x, ans, scale)
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! real data to transform, shape `(n1, n2, n3)`
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :, :)
    !! transform of `x`, shape `(n1/2 + 1, n2, n3)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE RFFT_3
END INTERFACE RFFT_

!----------------------------------------------------------------------------
!                                                                     IRFFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse transform of a half spectrum to a real vector
!
! Returns the real vector whose half spectrum is `x`.
! It undoes [[RFFT1]] when both use the same `scale`.
!
! The caller gives the length `n` of the result.
! Both `n = 2 * m - 2` and `n = 2 * m - 1` have a half spectrum of
! `m` entries.
! Thus `x` alone does not tell the length.
!
! The routine ignores the imaginary part of `x(1)`.
! If `n` is even, it also ignores the imaginary part of `x(n/2 + 1)`.
!
! Returns:
!   ans : REAL(DFP) - real vector of length `n`
!
! Examples
!
! - [test 1](|base|FFT/examples/IRFFT_test_1.F90)
!   round trips of even and odd length
!
! See also: [[RFFT]], [[IFFT]], [[IRFFT_]]

INTERFACE IRFFT
  MODULE FUNCTION IRFFT1(x, n, scale) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! half spectrum, SIZE(x) = n/2 + 1
    INTEGER(I4B), INTENT(IN) :: n
    !! length of the real result
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    REAL(DFP) :: ans(n)
    !! real vector of length `n`
  END FUNCTION IRFFT1
END INTERFACE IRFFT

!----------------------------------------------------------------------------
!                                                                     IRFFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse transform of a half spectrum to a real matrix
!
! Returns the real matrix whose half spectrum is `x`.
! It undoes [[RFFT2]] when both use the same `scale`.
! The argument `n` is the length of the first dimension of the result.
!
! Returns:
!   ans : REAL(DFP) - real matrix of shape `(n, SIZE(x, 2))`
!
! Examples
!
! - [test 1](|base|FFT/examples/IRFFT_test_1.F90)
!
! See also: [[IRFFT1]]

INTERFACE IRFFT
  MODULE FUNCTION IRFFT2(x, n, scale) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! half spectrum, SIZE(x, 1) = n/2 + 1
    INTEGER(I4B), INTENT(IN) :: n
    !! length of the first dimension of the result
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    REAL(DFP) :: ans(n, SIZE(x, 2))
    !! real matrix
  END FUNCTION IRFFT2
END INTERFACE IRFFT

!----------------------------------------------------------------------------
!                                                                     IRFFT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse transform of a half spectrum to a real rank 3 array
!
! Returns the real array whose half spectrum is `x`.
! It undoes [[RFFT3]] when both use the same `scale`.
! The argument `n` is the length of the first dimension of the result.
!
! Returns:
!   ans : REAL(DFP) - real array of shape `(n, SIZE(x, 2), SIZE(x, 3))`
!
! Examples
!
! - [test 1](|base|FFT/examples/IRFFT_test_1.F90)
!
! See also: [[IRFFT1]]

INTERFACE IRFFT
  MODULE FUNCTION IRFFT3(x, n, scale) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! half spectrum, SIZE(x, 1) = n/2 + 1
    INTEGER(I4B), INTENT(IN) :: n
    !! length of the first dimension of the result
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    REAL(DFP) :: ans(n, SIZE(x, 2), SIZE(x, 3))
    !! real array
  END FUNCTION IRFFT3
END INTERFACE IRFFT

!----------------------------------------------------------------------------
!                                                                    IRFFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse transform to a real vector, without allocation
!
! Computes the same transform as [[IRFFT1]].
! It writes the result into `ans`, which the caller allocates.
! The length `n` of the result is `SIZE(ans)`.
!
! Examples
!
! - [test 1](|base|FFT/examples/IRFFT_test_1.F90)
!
! See also: [[IRFFT1]]

INTERFACE IRFFT_
  MODULE SUBROUTINE IRFFT_1(x, ans, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! half spectrum, SIZE(x) = SIZE(ans)/2 + 1
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! real vector of length `n`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE IRFFT_1
END INTERFACE IRFFT_

!----------------------------------------------------------------------------
!                                                                    IRFFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse transform to a real matrix, without allocation
!
! Computes the same transform as [[IRFFT2]].
! It writes the result into `ans`, which the caller allocates.
! The length `n` of the first dimension is `SIZE(ans, 1)`.
!
! Examples
!
! - [test 1](|base|FFT/examples/IRFFT_test_1.F90)
!
! See also: [[IRFFT2]]

INTERFACE IRFFT_
  MODULE SUBROUTINE IRFFT_2(x, ans, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! half spectrum, shape `(n/2 + 1, n2)`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! real matrix, shape `(n, n2)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE IRFFT_2
END INTERFACE IRFFT_

!----------------------------------------------------------------------------
!                                                                    IRFFT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse transform to a real rank 3 array, without allocation
!
! Computes the same transform as [[IRFFT3]].
! It writes the result into `ans`, which the caller allocates.
! The length `n` of the first dimension is `SIZE(ans, 1)`.
!
! Examples
!
! - [test 1](|base|FFT/examples/IRFFT_test_1.F90)
!
! See also: [[IRFFT3]]

INTERFACE IRFFT_
  MODULE SUBROUTINE IRFFT_3(x, ans, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! half spectrum, shape `(n/2 + 1, n2, n3)`
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! real array, shape `(n, n2, n3)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE IRFFT_3
END INTERFACE IRFFT_

!----------------------------------------------------------------------------
!                                                             GetScaleFactor
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Scale factor of a transform with `n` points
!
! Returns the number that multiplies the raw FFTW result.
! FFTW itself never scales.
! This routine is private to `FFT_Method`.
!
! Returns:
!   ans : REAL(DFP) - `1`, `1/n` or `1/SQRT(n)`

INTERFACE
  MODULE FUNCTION GetScaleFactor(n, isInverse, scale) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! total number of points of the transform
    LOGICAL(LGT), INTENT(IN) :: isInverse
    !! true for an inverse transform
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    REAL(DFP) :: ans
    !! scale factor
  END FUNCTION GetScaleFactor
END INTERFACE

END MODULE FFT_Method
