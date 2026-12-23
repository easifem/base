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
! The module also has these routines.
!
! - `DCT`, `IDCT`, `DST` and `IDST` are cosine and sine transforms.
! - `FFTFreq` and `RFFTFreq` give the frequency of each entry.
! - `FFTShift` and `IFFTShift` put the frequency zero in the center.
! - `PowerSpectrum` and `Convolve` use the real transforms.
!
! A loop that runs the same transform many times should use a plan.
! `Initiate` makes an `FFTPlan_` once, and `Execute` or `Execute_` runs it.
!
! The complex and real transforms work for arrays of rank 1, 2 and 3.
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
USE BaseType, ONLY: FFTPlan_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: Convolve
PUBLIC :: DCT
PUBLIC :: DCT_
PUBLIC :: DEALLOCATE
PUBLIC :: Display
PUBLIC :: DST
PUBLIC :: DST_
PUBLIC :: Execute
PUBLIC :: Execute_
PUBLIC :: FFT
PUBLIC :: FFT_
PUBLIC :: FFTFreq
PUBLIC :: FFTShift
PUBLIC :: IDCT
PUBLIC :: IDCT_
PUBLIC :: IDST
PUBLIC :: IDST_
PUBLIC :: IFFT
PUBLIC :: IFFT_
PUBLIC :: IFFTShift
PUBLIC :: Initiate
PUBLIC :: IRFFT
PUBLIC :: IRFFT_
PUBLIC :: IsInitiated
PUBLIC :: PowerSpectrum
PUBLIC :: RFFT
PUBLIC :: RFFT_
PUBLIC :: RFFTFreq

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
! `ans` may be larger than the result.
! The routine writes `ans(1:tsize)` and returns `tsize`.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFT_test_1.F90)
!
! See also: [[FFT1]]

INTERFACE FFT_
  MODULE SUBROUTINE FFT_1(x, ans, tsize, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! data to transform
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:)
    !! result in `ans(1:tsize)`; SIZE(ans) >= SIZE(x)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:nrow, 1:ncol)` and returns `nrow` and `ncol`.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFT_test_2.F90)
!
! See also: [[FFT2]]

INTERFACE FFT_
  MODULE SUBROUTINE FFT_2(x, ans, nrow, ncol, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! data to transform
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :)
    !! result in `ans(1:nrow, 1:ncol)`; at least the shape of `x`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:dim1, 1:dim2, 1:dim3)`.
! It returns `dim1`, `dim2` and `dim3`.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFT_test_2.F90)
!
! See also: [[FFT3]]

INTERFACE FFT_
  MODULE SUBROUTINE FFT_3(x, ans, dim1, dim2, dim3, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! data to transform
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :, :)
    !! result in `ans(1:dim1, 1:dim2, 1:dim3)`; at least the shape of `x`
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent written along the first dimension of `ans`
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent written along the second dimension of `ans`
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent written along the third dimension of `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:tsize)` and returns `tsize`.
!
! Examples
!
! - [test 1](|base|FFT/examples/IFFT_test_1.F90)
!
! See also: [[IFFT1]]

INTERFACE IFFT_
  MODULE SUBROUTINE IFFT_1(x, ans, tsize, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! spectrum to transform back
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:)
    !! result in `ans(1:tsize)`; SIZE(ans) >= SIZE(x)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:nrow, 1:ncol)` and returns `nrow` and `ncol`.
!
! Examples
!
! - [test 1](|base|FFT/examples/IFFT_test_1.F90)
!
! See also: [[IFFT2]]

INTERFACE IFFT_
  MODULE SUBROUTINE IFFT_2(x, ans, nrow, ncol, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! spectrum to transform back
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :)
    !! result in `ans(1:nrow, 1:ncol)`; at least the shape of `x`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:dim1, 1:dim2, 1:dim3)`.
! It returns `dim1`, `dim2` and `dim3`.
!
! Examples
!
! - [test 1](|base|FFT/examples/IFFT_test_1.F90)
!
! See also: [[IFFT3]]

INTERFACE IFFT_
  MODULE SUBROUTINE IFFT_3(x, ans, dim1, dim2, dim3, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! spectrum to transform back
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :, :)
    !! result in `ans(1:dim1, 1:dim2, 1:dim3)`; at least the shape of `x`
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent written along the first dimension of `ans`
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent written along the second dimension of `ans`
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent written along the third dimension of `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:tsize)` and returns `tsize`.
!
! Examples
!
! - [test 1](|base|FFT/examples/RFFT_test_1.F90)
!
! See also: [[RFFT1]]

INTERFACE RFFT_
  MODULE SUBROUTINE RFFT_1(x, ans, tsize, scale)
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data to transform, SIZE(x) = n
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:)
    !! half spectrum in `ans(1:n/2 + 1)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:nrow, 1:ncol)` and returns `nrow` and `ncol`.
!
! Examples
!
! - [test 1](|base|FFT/examples/RFFT_test_1.F90)
!
! See also: [[RFFT2]]

INTERFACE RFFT_
  MODULE SUBROUTINE RFFT_2(x, ans, nrow, ncol, scale)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! real data to transform, shape `(n1, n2)`
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :)
    !! half spectrum in `ans(1:n1/2 + 1, 1:n2)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:dim1, 1:dim2, 1:dim3)`.
! It returns `dim1`, `dim2` and `dim3`.
!
! Examples
!
! - [test 1](|base|FFT/examples/RFFT_test_1.F90)
!
! See also: [[RFFT3]]

INTERFACE RFFT_
  MODULE SUBROUTINE RFFT_3(x, ans, dim1, dim2, dim3, scale)
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! real data to transform, shape `(n1, n2, n3)`
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :, :)
    !! half spectrum in `ans(1:n1/2 + 1, 1:n2, 1:n3)`
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent written along the first dimension of `ans`
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent written along the second dimension of `ans`
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent written along the third dimension of `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:tsize)` and returns `tsize`.
! The argument `n` is the length of the result, as in [[IRFFT1]].
!
! Examples
!
! - [test 1](|base|FFT/examples/IRFFT_test_1.F90)
!
! See also: [[IRFFT1]]

INTERFACE IRFFT_
  MODULE SUBROUTINE IRFFT_1(x, n, ans, tsize, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! half spectrum, SIZE(x) = SIZE(ans)/2 + 1
    INTEGER(I4B), INTENT(IN) :: n
    !! length of the real result
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! real result in `ans(1:n)`; SIZE(ans) >= n
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:nrow, 1:ncol)` and returns `nrow` and `ncol`.
! The argument `n` is the length of the first dimension of the result.
!
! Examples
!
! - [test 1](|base|FFT/examples/IRFFT_test_1.F90)
!
! See also: [[IRFFT2]]

INTERFACE IRFFT_
  MODULE SUBROUTINE IRFFT_2(x, n, ans, nrow, ncol, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! half spectrum, shape `(n/2 + 1, n2)`
    INTEGER(I4B), INTENT(IN) :: n
    !! length of the first dimension of the result
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! real result in `ans(1:n, 1:n2)`, n2 = SIZE(x, 2)
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `ans`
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
! `ans` may be larger than the result.
! The routine writes `ans(1:dim1, 1:dim2, 1:dim3)`.
! It returns `dim1`, `dim2` and `dim3`.
! The argument `n` is the length of the first dimension of the result.
!
! Examples
!
! - [test 1](|base|FFT/examples/IRFFT_test_1.F90)
!
! See also: [[IRFFT3]]

INTERFACE IRFFT_
  MODULE SUBROUTINE IRFFT_3(x, n, ans, dim1, dim2, dim3, scale)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! half spectrum, shape `(n/2 + 1, n2, n3)`
    INTEGER(I4B), INTENT(IN) :: n
    !! length of the first dimension of the result
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! real result in `ans(1:n, 1:n2, 1:n3)`
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent written along the first dimension of `ans`
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent written along the second dimension of `ans`
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent written along the third dimension of `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
  END SUBROUTINE IRFFT_3
END INTERFACE IRFFT_

!----------------------------------------------------------------------------
!                                                                   FFTFreq
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Frequencies of the entries of a complex transform
!
! Returns the frequency of each entry of `FFT(x)` for `n` samples.
! The samples are `d` apart, for example `d` seconds.
! Then the frequencies are in cycles per unit of `d`.
!
! The first half holds `0, 1, 2, ...` divided by `n * d`.
! The second half holds the negative frequencies `..., -2, -1`, divided
! by `n * d`.
! For angular frequencies, multiply the result by `2 * Pi`.
!
! Returns:
!   ans : REAL(DFP) - frequency of each of the `n` entries
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTFreq_test_1.F90)
!   even and odd `n`
!
! See also: [[RFFTFreq]], [[FFTShift]]

INTERFACE FFTFreq
  MODULE FUNCTION FFTFreq1(n, d) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of samples
    REAL(DFP), OPTIONAL, INTENT(IN) :: d
    !! distance between two samples; default 1
    REAL(DFP) :: ans(n)
    !! frequency of each entry of the transform
  END FUNCTION FFTFreq1
END INTERFACE FFTFreq

!----------------------------------------------------------------------------
!                                                                  RFFTFreq
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Frequencies of the entries of a real transform
!
! Returns the frequency of each entry of `RFFT(x)` for `n` samples.
! The samples are `d` apart.
! The result holds `0, 1, ..., n/2` divided by `n * d`.
!
! Returns:
!   ans : REAL(DFP) - frequency of each of the `n/2 + 1` entries
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTFreq_test_1.F90)
!
! See also: [[FFTFreq]], [[RFFT]]

INTERFACE RFFTFreq
  MODULE FUNCTION RFFTFreq1(n, d) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of samples
    REAL(DFP), OPTIONAL, INTENT(IN) :: d
    !! distance between two samples; default 1
    REAL(DFP) :: ans(n / 2 + 1)
    !! frequency of each entry of the half spectrum
  END FUNCTION RFFTFreq1
END INTERFACE RFFTFreq

!----------------------------------------------------------------------------
!                                                                  FFTShift
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Moves the frequency zero to the center of a real vector
!
! Reorders the output of `FFT` or `FFTFreq` from the lowest to the
! highest frequency.
! The frequency zero moves from the first entry to entry `n/2 + 1`.
! This is useful for plots of a spectrum.
!
! The routine rotates the entries by `n/2`.
! [[IFFTShift]] undoes it, also for odd `n`.
!
! Returns:
!   ans : REAL(DFP) - reordered copy of `x`
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTShift_test_1.F90)
!   vectors and matrices, even and odd sizes
!
! See also: [[IFFTShift]], [[FFTFreq]]

INTERFACE FFTShift
  MODULE FUNCTION FFTShift1(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! entries in the order of `FFT`
    REAL(DFP) :: ans(SIZE(x))
    !! entries from the lowest to the highest frequency
  END FUNCTION FFTShift1
END INTERFACE FFTShift

!----------------------------------------------------------------------------
!                                                                  FFTShift
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Moves the frequency zero to the center of a complex vector
!
! Works as [[FFTShift1]] for a complex vector.
!
! Returns:
!   ans : COMPLEX(DFPC) - reordered copy of `x`
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTShift_test_1.F90)
!
! See also: [[FFTShift1]]

INTERFACE FFTShift
  MODULE FUNCTION FFTShift2(x) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! entries in the order of `FFT`
    COMPLEX(DFPC) :: ans(SIZE(x))
    !! entries from the lowest to the highest frequency
  END FUNCTION FFTShift2
END INTERFACE FFTShift

!----------------------------------------------------------------------------
!                                                                  FFTShift
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Moves the frequency zero to the center of a real matrix
!
! Works as [[FFTShift1]] along both dimensions of a real matrix.
! The frequency `(0, 0)` moves to the entry `(n1/2 + 1, n2/2 + 1)`.
!
! Returns:
!   ans : REAL(DFP) - reordered copy of `x`
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTShift_test_1.F90)
!
! See also: [[FFTShift1]]

INTERFACE FFTShift
  MODULE FUNCTION FFTShift3(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! entries in the order of `FFT`
    REAL(DFP) :: ans(SIZE(x, 1), SIZE(x, 2))
    !! entries from the lowest to the highest frequency
  END FUNCTION FFTShift3
END INTERFACE FFTShift

!----------------------------------------------------------------------------
!                                                                  FFTShift
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Moves the frequency zero to the center of a complex matrix
!
! Works as [[FFTShift1]] along both dimensions of a complex matrix.
!
! Returns:
!   ans : COMPLEX(DFPC) - reordered copy of `x`
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTShift_test_1.F90)
!
! See also: [[FFTShift1]]

INTERFACE FFTShift
  MODULE FUNCTION FFTShift4(x) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! entries in the order of `FFT`
    COMPLEX(DFPC) :: ans(SIZE(x, 1), SIZE(x, 2))
    !! entries from the lowest to the highest frequency
  END FUNCTION FFTShift4
END INTERFACE FFTShift

!----------------------------------------------------------------------------
!                                                                 IFFTShift
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Undoes FFTShift for a real vector
!
! Moves the frequency zero back to the first entry.
! It undoes [[FFTShift1]], also for odd `n`.
!
! Returns:
!   ans : REAL(DFP) - entries in the order of `FFT`
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTShift_test_1.F90)
!
! See also: [[FFTShift]]

INTERFACE IFFTShift
  MODULE FUNCTION IFFTShift1(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! entries from the lowest to the highest frequency
    REAL(DFP) :: ans(SIZE(x))
    !! entries in the order of `FFT`
  END FUNCTION IFFTShift1
END INTERFACE IFFTShift

!----------------------------------------------------------------------------
!                                                                 IFFTShift
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Undoes FFTShift for a complex vector
!
! Works as [[IFFTShift1]] for a complex vector.
!
! Returns:
!   ans : COMPLEX(DFPC) - entries in the order of `FFT`
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTShift_test_1.F90)
!
! See also: [[IFFTShift1]]

INTERFACE IFFTShift
  MODULE FUNCTION IFFTShift2(x) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! entries from the lowest to the highest frequency
    COMPLEX(DFPC) :: ans(SIZE(x))
    !! entries in the order of `FFT`
  END FUNCTION IFFTShift2
END INTERFACE IFFTShift

!----------------------------------------------------------------------------
!                                                                 IFFTShift
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Undoes FFTShift for a real matrix
!
! Works as [[IFFTShift1]] along both dimensions of a real matrix.
!
! Returns:
!   ans : REAL(DFP) - entries in the order of `FFT`
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTShift_test_1.F90)
!
! See also: [[IFFTShift1]]

INTERFACE IFFTShift
  MODULE FUNCTION IFFTShift3(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! entries from the lowest to the highest frequency
    REAL(DFP) :: ans(SIZE(x, 1), SIZE(x, 2))
    !! entries in the order of `FFT`
  END FUNCTION IFFTShift3
END INTERFACE IFFTShift

!----------------------------------------------------------------------------
!                                                                 IFFTShift
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Undoes FFTShift for a complex matrix
!
! Works as [[IFFTShift1]] along both dimensions of a complex matrix.
!
! Returns:
!   ans : COMPLEX(DFPC) - entries in the order of `FFT`
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTShift_test_1.F90)
!
! See also: [[IFFTShift1]]

INTERFACE IFFTShift
  MODULE FUNCTION IFFTShift4(x) RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! entries from the lowest to the highest frequency
    COMPLEX(DFPC) :: ans(SIZE(x, 1), SIZE(x, 2))
    !! entries in the order of `FFT`
  END FUNCTION IFFTShift4
END INTERFACE IFFTShift

!----------------------------------------------------------------------------
!                                                             PowerSpectrum
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Squared magnitude of the half spectrum of a real vector
!
! Returns `ABS(RFFT(x, scale))**2`.
! Entry `k + 1` measures how strong the frequency `k` is in `x`.
! Use [[RFFTFreq]] to get the frequency of each entry.
!
! With `scale = TypeFFTOpt%forward`, a sine of amplitude `a` gives
! `a**2 / 4` at its frequency.
!
! Returns:
!   ans : REAL(DFP) - power of the frequencies `0` to `n/2`
!
! Examples
!
! - [test 1](|base|FFT/examples/PowerSpectrum_test_1.F90)
!   a sum of two sines
!
! See also: [[RFFT]], [[RFFTFreq]]

INTERFACE PowerSpectrum
  MODULE FUNCTION PowerSpectrum1(x, scale) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data, SIZE(x) = n
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    REAL(DFP) :: ans(SIZE(x) / 2 + 1)
    !! power of the frequencies `0` to `n/2`
  END FUNCTION PowerSpectrum1
END INTERFACE PowerSpectrum

!----------------------------------------------------------------------------
!                                                                  Convolve
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Linear convolution of two real vectors
!
! Returns the convolution of `a` and `b`.
! The result has `SIZE(a) + SIZE(b) - 1` entries.
! For example, it multiplies two polynomials whose coefficients are in
! `a` and `b`.
!
! The routine pads both vectors with zeros, and multiplies their
! transforms.
! The padding avoids the wrap around of a circular convolution.
! It takes `O(m log m)` operations, where `m` is the size of the result.
!
! Returns:
!   ans : REAL(DFP) - convolution, `SIZE(a) + SIZE(b) - 1` entries
!
! Formula:
!   $$ c_k = \sum_{j} a_j b_{k-j} $$
!
! Examples
!
! - [test 1](|base|FFT/examples/Convolve_test_1.F90)
!   compared with a direct sum
!
! See also: [[RFFT]], [[IRFFT]]

INTERFACE Convolve
  MODULE FUNCTION Convolve1(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first vector
    REAL(DFP), INTENT(IN) :: b(:)
    !! second vector
    REAL(DFP) :: ans(MAX(SIZE(a) + SIZE(b) - 1, 0))
    !! convolution of `a` and `b`
  END FUNCTION Convolve1
END INTERFACE Convolve

!----------------------------------------------------------------------------
!                                                                       DCT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Discrete cosine transform of a real vector
!
! Returns the discrete cosine transform of `x`, of type I to IV.
! The default is type II, which many texts call "the" DCT.
! The result is not scaled, as in FFTW.
! Use [[IDCT]] with the same type to get `x` back.
!
! Type I needs at least two entries.
! It gives the coefficients of a Chebyshev series from values at the
! Chebyshev points.
!
! Returns:
!   ans : REAL(DFP) - transform of `x`, same size as `x`
!
! Formula:
!   For $n$ entries, with $j, k = 0, \ldots, n-1$:
!   $$ \text{I}: Y_k = x_0 + (-1)^k x_{n-1}
!      + 2 \sum_{j=1}^{n-2} x_j \cos(\pi j k / (n-1)) $$
!   $$ \text{II}: Y_k = 2 \sum_{j=0}^{n-1} x_j
!      \cos(\pi (j + 1/2) k / n) $$
!   $$ \text{III}: Y_k = x_0
!      + 2 \sum_{j=1}^{n-1} x_j \cos(\pi j (k + 1/2) / n) $$
!   $$ \text{IV}: Y_k = 2 \sum_{j=0}^{n-1} x_j
!      \cos(\pi (j + 1/2) (k + 1/2) / n) $$
!
! Examples
!
! - [test 1](|base|FFT/examples/DCT_test_1.F90)
!   all four types, compared with the formulas
!
! See also: [[IDCT]], [[DST]], [[DCT_]]

INTERFACE DCT
  MODULE FUNCTION DCT1(x, dctType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dctType
    !! type 1 to 4, such as `TypeFFTOpt%type2`; default 2
    REAL(DFP) :: ans(SIZE(x))
    !! transform of `x`
  END FUNCTION DCT1
END INTERFACE DCT

!----------------------------------------------------------------------------
!                                                                      DCT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Discrete cosine transform, without allocation
!
! Computes the same transform as [[DCT1]].
! It writes the result into `ans`, which the caller allocates.
! `ans` may be larger than the result.
! The routine writes `ans(1:tsize)` and returns `tsize`.
!
! Examples
!
! - [test 1](|base|FFT/examples/DCT_test_1.F90)
!
! See also: [[DCT1]]

INTERFACE DCT_
  MODULE SUBROUTINE DCT_1(x, ans, tsize, dctType)
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! result in `ans(1:tsize)`; SIZE(ans) >= SIZE(x)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dctType
    !! type 1 to 4, such as `TypeFFTOpt%type2`; default 2
  END SUBROUTINE DCT_1
END INTERFACE DCT_

!----------------------------------------------------------------------------
!                                                                      IDCT
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse discrete cosine transform of a real vector
!
! Returns the vector whose [[DCT]] of the same type is `x`.
! The inverse of type II is type III, scaled by `1/(2n)`.
! The inverse of type III is type II, scaled by `1/(2n)`.
! Types I and IV are their own inverses, scaled by `1/(2(n-1))` and
! `1/(2n)`.
!
! Returns:
!   ans : REAL(DFP) - inverse transform of `x`, same size as `x`
!
! Examples
!
! - [test 1](|base|FFT/examples/DCT_test_1.F90)
!
! See also: [[DCT]], [[IDCT_]]

INTERFACE IDCT
  MODULE FUNCTION IDCT1(x, dctType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! cosine transform to undo
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dctType
    !! type 1 to 4 of the forward transform; default 2
    REAL(DFP) :: ans(SIZE(x))
    !! inverse transform of `x`
  END FUNCTION IDCT1
END INTERFACE IDCT

!----------------------------------------------------------------------------
!                                                                     IDCT_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse discrete cosine transform, without allocation
!
! Computes the same transform as [[IDCT1]].
! It writes the result into `ans`, which the caller allocates.
! `ans` may be larger than the result.
! The routine writes `ans(1:tsize)` and returns `tsize`.
!
! Examples
!
! - [test 1](|base|FFT/examples/DCT_test_1.F90)
!
! See also: [[IDCT1]]

INTERFACE IDCT_
  MODULE SUBROUTINE IDCT_1(x, ans, tsize, dctType)
    REAL(DFP), INTENT(IN) :: x(:)
    !! cosine transform to undo
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! result in `ans(1:tsize)`; SIZE(ans) >= SIZE(x)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dctType
    !! type 1 to 4 of the forward transform; default 2
  END SUBROUTINE IDCT_1
END INTERFACE IDCT_

!----------------------------------------------------------------------------
!                                                                       DST
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Discrete sine transform of a real vector
!
! Returns the discrete sine transform of `x`, of type I to IV.
! The default is type II.
! The result is not scaled, as in FFTW.
! Use [[IDST]] with the same type to get `x` back.
!
! Type I fits data that are zero at both ends, outside the vector.
! For example, it solves the Poisson equation with zero boundary
! values.
!
! Returns:
!   ans : REAL(DFP) - transform of `x`, same size as `x`
!
! Formula:
!   For $n$ entries, with $j, k = 0, \ldots, n-1$:
!   $$ \text{I}: Y_k = 2 \sum_{j=0}^{n-1} x_j
!      \sin(\pi (j + 1) (k + 1) / (n + 1)) $$
!   $$ \text{II}: Y_k = 2 \sum_{j=0}^{n-1} x_j
!      \sin(\pi (j + 1/2) (k + 1) / n) $$
!   $$ \text{III}: Y_k = (-1)^k x_{n-1}
!      + 2 \sum_{j=0}^{n-2} x_j \sin(\pi (j + 1) (k + 1/2) / n) $$
!   $$ \text{IV}: Y_k = 2 \sum_{j=0}^{n-1} x_j
!      \sin(\pi (j + 1/2) (k + 1/2) / n) $$
!
! Examples
!
! - [test 1](|base|FFT/examples/DST_test_1.F90)
!   all four types, compared with the formulas
!
! See also: [[IDST]], [[DCT]], [[DST_]]

INTERFACE DST
  MODULE FUNCTION DST1(x, dstType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dstType
    !! type 1 to 4, such as `TypeFFTOpt%type2`; default 2
    REAL(DFP) :: ans(SIZE(x))
    !! transform of `x`
  END FUNCTION DST1
END INTERFACE DST

!----------------------------------------------------------------------------
!                                                                      DST_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Discrete sine transform, without allocation
!
! Computes the same transform as [[DST1]].
! It writes the result into `ans`, which the caller allocates.
! `ans` may be larger than the result.
! The routine writes `ans(1:tsize)` and returns `tsize`.
!
! Examples
!
! - [test 1](|base|FFT/examples/DST_test_1.F90)
!
! See also: [[DST1]]

INTERFACE DST_
  MODULE SUBROUTINE DST_1(x, ans, tsize, dstType)
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! result in `ans(1:tsize)`; SIZE(ans) >= SIZE(x)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dstType
    !! type 1 to 4, such as `TypeFFTOpt%type2`; default 2
  END SUBROUTINE DST_1
END INTERFACE DST_

!----------------------------------------------------------------------------
!                                                                      IDST
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse discrete sine transform of a real vector
!
! Returns the vector whose [[DST]] of the same type is `x`.
! The inverse of type II is type III, scaled by `1/(2n)`.
! The inverse of type III is type II, scaled by `1/(2n)`.
! Types I and IV are their own inverses, scaled by `1/(2(n+1))` and
! `1/(2n)`.
!
! Returns:
!   ans : REAL(DFP) - inverse transform of `x`, same size as `x`
!
! Examples
!
! - [test 1](|base|FFT/examples/DST_test_1.F90)
!
! See also: [[DST]], [[IDST_]]

INTERFACE IDST
  MODULE FUNCTION IDST1(x, dstType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! sine transform to undo
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dstType
    !! type 1 to 4 of the forward transform; default 2
    REAL(DFP) :: ans(SIZE(x))
    !! inverse transform of `x`
  END FUNCTION IDST1
END INTERFACE IDST

!----------------------------------------------------------------------------
!                                                                     IDST_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Inverse discrete sine transform, without allocation
!
! Computes the same transform as [[IDST1]].
! It writes the result into `ans`, which the caller allocates.
! `ans` may be larger than the result.
! The routine writes `ans(1:tsize)` and returns `tsize`.
!
! Examples
!
! - [test 1](|base|FFT/examples/DST_test_1.F90)
!
! See also: [[IDST1]]

INTERFACE IDST_
  MODULE SUBROUTINE IDST_1(x, ans, tsize, dstType)
    REAL(DFP), INTENT(IN) :: x(:)
    !! sine transform to undo
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! result in `ans(1:tsize)`; SIZE(ans) >= SIZE(x)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dstType
    !! type 1 to 4 of the forward transform; default 2
  END SUBROUTINE IDST_1
END INTERFACE IDST_

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Makes a reusable plan for one transform of one shape
!
! Makes the FFTW plan of `obj` and its work arrays.
! Then [[Execute]] can run the transform many times.
! If `obj` already holds a plan, the routine frees it first.
!
! The argument `dims` is the shape of the transform.
! For `rfft` and `irfft`, it is the shape of the real data.
! Its size is the rank, 1 to 3.
!
! The argument `planner` sets how hard FFTW looks for a fast plan.
! With `estimate`, the plan is ready at once.
! With `measure` or `patient`, FFTW times several plans first.
! This pays off when the plan runs many times.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!   all four transforms, reused in a loop
!
! See also: [[Execute]], [[Execute_]], [[FFTPlan_]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate(obj, dims, transform, scale, planner)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan to make
    INTEGER(I4B), INTENT(IN) :: dims(:)
    !! shape of the transform, SIZE(dims) = 1 to 3
    INTEGER(I4B), INTENT(IN) :: transform
    !! `TypeFFTOpt%fft`, `%ifft`, `%rfft` or `%irfft`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! scaling, a value of `TypeFFTOpt`; default `TypeFFTOpt%backward`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: planner
    !! `TypeFFTOpt%estimate` (default), `%measure` or `%patient`
  END SUBROUTINE obj_Initiate
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a complex plan on a vector, no allocation
!
! Runs the plan of `obj` on `x`, and writes the result into `ans`.
! The plan must be `fft` or `ifft` of rank 1.
! The result equals that of [[FFT]] or [[IFFT]] with the same `scale`.
!
! `ans` may be larger than the result.
! The routine writes `ans(1:tsize)` and returns `tsize`.
! It never allocates.
!
! The other overloads of `Execute_` work the same way.
! The types and ranks of `x` and `ans` must fit the plan.
! Matrices return `nrow` and `ncol`.
! Rank 3 arrays return `dim1`, `dim2` and `dim3`.
!
! | Plan | `x` | `ans` |
! |---|---|---|
! | `fft`, `ifft` | complex | complex, same shape |
! | `rfft` | real | complex, first dimension `n/2 + 1` |
! | `irfft` | complex, first dimension `n/2 + 1` | real |
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[Initiate]], [[Execute]], [[FFT_]]

INTERFACE Execute_
  MODULE SUBROUTINE obj_Execute_1(obj, x, ans, tsize)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `fft` or `ifft`, rank 1
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! data
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:)
    !! result, SIZE(ans) >= SIZE(x)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
  END SUBROUTINE obj_Execute_1
END INTERFACE Execute_

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a complex plan on a matrix, no allocation
!
! Works as [[obj_Execute_1]] for a plan of `fft` or `ifft`, rank 2.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[obj_Execute_1]]

INTERFACE Execute_
  MODULE SUBROUTINE obj_Execute_2(obj, x, ans, nrow, ncol)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `fft` or `ifft`, rank 2
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! data
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :)
    !! result, at least the shape of `x`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `ans`
  END SUBROUTINE obj_Execute_2
END INTERFACE Execute_

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a complex plan on a rank 3 array, no allocation
!
! Works as [[obj_Execute_1]] for a plan of `fft` or `ifft`, rank 3.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[obj_Execute_1]]

INTERFACE Execute_
  MODULE SUBROUTINE obj_Execute_3(obj, x, ans, dim1, dim2, dim3)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `fft` or `ifft`, rank 3
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! data
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :, :)
    !! result, at least the shape of `x`
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of dimension 1 written to `ans`
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of dimension 2 written to `ans`
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of dimension 3 written to `ans`
  END SUBROUTINE obj_Execute_3
END INTERFACE Execute_

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a real to half spectrum plan on a vector, no allocation
!
! Works as [[obj_Execute_1]] for a plan of `rfft`, rank 1.
! The result equals that of [[RFFT]].
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[obj_Execute_1]]

INTERFACE Execute_
  MODULE SUBROUTINE obj_Execute_4(obj, x, ans, tsize)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `rfft`, rank 1
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data, SIZE(x) = n
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:)
    !! half spectrum, SIZE(ans) >= n/2 + 1
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
  END SUBROUTINE obj_Execute_4
END INTERFACE Execute_

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a real to half spectrum plan on a matrix, no allocation
!
! Works as [[obj_Execute_1]] for a plan of `rfft`, rank 2.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[obj_Execute_1]]

INTERFACE Execute_
  MODULE SUBROUTINE obj_Execute_5(obj, x, ans, nrow, ncol)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `rfft`, rank 2
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! real data, shape `(n1, n2)`
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :)
    !! half spectrum, at least `(n1/2 + 1, n2)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `ans`
  END SUBROUTINE obj_Execute_5
END INTERFACE Execute_

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a real to half spectrum plan on a rank 3 array, no allocation
!
! Works as [[obj_Execute_1]] for a plan of `rfft`, rank 3.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[obj_Execute_1]]

INTERFACE Execute_
  MODULE SUBROUTINE obj_Execute_6(obj, x, ans, dim1, dim2, dim3)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `rfft`, rank 3
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! real data, shape `(n1, n2, n3)`
    COMPLEX(DFPC), INTENT(INOUT) :: ans(:, :, :)
    !! half spectrum, at least `(n1/2 + 1, n2, n3)`
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of dimension 1 written to `ans`
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of dimension 2 written to `ans`
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of dimension 3 written to `ans`
  END SUBROUTINE obj_Execute_6
END INTERFACE Execute_

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a half spectrum to real plan on a vector, no allocation
!
! Works as [[obj_Execute_1]] for a plan of `irfft`, rank 1.
! The result equals that of [[IRFFT]].
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[obj_Execute_1]]

INTERFACE Execute_
  MODULE SUBROUTINE obj_Execute_7(obj, x, ans, tsize)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `irfft`, rank 1
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! half spectrum, SIZE(x) = n/2 + 1
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! real result, SIZE(ans) >= n
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
  END SUBROUTINE obj_Execute_7
END INTERFACE Execute_

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a half spectrum to real plan on a matrix, no allocation
!
! Works as [[obj_Execute_1]] for a plan of `irfft`, rank 2.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[obj_Execute_1]]

INTERFACE Execute_
  MODULE SUBROUTINE obj_Execute_8(obj, x, ans, nrow, ncol)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `irfft`, rank 2
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! half spectrum, shape `(n1/2 + 1, n2)`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! real result, at least `(n1, n2)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `ans`
  END SUBROUTINE obj_Execute_8
END INTERFACE Execute_

!----------------------------------------------------------------------------
!                                                                  Execute_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a half spectrum to real plan on a rank 3 array, no allocation
!
! Works as [[obj_Execute_1]] for a plan of `irfft`, rank 3.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[obj_Execute_1]]

INTERFACE Execute_
  MODULE SUBROUTINE obj_Execute_9(obj, x, ans, dim1, dim2, dim3)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `irfft`, rank 3
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! half spectrum, shape `(n1/2 + 1, n2, n3)`
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! real result, at least `(n1, n2, n3)`
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of dimension 1 written to `ans`
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of dimension 2 written to `ans`
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of dimension 3 written to `ans`
  END SUBROUTINE obj_Execute_9
END INTERFACE Execute_

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a complex plan on a vector
!
! Runs the plan of `obj` on `x`, and returns the result in `ans`.
! The plan must be `fft` or `ifft` of rank 1.
! The routine allocates `ans` to the shape of the result.
! It reallocates `ans` only if its shape differs.
! In a loop, the allocation happens once.
!
! The other overloads of `Execute` work the same way.
! The types and ranks of `x` and `ans` must fit the plan.
! The table of [[obj_Execute_1]] lists them.
!
! `Execute` is a subroutine, not a function.
! Plans of `fft` and `irfft` take the same `x`.
! Only the type of the result tells them apart.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFTPlan_test_2.F90)
!
! See also: [[Initiate]], [[Execute_]], [[FFT]]

INTERFACE Execute
  MODULE SUBROUTINE obj_Execute1(obj, x, ans)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `fft` or `ifft`, rank 1
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! data
    COMPLEX(DFPC), ALLOCATABLE, INTENT(INOUT) :: ans(:)
    !! result, same size as `x`
  END SUBROUTINE obj_Execute1
END INTERFACE Execute

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a complex plan on a matrix
!
! Works as [[obj_Execute1]] for a plan of `fft` or `ifft`, rank 2.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFTPlan_test_2.F90)
!
! See also: [[obj_Execute1]]

INTERFACE Execute
  MODULE SUBROUTINE obj_Execute2(obj, x, ans)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `fft` or `ifft`, rank 2
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! data
    COMPLEX(DFPC), ALLOCATABLE, INTENT(INOUT) :: ans(:, :)
    !! result, same shape as `x`
  END SUBROUTINE obj_Execute2
END INTERFACE Execute

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a complex plan on a rank 3 array
!
! Works as [[obj_Execute1]] for a plan of `fft` or `ifft`, rank 3.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFTPlan_test_2.F90)
!
! See also: [[obj_Execute1]]

INTERFACE Execute
  MODULE SUBROUTINE obj_Execute3(obj, x, ans)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `fft` or `ifft`, rank 3
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! data
    COMPLEX(DFPC), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :)
    !! result, same shape as `x`
  END SUBROUTINE obj_Execute3
END INTERFACE Execute

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a real to half spectrum plan on a vector
!
! Works as [[obj_Execute1]] for a plan of `rfft`, rank 1.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFTPlan_test_2.F90)
!
! See also: [[obj_Execute1]]

INTERFACE Execute
  MODULE SUBROUTINE obj_Execute4(obj, x, ans)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `rfft`, rank 1
    REAL(DFP), INTENT(IN) :: x(:)
    !! real data, SIZE(x) = n
    COMPLEX(DFPC), ALLOCATABLE, INTENT(INOUT) :: ans(:)
    !! half spectrum of size n/2 + 1
  END SUBROUTINE obj_Execute4
END INTERFACE Execute

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a real to half spectrum plan on a matrix
!
! Works as [[obj_Execute1]] for a plan of `rfft`, rank 2.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFTPlan_test_2.F90)
!
! See also: [[obj_Execute1]]

INTERFACE Execute
  MODULE SUBROUTINE obj_Execute5(obj, x, ans)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `rfft`, rank 2
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! real data, shape `(n1, n2)`
    COMPLEX(DFPC), ALLOCATABLE, INTENT(INOUT) :: ans(:, :)
    !! half spectrum of shape `(n1/2 + 1, n2)`
  END SUBROUTINE obj_Execute5
END INTERFACE Execute

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a real to half spectrum plan on a rank 3 array
!
! Works as [[obj_Execute1]] for a plan of `rfft`, rank 3.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFTPlan_test_2.F90)
!
! See also: [[obj_Execute1]]

INTERFACE Execute
  MODULE SUBROUTINE obj_Execute6(obj, x, ans)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `rfft`, rank 3
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! real data, shape `(n1, n2, n3)`
    COMPLEX(DFPC), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :)
    !! half spectrum, shape `(n1/2 + 1, n2, n3)`
  END SUBROUTINE obj_Execute6
END INTERFACE Execute

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a half spectrum to real plan on a vector
!
! Works as [[obj_Execute1]] for a plan of `irfft`, rank 1.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFTPlan_test_2.F90)
!
! See also: [[obj_Execute1]]

INTERFACE Execute
  MODULE SUBROUTINE obj_Execute7(obj, x, ans)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `irfft`, rank 1
    COMPLEX(DFPC), INTENT(IN) :: x(:)
    !! half spectrum, SIZE(x) = n/2 + 1
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:)
    !! real result of size n
  END SUBROUTINE obj_Execute7
END INTERFACE Execute

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a half spectrum to real plan on a matrix
!
! Works as [[obj_Execute1]] for a plan of `irfft`, rank 2.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFTPlan_test_2.F90)
!
! See also: [[obj_Execute1]]

INTERFACE Execute
  MODULE SUBROUTINE obj_Execute8(obj, x, ans)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `irfft`, rank 2
    COMPLEX(DFPC), INTENT(IN) :: x(:, :)
    !! half spectrum, shape `(n1/2 + 1, n2)`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :)
    !! real result of shape `(n1, n2)`
  END SUBROUTINE obj_Execute8
END INTERFACE Execute

!----------------------------------------------------------------------------
!                                                                   Execute
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Runs a half spectrum to real plan on a rank 3 array
!
! Works as [[obj_Execute1]] for a plan of `irfft`, rank 3.
!
! Examples
!
! - [test 2](|base|FFT/examples/FFTPlan_test_2.F90)
!
! See also: [[obj_Execute1]]

INTERFACE Execute
  MODULE SUBROUTINE obj_Execute9(obj, x, ans)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan of `irfft`, rank 3
    COMPLEX(DFPC), INTENT(IN) :: x(:, :, :)
    !! half spectrum, shape `(n1/2 + 1, n2, n3)`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :)
    !! real result of shape `(n1, n2, n3)`
  END SUBROUTINE obj_Execute9
END INTERFACE Execute

!----------------------------------------------------------------------------
!                                                                DEALLOCATE
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Frees the plan and its work arrays
!
! Frees the FFTW plan of `obj` and its work arrays.
! Then `obj` is as before [[Initiate]].
! Calling it on an empty plan does nothing.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[Initiate]]

INTERFACE DEALLOCATE
  MODULE SUBROUTINE obj_Deallocate(obj)
    TYPE(FFTPlan_), INTENT(INOUT) :: obj
    !! plan to free
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                               IsInitiated
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Returns true if the plan is ready to run
!
! Returns true after [[Initiate]], and false after [[DEALLOCATE]].
!
! Returns:
!   ans : LOGICAL(LGT) - true if `obj` holds an FFTW plan
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)
!
! See also: [[Initiate]]

INTERFACE IsInitiated
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    TYPE(FFTPlan_), INTENT(IN) :: obj
    !! plan to check
    LOGICAL(LGT) :: ans
    !! true if `obj` holds an FFTW plan
  END FUNCTION obj_IsInitiated
END INTERFACE IsInitiated

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Prints the settings of a plan
!
! Prints `msg`, then the transform, the shape, the scaling and the
! planner of `obj`.
!
! Examples
!
! - [test 1](|base|FFT/examples/FFTPlan_test_1.F90)

INTERFACE Display
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    TYPE(FFTPlan_), INTENT(IN) :: obj
    !! plan to print
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit to write to; default `stdout`
  END SUBROUTINE obj_Display
END INTERFACE Display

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
