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
! summary: Frequencies, shifts, power spectrum and convolution

SUBMODULE(FFT_Method) UtilityMethods
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                   FFTFreq
!----------------------------------------------------------------------------

MODULE PROCEDURE FFTFreq1
INTEGER(I4B) :: i, k
REAL(DFP) :: denom

denom = REAL(n, DFP)
IF (PRESENT(d)) denom = denom * d

DO i = 0, n - 1
  k = i
  IF (i .GT. (n - 1) / 2) k = i - n
  ans(i + 1) = REAL(k, DFP) / denom
END DO
END PROCEDURE FFTFreq1

!----------------------------------------------------------------------------
!                                                                  RFFTFreq
!----------------------------------------------------------------------------

MODULE PROCEDURE RFFTFreq1
INTEGER(I4B) :: i
REAL(DFP) :: denom

denom = REAL(n, DFP)
IF (PRESENT(d)) denom = denom * d

DO i = 0, n / 2
  ans(i + 1) = REAL(i, DFP) / denom
END DO
END PROCEDURE RFFTFreq1

!----------------------------------------------------------------------------
!                                                                  FFTShift
!----------------------------------------------------------------------------

MODULE PROCEDURE FFTShift1
ans = CSHIFT(x, -(SIZE(x) / 2))
END PROCEDURE FFTShift1

!----------------------------------------------------------------------------
!                                                                  FFTShift
!----------------------------------------------------------------------------

MODULE PROCEDURE FFTShift2
ans = CSHIFT(x, -(SIZE(x) / 2))
END PROCEDURE FFTShift2

!----------------------------------------------------------------------------
!                                                                  FFTShift
!----------------------------------------------------------------------------

MODULE PROCEDURE FFTShift3
ans = CSHIFT(CSHIFT(x, -(SIZE(x, 1) / 2), dim=1), -(SIZE(x, 2) / 2), dim=2)
END PROCEDURE FFTShift3

!----------------------------------------------------------------------------
!                                                                  FFTShift
!----------------------------------------------------------------------------

MODULE PROCEDURE FFTShift4
ans = CSHIFT(CSHIFT(x, -(SIZE(x, 1) / 2), dim=1), -(SIZE(x, 2) / 2), dim=2)
END PROCEDURE FFTShift4

!----------------------------------------------------------------------------
!                                                                 IFFTShift
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFTShift1
ans = CSHIFT(x, SIZE(x) / 2)
END PROCEDURE IFFTShift1

!----------------------------------------------------------------------------
!                                                                 IFFTShift
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFTShift2
ans = CSHIFT(x, SIZE(x) / 2)
END PROCEDURE IFFTShift2

!----------------------------------------------------------------------------
!                                                                 IFFTShift
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFTShift3
ans = CSHIFT(CSHIFT(x, SIZE(x, 1) / 2, dim=1), SIZE(x, 2) / 2, dim=2)
END PROCEDURE IFFTShift3

!----------------------------------------------------------------------------
!                                                                 IFFTShift
!----------------------------------------------------------------------------

MODULE PROCEDURE IFFTShift4
ans = CSHIFT(CSHIFT(x, SIZE(x, 1) / 2, dim=1), SIZE(x, 2) / 2, dim=2)
END PROCEDURE IFFTShift4

!----------------------------------------------------------------------------
!                                                             PowerSpectrum
!----------------------------------------------------------------------------

MODULE PROCEDURE PowerSpectrum1
ans = ABS(RFFT(x, scale=scale))**2
END PROCEDURE PowerSpectrum1

!----------------------------------------------------------------------------
!                                                                  Convolve
!----------------------------------------------------------------------------

MODULE PROCEDURE Convolve1
INTEGER(I4B) :: m
REAL(DFP), ALLOCATABLE :: pa(:), pb(:)

m = SIZE(ans)
IF (m .EQ. 0) RETURN

! zero padding to the length of the result avoids the wrap around
ALLOCATE (pa(m), pb(m))
pa = 0.0_DFP
pb = 0.0_DFP
pa(1:SIZE(a)) = a
pb(1:SIZE(b)) = b

ans = IRFFT(RFFT(pa) * RFFT(pb), m)
DEALLOCATE (pa, pb)
END PROCEDURE Convolve1

END SUBMODULE UtilityMethods
