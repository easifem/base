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
!
! Derived from ARPACK, Copyright (c) 1996-2008 Rice University.
! Developed by D.C. Sorensen, R.B. Lehoucq, C. Yang, and K. Maschhoff.
! See src/modules/Arnoldi/LICENSE for the ARPACK (BSD) license.

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Interfaces of the LAPACK routines used by the Arnoldi solvers
!
! Most of these are auxiliary routines, which LAPACK95 does not cover. It has
! only `STEQR`, `TREVC` and `TRSEN`, in its module `F77_LAPACK`. They are
! here too, because LAPACK95 is optional in easifemBase. The solvers do not
! need it.
!
! The names follow `F77_BLAS`: `F77_` and the LAPACK name without its
! type letter.

MODULE LapackAuxUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE
PRIVATE

PUBLIC :: F77_GEQR2
PUBLIC :: F77_LAEV2
PUBLIC :: F77_LAHQR
PUBLIC :: F77_LANHS
PUBLIC :: F77_LANST
PUBLIC :: F77_LAPY2
PUBLIC :: F77_LARF
PUBLIC :: F77_LARFG
PUBLIC :: F77_LARNV
PUBLIC :: F77_LARTG
PUBLIC :: F77_LASCL
PUBLIC :: F77_LASR
PUBLIC :: F77_ORM2R
PUBLIC :: F77_STEQR
PUBLIC :: F77_TREVC
PUBLIC :: F77_TRSEN

!----------------------------------------------------------------------------
!                                                                  F77_LAPY2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Computes `SQRT(x**2 + y**2)` without overflow

INTERFACE F77_LAPY2
  PURE FUNCTION SLAPY2(x, y) &
    RESULT(ans)
    IMPORT :: REAL32
    REAL(REAL32), INTENT(IN) :: x, y
    REAL(REAL32) :: ans
  END FUNCTION SLAPY2

  PURE FUNCTION DLAPY2(x, y) &
    RESULT(ans)
    IMPORT :: REAL64
    REAL(REAL64), INTENT(IN) :: x, y
    REAL(REAL64) :: ans
  END FUNCTION DLAPY2
END INTERFACE F77_LAPY2

!----------------------------------------------------------------------------
!                                                                  F77_LASCL
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Multiplies a vector by `cto / cfrom` without overflow

INTERFACE F77_LASCL
  SUBROUTINE SLASCL(type, kl, ku, cfrom, cto, m, n, a, lda, info)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: type
    INTEGER(I4B), INTENT(IN) :: kl, ku, m, n, lda
    REAL(REAL32), INTENT(IN) :: cfrom, cto
    REAL(REAL32), INTENT(INOUT) :: a(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE SLASCL

  SUBROUTINE DLASCL(type, kl, ku, cfrom, cto, m, n, a, lda, info)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: type
    INTEGER(I4B), INTENT(IN) :: kl, ku, m, n, lda
    REAL(REAL64), INTENT(IN) :: cfrom, cto
    REAL(REAL64), INTENT(INOUT) :: a(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE DLASCL

  SUBROUTINE CLASCL(type, kl, ku, cfrom, cto, m, n, a, lda, info)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: type
    INTEGER(I4B), INTENT(IN) :: kl, ku, m, n, lda
    REAL(REAL32), INTENT(IN) :: cfrom, cto
    COMPLEX(REAL32), INTENT(INOUT) :: a(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE CLASCL

  SUBROUTINE ZLASCL(type, kl, ku, cfrom, cto, m, n, a, lda, info)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: type
    INTEGER(I4B), INTENT(IN) :: kl, ku, m, n, lda
    REAL(REAL64), INTENT(IN) :: cfrom, cto
    COMPLEX(REAL64), INTENT(INOUT) :: a(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE ZLASCL
END INTERFACE F77_LASCL

!----------------------------------------------------------------------------
!                                                                  F77_LARNV
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Fills a vector with random numbers

INTERFACE F77_LARNV
  SUBROUTINE SLARNV(idist, iseed, n, x)
    IMPORT :: I4B, REAL32
    INTEGER(I4B), INTENT(IN) :: idist, n
    INTEGER(I4B), INTENT(INOUT) :: iseed(4)
    REAL(REAL32), INTENT(OUT) :: x(*)
  END SUBROUTINE SLARNV

  SUBROUTINE DLARNV(idist, iseed, n, x)
    IMPORT :: I4B, REAL64
    INTEGER(I4B), INTENT(IN) :: idist, n
    INTEGER(I4B), INTENT(INOUT) :: iseed(4)
    REAL(REAL64), INTENT(OUT) :: x(*)
  END SUBROUTINE DLARNV

  SUBROUTINE CLARNV(idist, iseed, n, x)
    IMPORT :: I4B, REAL32
    INTEGER(I4B), INTENT(IN) :: idist, n
    INTEGER(I4B), INTENT(INOUT) :: iseed(4)
    COMPLEX(REAL32), INTENT(OUT) :: x(*)
  END SUBROUTINE CLARNV

  SUBROUTINE ZLARNV(idist, iseed, n, x)
    IMPORT :: I4B, REAL64
    INTEGER(I4B), INTENT(IN) :: idist, n
    INTEGER(I4B), INTENT(INOUT) :: iseed(4)
    COMPLEX(REAL64), INTENT(OUT) :: x(*)
  END SUBROUTINE ZLARNV
END INTERFACE F77_LARNV

!----------------------------------------------------------------------------
!                                                                  F77_LARTG
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Generates a plane rotation

INTERFACE F77_LARTG
  SUBROUTINE SLARTG(f, g, cs, sn, r)
    IMPORT :: REAL32
    REAL(REAL32), INTENT(IN) :: f, g
    REAL(REAL32), INTENT(OUT) :: cs
    REAL(REAL32), INTENT(OUT) :: sn, r
  END SUBROUTINE SLARTG

  SUBROUTINE DLARTG(f, g, cs, sn, r)
    IMPORT :: REAL64
    REAL(REAL64), INTENT(IN) :: f, g
    REAL(REAL64), INTENT(OUT) :: cs
    REAL(REAL64), INTENT(OUT) :: sn, r
  END SUBROUTINE DLARTG

  SUBROUTINE CLARTG(f, g, cs, sn, r)
    IMPORT :: REAL32
    COMPLEX(REAL32), INTENT(IN) :: f, g
    REAL(REAL32), INTENT(OUT) :: cs
    COMPLEX(REAL32), INTENT(OUT) :: sn, r
  END SUBROUTINE CLARTG

  SUBROUTINE ZLARTG(f, g, cs, sn, r)
    IMPORT :: REAL64
    COMPLEX(REAL64), INTENT(IN) :: f, g
    REAL(REAL64), INTENT(OUT) :: cs
    COMPLEX(REAL64), INTENT(OUT) :: sn, r
  END SUBROUTINE ZLARTG
END INTERFACE F77_LARTG

!----------------------------------------------------------------------------
!                                                                  F77_LANST
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Norm of a symmetric tridiagonal matrix

INTERFACE F77_LANST
  FUNCTION SLANST(norm, n, d, e) &
    RESULT(ans)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: norm
    INTEGER(I4B), INTENT(IN) :: n
    REAL(REAL32), INTENT(IN) :: d(*), e(*)
    REAL(REAL32) :: ans
  END FUNCTION SLANST

  FUNCTION DLANST(norm, n, d, e) &
    RESULT(ans)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: norm
    INTEGER(I4B), INTENT(IN) :: n
    REAL(REAL64), INTENT(IN) :: d(*), e(*)
    REAL(REAL64) :: ans
  END FUNCTION DLANST
END INTERFACE F77_LANST

!----------------------------------------------------------------------------
!                                                                  F77_LANHS
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Norm of an upper Hessenberg matrix

INTERFACE F77_LANHS
  FUNCTION SLANHS(norm, n, a, lda, work) &
    RESULT(ans)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: norm
    INTEGER(I4B), INTENT(IN) :: n, lda
    REAL(REAL32), INTENT(IN) :: a(lda, *)
    REAL(REAL32), INTENT(INOUT) :: work(*)
    REAL(REAL32) :: ans
  END FUNCTION SLANHS

  FUNCTION DLANHS(norm, n, a, lda, work) &
    RESULT(ans)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: norm
    INTEGER(I4B), INTENT(IN) :: n, lda
    REAL(REAL64), INTENT(IN) :: a(lda, *)
    REAL(REAL64), INTENT(INOUT) :: work(*)
    REAL(REAL64) :: ans
  END FUNCTION DLANHS

  FUNCTION CLANHS(norm, n, a, lda, work) &
    RESULT(ans)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: norm
    INTEGER(I4B), INTENT(IN) :: n, lda
    COMPLEX(REAL32), INTENT(IN) :: a(lda, *)
    REAL(REAL32), INTENT(INOUT) :: work(*)
    REAL(REAL32) :: ans
  END FUNCTION CLANHS

  FUNCTION ZLANHS(norm, n, a, lda, work) &
    RESULT(ans)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: norm
    INTEGER(I4B), INTENT(IN) :: n, lda
    COMPLEX(REAL64), INTENT(IN) :: a(lda, *)
    REAL(REAL64), INTENT(INOUT) :: work(*)
    REAL(REAL64) :: ans
  END FUNCTION ZLANHS
END INTERFACE F77_LANHS

!----------------------------------------------------------------------------
!                                                                  F77_LAEV2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Eigenvalues and vectors of a symmetric 2 by 2 matrix

INTERFACE F77_LAEV2
  SUBROUTINE SLAEV2(a, b, c, rt1, rt2, cs1, sn1)
    IMPORT :: REAL32
    REAL(REAL32), INTENT(IN) :: a, b, c
    REAL(REAL32), INTENT(OUT) :: rt1, rt2, cs1, sn1
  END SUBROUTINE SLAEV2

  SUBROUTINE DLAEV2(a, b, c, rt1, rt2, cs1, sn1)
    IMPORT :: REAL64
    REAL(REAL64), INTENT(IN) :: a, b, c
    REAL(REAL64), INTENT(OUT) :: rt1, rt2, cs1, sn1
  END SUBROUTINE DLAEV2
END INTERFACE F77_LAEV2

!----------------------------------------------------------------------------
!                                                                   F77_LASR
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Applies a sequence of plane rotations to a row vector

INTERFACE F77_LASR
  SUBROUTINE SLASR(side, pivot, direct, m, n, c, s, a, lda)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: side, pivot, direct
    INTEGER(I4B), INTENT(IN) :: m, n, lda
    REAL(REAL32), INTENT(IN) :: c(*), s(*)
    REAL(REAL32), INTENT(INOUT) :: a(*)
  END SUBROUTINE SLASR

  SUBROUTINE DLASR(side, pivot, direct, m, n, c, s, a, lda)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: side, pivot, direct
    INTEGER(I4B), INTENT(IN) :: m, n, lda
    REAL(REAL64), INTENT(IN) :: c(*), s(*)
    REAL(REAL64), INTENT(INOUT) :: a(*)
  END SUBROUTINE DLASR
END INTERFACE F77_LASR

!----------------------------------------------------------------------------
!                                                                  F77_STEQR
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Eigenvalues and vectors of a symmetric tridiagonal matrix

INTERFACE F77_STEQR
  SUBROUTINE SSTEQR(compz, n, d, e, z, ldz, work, info)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: compz
    INTEGER(I4B), INTENT(IN) :: n, ldz
    REAL(REAL32), INTENT(INOUT) :: d(*), e(*), z(ldz, *), work(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE SSTEQR

  SUBROUTINE DSTEQR(compz, n, d, e, z, ldz, work, info)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: compz
    INTEGER(I4B), INTENT(IN) :: n, ldz
    REAL(REAL64), INTENT(INOUT) :: d(*), e(*), z(ldz, *), work(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE DSTEQR
END INTERFACE F77_STEQR

!----------------------------------------------------------------------------
!                                                                  F77_GEQR2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: QR factorization

INTERFACE F77_GEQR2
  SUBROUTINE SGEQR2(m, n, a, lda, tau, work, info)
    IMPORT :: I4B, REAL32
    INTEGER(I4B), INTENT(IN) :: m, n, lda
    REAL(REAL32), INTENT(INOUT) :: a(lda, *), tau(*), work(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE SGEQR2

  SUBROUTINE DGEQR2(m, n, a, lda, tau, work, info)
    IMPORT :: I4B, REAL64
    INTEGER(I4B), INTENT(IN) :: m, n, lda
    REAL(REAL64), INTENT(INOUT) :: a(lda, *), tau(*), work(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE DGEQR2

  SUBROUTINE CGEQR2(m, n, a, lda, tau, work, info)
    IMPORT :: I4B, REAL32
    INTEGER(I4B), INTENT(IN) :: m, n, lda
    COMPLEX(REAL32), INTENT(INOUT) :: a(lda, *), tau(*), work(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE CGEQR2

  SUBROUTINE ZGEQR2(m, n, a, lda, tau, work, info)
    IMPORT :: I4B, REAL64
    INTEGER(I4B), INTENT(IN) :: m, n, lda
    COMPLEX(REAL64), INTENT(INOUT) :: a(lda, *), tau(*), work(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE ZGEQR2
END INTERFACE F77_GEQR2

!----------------------------------------------------------------------------
!                                                                  F77_ORM2R
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Multiplies a matrix by Q of a QR factorization

INTERFACE F77_ORM2R
  SUBROUTINE SORM2R(side, trans, m, n, k, a, lda, tau, c, ldc, work, info)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: side, trans
    INTEGER(I4B), INTENT(IN) :: m, n, k, lda, ldc
    REAL(REAL32), INTENT(INOUT) :: a(lda, *), c(ldc, *), work(*)
    REAL(REAL32), INTENT(IN) :: tau(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE SORM2R

  SUBROUTINE DORM2R(side, trans, m, n, k, a, lda, tau, c, ldc, work, info)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: side, trans
    INTEGER(I4B), INTENT(IN) :: m, n, k, lda, ldc
    REAL(REAL64), INTENT(INOUT) :: a(lda, *), c(ldc, *), work(*)
    REAL(REAL64), INTENT(IN) :: tau(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE DORM2R

  SUBROUTINE CUNM2R(side, trans, m, n, k, a, lda, tau, c, ldc, work, info)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: side, trans
    INTEGER(I4B), INTENT(IN) :: m, n, k, lda, ldc
    COMPLEX(REAL32), INTENT(INOUT) :: a(lda, *), c(ldc, *), work(*)
    COMPLEX(REAL32), INTENT(IN) :: tau(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE CUNM2R

  SUBROUTINE ZUNM2R(side, trans, m, n, k, a, lda, tau, c, ldc, work, info)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: side, trans
    INTEGER(I4B), INTENT(IN) :: m, n, k, lda, ldc
    COMPLEX(REAL64), INTENT(INOUT) :: a(lda, *), c(ldc, *), work(*)
    COMPLEX(REAL64), INTENT(IN) :: tau(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE ZUNM2R
END INTERFACE F77_ORM2R

!----------------------------------------------------------------------------
!                                                                  F77_LAHQR
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Schur factorization of an upper Hessenberg matrix

INTERFACE F77_LAHQR
  SUBROUTINE SLAHQR(wantt, wantz, n, ilo, ihi, h, ldh, wr, wi, iloz, &
            ihiz, z, ldz, info)
    IMPORT :: I4B, LGT, REAL32
    LOGICAL(LGT), INTENT(IN) :: wantt, wantz
    INTEGER(I4B), INTENT(IN) :: n, ilo, ihi, ldh, iloz, ihiz, ldz
    REAL(REAL32), INTENT(INOUT) :: h(ldh, *), z(ldz, *)
    REAL(REAL32), INTENT(INOUT) :: wr(*), wi(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE SLAHQR

  SUBROUTINE DLAHQR(wantt, wantz, n, ilo, ihi, h, ldh, wr, wi, iloz, &
            ihiz, z, ldz, info)
    IMPORT :: I4B, LGT, REAL64
    LOGICAL(LGT), INTENT(IN) :: wantt, wantz
    INTEGER(I4B), INTENT(IN) :: n, ilo, ihi, ldh, iloz, ihiz, ldz
    REAL(REAL64), INTENT(INOUT) :: h(ldh, *), z(ldz, *)
    REAL(REAL64), INTENT(INOUT) :: wr(*), wi(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE DLAHQR

  SUBROUTINE CLAHQR(wantt, wantz, n, ilo, ihi, h, ldh, w, iloz, ihiz, z, &
            ldz, info)
    IMPORT :: I4B, LGT, REAL32
    LOGICAL(LGT), INTENT(IN) :: wantt, wantz
    INTEGER(I4B), INTENT(IN) :: n, ilo, ihi, ldh, iloz, ihiz, ldz
    COMPLEX(REAL32), INTENT(INOUT) :: h(ldh, *), z(ldz, *)
    COMPLEX(REAL32), INTENT(INOUT) :: w(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE CLAHQR

  SUBROUTINE ZLAHQR(wantt, wantz, n, ilo, ihi, h, ldh, w, iloz, ihiz, z, &
            ldz, info)
    IMPORT :: I4B, LGT, REAL64
    LOGICAL(LGT), INTENT(IN) :: wantt, wantz
    INTEGER(I4B), INTENT(IN) :: n, ilo, ihi, ldh, iloz, ihiz, ldz
    COMPLEX(REAL64), INTENT(INOUT) :: h(ldh, *), z(ldz, *)
    COMPLEX(REAL64), INTENT(INOUT) :: w(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE ZLAHQR
END INTERFACE F77_LAHQR

!----------------------------------------------------------------------------
!                                                                  F77_TREVC
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Eigenvectors of an upper triangular Schur matrix

INTERFACE F77_TREVC
  SUBROUTINE STREVC(side, howmny, select, n, t, ldt, vl, ldvl, vr, ldvr, &
            mm, m, work, info)
    IMPORT :: I4B, LGT, REAL32
    CHARACTER(1), INTENT(IN) :: side, howmny
    LOGICAL(LGT), INTENT(INOUT) :: select(*)
    INTEGER(I4B), INTENT(IN) :: n, ldt, ldvl, ldvr, mm
    REAL(REAL32), INTENT(INOUT) :: t(ldt, *), vl(ldvl, *), vr(ldvr, *)
    REAL(REAL32), INTENT(INOUT) :: work(*)
    INTEGER(I4B), INTENT(OUT) :: m, info
  END SUBROUTINE STREVC

  SUBROUTINE DTREVC(side, howmny, select, n, t, ldt, vl, ldvl, vr, ldvr, &
            mm, m, work, info)
    IMPORT :: I4B, LGT, REAL64
    CHARACTER(1), INTENT(IN) :: side, howmny
    LOGICAL(LGT), INTENT(INOUT) :: select(*)
    INTEGER(I4B), INTENT(IN) :: n, ldt, ldvl, ldvr, mm
    REAL(REAL64), INTENT(INOUT) :: t(ldt, *), vl(ldvl, *), vr(ldvr, *)
    REAL(REAL64), INTENT(INOUT) :: work(*)
    INTEGER(I4B), INTENT(OUT) :: m, info
  END SUBROUTINE DTREVC

  SUBROUTINE CTREVC(side, howmny, select, n, t, ldt, vl, ldvl, vr, ldvr, &
            mm, m, work, rwork, info)
    IMPORT :: I4B, LGT, REAL32
    CHARACTER(1), INTENT(IN) :: side, howmny
    LOGICAL(LGT), INTENT(INOUT) :: select(*)
    INTEGER(I4B), INTENT(IN) :: n, ldt, ldvl, ldvr, mm
    COMPLEX(REAL32), INTENT(INOUT) :: t(ldt, *), vl(ldvl, *), vr(ldvr, *)
    COMPLEX(REAL32), INTENT(INOUT) :: work(*)
    REAL(REAL32), INTENT(INOUT) :: rwork(*)
    INTEGER(I4B), INTENT(OUT) :: m, info
  END SUBROUTINE CTREVC

  SUBROUTINE ZTREVC(side, howmny, select, n, t, ldt, vl, ldvl, vr, ldvr, &
            mm, m, work, rwork, info)
    IMPORT :: I4B, LGT, REAL64
    CHARACTER(1), INTENT(IN) :: side, howmny
    LOGICAL(LGT), INTENT(INOUT) :: select(*)
    INTEGER(I4B), INTENT(IN) :: n, ldt, ldvl, ldvr, mm
    COMPLEX(REAL64), INTENT(INOUT) :: t(ldt, *), vl(ldvl, *), vr(ldvr, *)
    COMPLEX(REAL64), INTENT(INOUT) :: work(*)
    REAL(REAL64), INTENT(INOUT) :: rwork(*)
    INTEGER(I4B), INTENT(OUT) :: m, info
  END SUBROUTINE ZTREVC
END INTERFACE F77_TREVC

!----------------------------------------------------------------------------
!                                                                  F77_TRSEN
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Reorders a Schur factorization

INTERFACE F77_TRSEN
  SUBROUTINE STRSEN(job, compq, select, n, t, ldt, q, ldq, wr, wi, m, s, &
            sep, work, lwork, iwork, liwork, info)
    IMPORT :: I4B, LGT, REAL32
    CHARACTER(1), INTENT(IN) :: job, compq
    LOGICAL(LGT), INTENT(IN) :: select(*)
    INTEGER(I4B), INTENT(IN) :: n, ldt, ldq, lwork, liwork
    REAL(REAL32), INTENT(INOUT) :: t(ldt, *), q(ldq, *), work(*)
    REAL(REAL32), INTENT(INOUT) :: wr(*), wi(*)
    REAL(REAL32), INTENT(OUT) :: s, sep
    INTEGER(I4B), INTENT(INOUT) :: iwork(*)
    INTEGER(I4B), INTENT(OUT) :: m, info
  END SUBROUTINE STRSEN

  SUBROUTINE DTRSEN(job, compq, select, n, t, ldt, q, ldq, wr, wi, m, s, &
            sep, work, lwork, iwork, liwork, info)
    IMPORT :: I4B, LGT, REAL64
    CHARACTER(1), INTENT(IN) :: job, compq
    LOGICAL(LGT), INTENT(IN) :: select(*)
    INTEGER(I4B), INTENT(IN) :: n, ldt, ldq, lwork, liwork
    REAL(REAL64), INTENT(INOUT) :: t(ldt, *), q(ldq, *), work(*)
    REAL(REAL64), INTENT(INOUT) :: wr(*), wi(*)
    REAL(REAL64), INTENT(OUT) :: s, sep
    INTEGER(I4B), INTENT(INOUT) :: iwork(*)
    INTEGER(I4B), INTENT(OUT) :: m, info
  END SUBROUTINE DTRSEN

  SUBROUTINE CTRSEN(job, compq, select, n, t, ldt, q, ldq, w, m, s, sep, &
            work, lwork, info)
    IMPORT :: I4B, LGT, REAL32
    CHARACTER(1), INTENT(IN) :: job, compq
    LOGICAL(LGT), INTENT(IN) :: select(*)
    INTEGER(I4B), INTENT(IN) :: n, ldt, ldq, lwork
    COMPLEX(REAL32), INTENT(INOUT) :: t(ldt, *), q(ldq, *), work(*)
    COMPLEX(REAL32), INTENT(INOUT) :: w(*)
    REAL(REAL32), INTENT(OUT) :: s, sep
    INTEGER(I4B), INTENT(OUT) :: m, info
  END SUBROUTINE CTRSEN

  SUBROUTINE ZTRSEN(job, compq, select, n, t, ldt, q, ldq, w, m, s, sep, &
            work, lwork, info)
    IMPORT :: I4B, LGT, REAL64
    CHARACTER(1), INTENT(IN) :: job, compq
    LOGICAL(LGT), INTENT(IN) :: select(*)
    INTEGER(I4B), INTENT(IN) :: n, ldt, ldq, lwork
    COMPLEX(REAL64), INTENT(INOUT) :: t(ldt, *), q(ldq, *), work(*)
    COMPLEX(REAL64), INTENT(INOUT) :: w(*)
    REAL(REAL64), INTENT(OUT) :: s, sep
    INTEGER(I4B), INTENT(OUT) :: m, info
  END SUBROUTINE ZTRSEN
END INTERFACE F77_TRSEN

!----------------------------------------------------------------------------
!                                                                  F77_LARFG
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Generates an elementary reflector

INTERFACE F77_LARFG
  SUBROUTINE SLARFG(n, alpha, x, incx, tau)
    IMPORT :: I4B, REAL32
    INTEGER(I4B), INTENT(IN) :: n, incx
    REAL(REAL32), INTENT(INOUT) :: alpha, x(*)
    REAL(REAL32), INTENT(OUT) :: tau
  END SUBROUTINE SLARFG

  SUBROUTINE DLARFG(n, alpha, x, incx, tau)
    IMPORT :: I4B, REAL64
    INTEGER(I4B), INTENT(IN) :: n, incx
    REAL(REAL64), INTENT(INOUT) :: alpha, x(*)
    REAL(REAL64), INTENT(OUT) :: tau
  END SUBROUTINE DLARFG
END INTERFACE F77_LARFG

!----------------------------------------------------------------------------
!                                                                   F77_LARF
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Applies an elementary reflector to a matrix

INTERFACE F77_LARF
  SUBROUTINE SLARF(side, m, n, v, incv, tau, c, ldc, work)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: side
    INTEGER(I4B), INTENT(IN) :: m, n, incv, ldc
    REAL(REAL32), INTENT(IN) :: v(*), tau
    REAL(REAL32), INTENT(INOUT) :: c(ldc, *), work(*)
  END SUBROUTINE SLARF

  SUBROUTINE DLARF(side, m, n, v, incv, tau, c, ldc, work)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: side
    INTEGER(I4B), INTENT(IN) :: m, n, incv, ldc
    REAL(REAL64), INTENT(IN) :: v(*), tau
    REAL(REAL64), INTENT(INOUT) :: c(ldc, *), work(*)
  END SUBROUTINE DLARF
END INTERFACE F77_LARF

END MODULE LapackAuxUtility
