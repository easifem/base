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
!

SUBMODULE(StringUtility) Methods
USE GlobalData, ONLY: CHAR_BSLASH, CHAR_DOT, CHAR_FSLASH, CHAR_SLASH
USE ISO_FORTRAN_ENV, ONLY: IOSTAT_END

IMPLICIT NONE

! the file separators; on macOS and Linux both are /
CHARACTER(*), PARAMETER :: SEPS = CHAR_SLASH//CHAR_FSLASH

CONTAINS

!----------------------------------------------------------------------------
!                                                                  Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE StringVectorDeallocate
! DEALLOCATE also frees the allocatable components of the entries
IF (ALLOCATED(obj)) DEALLOCATE (obj)
END PROCEDURE StringVectorDeallocate

!----------------------------------------------------------------------------
!                                                                 PathDir
!----------------------------------------------------------------------------

MODULE PROCEDURE PathDir
INTEGER(I4B) :: n, k

n = LEN_TRIM(path)
IF (n .EQ. 0) THEN
  ans = "."
  RETURN
END IF

! remove trailing separators, but keep a root separator
DO WHILE (n .GT. 1)
  IF (.NOT. IsSep(path(n:n))) EXIT
  n = n - 1
END DO

IF (n .EQ. 1 .AND. IsSep(path(1:1))) THEN
  ans = path(1:1)
  RETURN
END IF

k = SCAN(path(1:n), SEPS, back=.TRUE.)

! no separator in the path
IF (k .EQ. 0) THEN
  ans = "."
  RETURN
END IF

! remove the separators before the last element
DO WHILE (k .GT. 1)
  IF (.NOT. IsSep(path(k - 1:k - 1))) EXIT
  k = k - 1
END DO

! /abc type pattern
IF (k .EQ. 1) THEN
  ans = path(1:1)
  RETURN
END IF

ans = path(1:k - 1)
END PROCEDURE PathDir

!----------------------------------------------------------------------------
!                                                                 PathBase
!----------------------------------------------------------------------------

MODULE PROCEDURE PathBase
INTEGER(I4B) :: n, k

n = LEN_TRIM(path)
IF (n .EQ. 0) THEN
  ans = "."
  RETURN
END IF

! remove trailing separators, but keep a root separator
DO WHILE (n .GT. 1)
  IF (.NOT. IsSep(path(n:n))) EXIT
  n = n - 1
END DO

k = 0
IF (n .GT. 1) k = SCAN(path(1:n), SEPS, back=.TRUE.)
ans = path(k + 1:n)
END PROCEDURE PathBase

!----------------------------------------------------------------------------
!                                                                 PathJoin
!----------------------------------------------------------------------------

MODULE PROCEDURE PathJoin1
ans = JoinTwo(TRIM(path1), TRIM(path2))
END PROCEDURE PathJoin1

!----------------------------------------------------------------------------
!                                                                 PathJoin
!----------------------------------------------------------------------------

MODULE PROCEDURE PathJoin2
INTEGER(I4B) :: ii

ans = ""
DO ii = 1, SIZE(paths)
  ans = JoinTwo(ans, TRIM(paths(ii)%chars()))
END DO
END PROCEDURE PathJoin2

!----------------------------------------------------------------------------
!                                                                 UpperCase
!----------------------------------------------------------------------------

MODULE PROCEDURE UpperCase_Char
ans = chars
CALL ToUpperCase_Char(ans)
END PROCEDURE UpperCase_Char

!----------------------------------------------------------------------------
!                                                                ToUpperCase
!----------------------------------------------------------------------------

MODULE PROCEDURE ToUpperCase_Char
INTEGER(I4B) :: i, diff
CHARACTER(1) :: c

diff = ICHAR('A') - ICHAR('a')
DO i = 1, LEN(chars)
  c = chars(i:i)
  IF (ICHAR(c) .GE. ICHAR('a') .AND. ICHAR(c) <= ICHAR('z')) THEN
    chars(i:i) = CHAR(ICHAR(c) + diff)
  END IF
END DO
END PROCEDURE ToUpperCase_Char

!----------------------------------------------------------------------------
!                                                                 LowerCase
!----------------------------------------------------------------------------

MODULE PROCEDURE LowerCase_Char
ans = chars
CALL ToLowerCase_Char(ans)
END PROCEDURE LowerCase_Char

!----------------------------------------------------------------------------
!                                                                ToLowerCase
!----------------------------------------------------------------------------

MODULE PROCEDURE ToLowerCase_Char
INTEGER(I4B) :: i, diff
CHARACTER(1) :: c
!>
diff = ICHAR('A') - ICHAR('a')
DO i = 1, LEN(chars)
  c = chars(i:i)
  IF (ICHAR(c) .GE. ICHAR('A') .AND. ICHAR(c) .LE. ICHAR('Z')) THEN
    chars(i:i) = CHAR(ICHAR(c) - diff)
  END IF
END DO
END PROCEDURE ToLowerCase_Char

!----------------------------------------------------------------------------
!                                                                isWhiteChar
!----------------------------------------------------------------------------

MODULE PROCEDURE isWhiteChar_char
INTEGER(I4B) :: ia
ia = IACHAR(char)
IF (ia .EQ. 32 .OR. ia .EQ. 9) THEN
  ans = .TRUE.
ELSE
  ans = .FALSE.
END IF
END PROCEDURE isWhiteChar_char

!----------------------------------------------------------------------------
!                                                                  isBlank
!----------------------------------------------------------------------------

MODULE PROCEDURE isBlank_chars
INTEGER(I4B) :: i
ans = .TRUE.
char_loop: DO i = 1, LEN(chars)
  IF (.NOT. isWhiteChar(chars(i:i))) THEN
    ans = .FALSE.
    EXIT char_loop
  END IF
END DO char_loop
END PROCEDURE isBlank_chars

!----------------------------------------------------------------------------
!                                                               numMatchStr
!----------------------------------------------------------------------------

MODULE PROCEDURE numMatchStr_chars
INTEGER(I4B) :: i
ans = 0
IF (LEN(pattern) .EQ. 0) RETURN
DO i = 1, LEN(chars)
  IF (i + LEN(pattern) - 1 > LEN(chars)) EXIT
  IF (chars(i:i + LEN(pattern) - 1) == pattern) ans = ans + 1
END DO
END PROCEDURE numMatchStr_chars

!----------------------------------------------------------------------------
!                                                                numStrings
!----------------------------------------------------------------------------

MODULE PROCEDURE numStrings_chars
INTEGER(I4B) :: i, wordStart
LOGICAL(LGT) :: hasStar
CHARACTER(1) :: c, quote
CHARACTER(1), PARAMETER :: tab = ACHAR(9)

ans = 0
! Position of the first character of the current word, 0 between words
wordStart = 0
hasStar = .FALSE.
! The opening quote while inside a quoted substring, otherwise a blank.
! A doubled quote closes the substring and opens it again at once, so it
! stays in the same word.
quote = ' '

DO i = 1, LEN_TRIM(chars)
  c = chars(i:i)

  IF (quote .EQ. ' ' .AND. (c .EQ. ' ' .OR. c .EQ. tab)) THEN
    wordStart = 0

  ELSE
    IF (wordStart .EQ. 0) THEN
      wordStart = i
      hasStar = .FALSE.
      ans = ans + 1
    END IF

    IF (quote .NE. ' ') THEN
      IF (c .EQ. quote) quote = ' '
    ELSE IF (c .EQ. "'" .OR. c .EQ. '"') THEN
      quote = c
    ELSE IF (c .EQ. '*' .AND. .NOT. hasStar) THEN
      hasStar = .TRUE.
      ans = ans + GetRepeatCount(chars(wordStart:i - 1)) - 1
    END IF
  END IF
END DO

! A quoted substring is not closed
IF (quote .EQ. "'") ans = -1
IF (quote .EQ. '"') ans = -2

CONTAINS

! Returns the repeat count in the text before `*`. The result is 1 if the
! text is not a positive integer without a sign.
PURE FUNCTION GetRepeatCount(prefix) RESULT(nrepeat)
  CHARACTER(*), INTENT(IN) :: prefix
  INTEGER(I4B) :: nrepeat
  INTEGER(I4B) :: ioerr
  CHARACTER(256) :: iomsg

  nrepeat = 1
  IF (LEN(prefix) .EQ. 0) RETURN
  IF (VERIFY(prefix, "0123456789") .NE. 0) RETURN

  READ (prefix, *, IOSTAT=ioerr, IOMSG=iomsg) nrepeat
  IF (ioerr .NE. 0) nrepeat = 1
  nrepeat = MAX(nrepeat, 1_I4B)
END FUNCTION GetRepeatCount

END PROCEDURE numStrings_chars

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE isPresent_chars
ans = MERGE(INDEX(chars, pattern) > 0, .FALSE., &
  & (LEN(pattern) > 0 .AND. LEN(chars) > 0))
END PROCEDURE isPresent_chars

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE strFind_chars
INTEGER(I4B) :: i, n
n = 0
ALLOCATE (indices(numMatchStr(chars, pattern)))
IF (LEN(pattern) .EQ. 0) RETURN
DO i = 1, LEN(chars)
  IF (i + LEN(pattern) - 1 > LEN(chars)) EXIT
  IF (chars(i:i + LEN(pattern) - 1) == pattern) THEN
    n = n + 1
    indices(n) = i
  END IF
END DO
END PROCEDURE strFind_chars

!----------------------------------------------------------------------------
!                                                        FindReplace
!----------------------------------------------------------------------------

MODULE PROCEDURE FindReplace_chars
! work string of fixed length; the result is written into it once,
! so the cost is linear in LEN(chars)
CHARACTER(LEN(chars)) :: res
INTEGER(I4B) :: ii, slen, flen, clen, rlen, n, m
LOGICAL(LGT) :: fits, isMatch

! the trailing blanks of chars are padding, so do not search them
slen = LEN_TRIM(chars)
flen = LEN(findp)
clen = LEN(chars)
rlen = LEN(repp)
IF (PRESENT(isok)) isok = .TRUE.
IF (flen .EQ. 0) RETURN

! scan from left to right; after a match continue after it, so
! overlapping matches such as "aa" in "aaa" are replaced once.
! n is the length of the result so far; the part of the result
! beyond clen is not stored, and if it is not blank the result
! does not fit
res = ''
n = 0
fits = .TRUE.
ii = 1
scan_loop: DO WHILE (ii .LE. slen)
  isMatch = .FALSE.
  IF (ii + flen - 1 .LE. slen) isMatch = chars(ii:ii + flen - 1) .EQ. findp

  IF (isMatch) THEN
    m = MIN(rlen, MAX(clen - n, 0_I4B))
    IF (m .GT. 0) res(n + 1:n + m) = repp(1:m)
    IF (m .LT. rlen) THEN
      IF (LEN_TRIM(repp(m + 1:rlen)) .GT. 0) fits = .FALSE.
    END IF
    n = n + rlen
    ii = ii + flen
  ELSE
    IF (n .LT. clen) THEN
      res(n + 1:n + 1) = chars(ii:ii)
    ELSE IF (chars(ii:ii) .NE. ' ') THEN
      fits = .FALSE.
    END IF
    n = n + 1
    ii = ii + 1
  END IF
END DO scan_loop

! if the result does not fit, chars is not changed
IF (fits) THEN
  chars = res
ELSE
  IF (PRESENT(isok)) isok = .FALSE.
END IF
END PROCEDURE FindReplace_chars

!----------------------------------------------------------------------------
!                                                                  getField
!----------------------------------------------------------------------------

MODULE PROCEDURE getField_chars
INTEGER(I4B) :: j, ioerr
CHARACTER(LEN(chars)) :: temp, temp2, skip
CHARACTER(256) :: msg
! Stands for a slash during the READ. It is a control character, which is
! not in normal text.
CHARACTER(1), PARAMETER :: placeholder = ACHAR(1)

field = ""
IF (i < 1 .OR. LEN_TRIM(chars) .EQ. 0) THEN
  IF (PRESENT(ierr)) ierr = IOSTAT_END
  RETURN
END IF

temp = chars

! A slash ends a list-directed READ, so change the slashes to a
! placeholder. A backslash can be in the text, so do not use it.
CALL FindReplace(temp, CHAR_FSLASH, placeholder)

! The READ decides what a field is, and ends with an error if there are
! fewer than i fields. An empty field, as in "a,,b", does not change
! temp2, so the fields before field i go to another variable.
temp2 = ''
READ (temp, *, IOSTAT=ioerr, IOMSG=msg) (skip, j=1, i - 1), temp2

IF (ioerr .EQ. 0) THEN
  CALL FindReplace(temp2, placeholder, CHAR_FSLASH)
  field = TRIM(temp2)
END IF

IF (PRESENT(ierr)) ierr = ioerr
END PROCEDURE getField_chars

!----------------------------------------------------------------------------
!                                                                  SlashRep
!----------------------------------------------------------------------------

MODULE PROCEDURE SlashRep_chars
INTEGER(I4B) :: i
DO i = 1, LEN_TRIM(chars)
#ifdef WIN32
  IF (chars(i:i) == CHAR_FSLASH) chars(i:i) = CHAR_SLASH
#else
  IF (chars(i:i) == CHAR_BSLASH) chars(i:i) = CHAR_SLASH
#endif
END DO
END PROCEDURE SlashRep_chars

!----------------------------------------------------------------------------
!                                                              getFileParts
!----------------------------------------------------------------------------

MODULE PROCEDURE getFileParts_chars
CHARACTER(LEN(chars)) :: name
INTEGER(I4B) :: i
CALL getPath_chars(chars, path)

! fname can be too short for the name with its extension, so remove the
! extension before the copy to fname
CALL getFileName_chars(chars, name)
i = ExtensionDot(name)
IF (i .EQ. 0) i = LEN(name) + 1
fname = name(1:i - 1)
CALL getFileNameExt_chars(chars, ext)
END PROCEDURE getFileParts_chars

!----------------------------------------------------------------------------
!                                                                   getPath
!----------------------------------------------------------------------------

MODULE PROCEDURE getPath_chars
CHARACTER(LEN(chars)) :: chars2
INTEGER(I4B) :: i
!>
chars2 = chars
CALL SlashRep(chars2)
path = ''
DO i = LEN_TRIM(chars2), 1, -1
  IF (chars2(i:i) .EQ. CHAR_SLASH) THEN
    path = chars2(1:i)
    EXIT
  END IF
END DO
END PROCEDURE getPath_chars

!----------------------------------------------------------------------------
!                                                               getExtension
!----------------------------------------------------------------------------

MODULE PROCEDURE getExtension_chars
INTEGER(I4B) :: d

d = ExtensionDot(char)
IF (d .EQ. 0) THEN
  ext = ""
ELSE
  ext = char(d + 1:LEN_TRIM(char))
END IF
END PROCEDURE getExtension_chars

!----------------------------------------------------------------------------
!                                                              getFileName
!----------------------------------------------------------------------------

MODULE PROCEDURE getFileName_chars
CHARACTER(LEN(chars)) :: chars2
INTEGER(I4B) :: i
chars2 = chars
CALL SlashRep(chars2)
fname = chars
DO i = LEN_TRIM(chars2), 1, -1
  IF (chars2(i:i) .EQ. CHAR_SLASH) THEN
    fname = chars2(i + 1:LEN_TRIM(chars2))
    EXIT
  END IF
END DO
END PROCEDURE getFileName_chars

!----------------------------------------------------------------------------
!                                                            getFileNameExt
!----------------------------------------------------------------------------

MODULE PROCEDURE getFileNameExt_chars
CHARACTER(LEN(chars)) :: chars2
INTEGER(I4B) :: i

chars2 = chars
CALL SlashRep(chars2)
ext = ''
i = ExtensionDot(chars2)
IF (i .GT. 0) ext = chars2(i:)
END PROCEDURE getFileNameExt_chars

!----------------------------------------------------------------------------
!                                                              ExtensionDot
!----------------------------------------------------------------------------

! position in chars of the dot of the extension, 0 if there is none; only
! the last element of the path counts, without its leading dots, so
! ".bashrc", "." and ".." have no extension
PURE FUNCTION ExtensionDot(chars) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: chars
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: n, k, first

  n = LEN_TRIM(chars)
  k = SCAN(chars(1:n), SEPS, back=.TRUE.)

  ans = 0
  ! the first character that is not a dot
  first = VERIFY(chars(k + 1:n), CHAR_DOT)
  IF (first .EQ. 0) RETURN

  k = k + first
  ans = INDEX(chars(k:n), CHAR_DOT, back=.TRUE.)
  IF (ans .GT. 0) ans = ans + k - 1
END FUNCTION ExtensionDot

!----------------------------------------------------------------------------
!                                                                     IsSep
!----------------------------------------------------------------------------

! true if c is a file separator; on Windows both / and \ are separators
PURE FUNCTION IsSep(c) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: c
  LOGICAL(LGT) :: ans
  ans = (c .EQ. CHAR_SLASH) .OR. (c .EQ. CHAR_FSLASH)
END FUNCTION IsSep

!----------------------------------------------------------------------------
!                                                                   JoinTwo
!----------------------------------------------------------------------------

! join a and b with exactly one separator; an empty part is skipped
PURE FUNCTION JoinTwo(a, b) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: a
  CHARACTER(*), INTENT(IN) :: b
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: na, ib

  IF (LEN(a) .EQ. 0) THEN
    ans = b
    RETURN
  END IF

  IF (LEN(b) .EQ. 0) THEN
    ans = a
    RETURN
  END IF

  ! separators at the end of a, but keep a root separator
  na = LEN(a)
  DO WHILE (na .GT. 1)
    IF (.NOT. IsSep(a(na:na))) EXIT
    na = na - 1
  END DO

  ! separators at the start of b
  ib = VERIFY(b, SEPS)
  IF (ib .EQ. 0) THEN
    ans = a(1:na)
    RETURN
  END IF

  IF (IsSep(a(na:na))) THEN
    ans = a(1:na)//b(ib:)
  ELSE
    ans = a(1:na)//CHAR_SLASH//b(ib:)
  END IF
END FUNCTION JoinTwo

END SUBMODULE Methods
