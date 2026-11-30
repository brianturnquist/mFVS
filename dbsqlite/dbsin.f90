!======================!
!   dbsqlite : dbsin   !
!======================!
! DBSQLITE $Id$
! External compatibility wrappers for DBSIN_MOD's DBSIN, DBSKEY, DBSWW and
! DBSIN_GETCMD (MOD11d). They keep the legacy external symbols and argument
! types for API clients and any caller not yet using the module.
subroutine DBSIN(KEYWRD,ARRAY,ISDSP,SDLO,SDHI,LNOTBK,LKECHO)
  use DBSIN_MOD, only: DBSIN_CHECKED => DBSIN
  implicit none
  character(len=*) :: KEYWRD
  real    :: ARRAY(*),SDLO,SDHI
  integer :: ISDSP
  logical :: LNOTBK(*),LKECHO
  call DBSIN_CHECKED(KEYWRD,ARRAY,ISDSP,SDLO,SDHI,LNOTBK,LKECHO)
  return
end subroutine DBSIN

subroutine DBSKEY(KEY,PASKEY)
  use DBSIN_MOD, only: DBSKEY_CHECKED => DBSKEY
  implicit none
  integer :: KEY
  character(len=8) :: PASKEY
  call DBSKEY_CHECKED(KEY,PASKEY)
  return
end subroutine DBSKEY

subroutine DBSWW(I1,I2,I3,I4)
  use DBSIN_MOD, only: DBSWW_CHECKED => DBSWW
  implicit none
  integer :: I1,I2,I3,I4
  call DBSWW_CHECKED(I1,I2,I3,I4)
  return
end subroutine DBSWW

subroutine DBSIN_GETCMD(INFILE,JOSTND,IRECNT,CMDBUF,KODE,LKECHO)
  use DBSIN_MOD, only: DBSIN_GETCMD_CHECKED => DBSIN_GETCMD
  implicit none
  integer :: INFILE,JOSTND,IRECNT,KODE
  character(len=*) :: CMDBUF
  logical :: LKECHO
  call DBSIN_GETCMD_CHECKED(INFILE,JOSTND,IRECNT,CMDBUF,KODE,LKECHO)
  return
end subroutine DBSIN_GETCMD
