!==============================!
!   Read stand policy labels   !
!==============================!
! BASE $Id$
! External compatibility wrappers for LBSPLR_MOD's LBSPLR (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LBSPLR(KEYWRD,JOSTND,IREAD,IRECNT,RECORD,KODE,LKECHO)
  use LBSPLR_MOD, only: LBSPLR_CHECKED => LBSPLR
  implicit none
  character(len=8) :: KEYWRD
  integer :: JOSTND
  integer :: IREAD
  integer :: IRECNT
  character(len=*) :: RECORD
  integer :: KODE
  logical :: LKECHO
  call LBSPLR_CHECKED(KEYWRD,JOSTND,IREAD,IRECNT,RECORD,KODE,LKECHO)
  return
end subroutine LBSPLR
