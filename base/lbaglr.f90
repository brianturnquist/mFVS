!================================!
!   Read activity group labels   !
!================================!
! BASE $Id$
! External compatibility wrappers for LBAGLR_MOD's LBAGLR (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LBAGLR(KEYWRD,JOSTND,IREAD,IRECNT,RECORD,KODE)
  use LBAGLR_MOD, only: LBAGLR_CHECKED => LBAGLR
  implicit none
  character(len=8) :: KEYWRD
  integer :: JOSTND
  integer :: IREAD
  integer :: IRECNT
  character(len=*) :: RECORD
  integer :: KODE
  call LBAGLR_CHECKED(KEYWRD,JOSTND,IREAD,IRECNT,RECORD,KODE)
  return
end subroutine LBAGLR
