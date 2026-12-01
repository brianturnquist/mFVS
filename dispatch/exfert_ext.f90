!===========================!
!   dispatch : exfert_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for EXFERT_MOD's FFIN, FFERT (SP08 + MOD14).
! They keep the legacy external symbol and argument types for callers outside
! the model and for callers not using the module. They are kept apart from the
! module so that no file uses a module it defines.
subroutine FFIN(JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,ICYC,IREAD,LKECHO)
  use EXFERT_MOD, only: FFIN_CHECKED => FFIN
  implicit none
  integer :: JOSTND
  integer :: IRECNT
  character(len=8) :: KEYWRD
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  character(len=10) :: KARD(12)
  integer :: IPRMPT
  integer :: ICYC
  integer :: IREAD
  logical :: LKECHO
  call FFIN_CHECKED(JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,ICYC,IREAD,LKECHO)
  return
end subroutine FFIN

subroutine FFERT()
  use EXFERT_MOD, only: FFERT_CHECKED => FFERT
  implicit none
  call FFERT_CHECKED()
  return
end subroutine FFERT
