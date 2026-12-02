!===================!
!   estb : esprin   !
!===================!
! ESTB $Id$
! External compatibility wrapper for ESPRIN_MOD's ESPRIN (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine ESPRIN(IACTK,IDSDAT,IRECNT,KEYWRD,ARRAY,LNOTBK,JOSTND,KARD)
  use ESPRIN_MOD, only: ESPRIN_CHECKED => ESPRIN
  implicit none
  integer :: IACTK
  integer :: IDSDAT
  integer :: IRECNT
  character(len=8) :: KEYWRD
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  integer :: JOSTND
  character(len=10) :: KARD(12)
  call ESPRIN_CHECKED(IACTK,IDSDAT,IRECNT,KEYWRD,ARRAY,LNOTBK,JOSTND,KARD)
  return
end subroutine ESPRIN
