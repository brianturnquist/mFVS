!=========================================!
!   Add activities from keyword records   !
!=========================================!
! BASE $Id$
! External compatibility wrappers for OPNEWC_MOD's OPNEWC (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPNEWC(KODE,JOSTND,IREAD,IDT,IACTK,KEYWRD,KARD,IPRMPT,IRECNT,ICYC)
  use OPNEWC_MOD, only: OPNEWC_CHECKED => OPNEWC
  implicit none
  integer :: KODE
  integer :: JOSTND
  integer :: IREAD
  integer :: IDT
  integer :: IACTK
  character(len=8) :: KEYWRD
  character(len=10) :: KARD(12)
  integer :: IPRMPT
  integer :: IRECNT
  integer :: ICYC
  call OPNEWC_CHECKED(KODE,JOSTND,IREAD,IDT,IACTK,KEYWRD,KARD,IPRMPT,IRECNT,ICYC)
  return
end subroutine OPNEWC
