!===================!
!   estb : esplt1   !
!===================!
! ESTB $Id$
! External compatibility wrapper for ESPLT1_MOD's ESPLT1 (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine ESPLT1(ITREI,IMC1,NPNVRS,IPVARS)
  use ESPLT1_MOD, only: ESPLT1_CHECKED => ESPLT1
  implicit none
  integer :: ITREI
  integer :: IMC1
  integer :: NPNVRS
  integer :: IPVARS(NPNVRS)
  call ESPLT1_CHECKED(ITREI,IMC1,NPNVRS,IPVARS)
  return
end subroutine ESPLT1
