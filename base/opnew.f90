!========================!
!   Add new activities   !
!========================!
! BASE $Id$
! External compatibility wrappers for OPNEW_MOD's OPNEW and OPMODE (MOD13b).
! They keep the legacy external symbols and argument types for API clients and
! any caller not yet using the module.

subroutine OPNEW(KODE,IDT,IACTK,NPRMS,PRMS)
  use OPNEW_MOD, only: OPNEW_CHECKED => OPNEW
  implicit none
  integer :: KODE
  integer :: IDT
  integer :: IACTK
  integer :: NPRMS
  real :: PRMS(*)
  call OPNEW_CHECKED(KODE,IDT,IACTK,NPRMS,PRMS)
  return
end subroutine OPNEW

subroutine OPMODE(LMODE)
  use OPNEW_MOD, only: OPMODE_CHECKED => OPMODE
  implicit none
  logical :: LMODE
  call OPMODE_CHECKED(LMODE)
  return
end subroutine OPMODE
