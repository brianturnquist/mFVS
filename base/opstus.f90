!=====================================!
!   Check scheduled activity status   !
!=====================================!
! BASE $Id$
! External compatibility wrappers for OPSTUS_MOD's OPSTUS and OPEVAC (MOD13b).
! They keep the legacy external symbols and argument types for API clients and
! any caller not yet using the module.

subroutine OPSTUS(IACTK,IYR1,IYR2,ISQNUM,NTIMES,IDT,NPRMS,ISTAT,KODE)
  use OPSTUS_MOD, only: OPSTUS_CHECKED => OPSTUS
  implicit none
  integer :: IACTK
  integer :: IYR1
  integer :: IYR2
  integer :: ISQNUM
  integer :: NTIMES
  integer :: IDT
  integer :: NPRMS
  integer :: ISTAT
  integer :: KODE
  call OPSTUS_CHECKED(IACTK,IYR1,IYR2,ISQNUM,NTIMES,IDT,NPRMS,ISTAT,KODE)
  return
end subroutine OPSTUS

subroutine OPEVAC(IACTK,NTIMES)
  use OPSTUS_MOD, only: OPEVAC_CHECKED => OPEVAC
  implicit none
  integer :: IACTK
  integer :: NTIMES
  call OPEVAC_CHECKED(IACTK,NTIMES)
  return
end subroutine OPEVAC
