!===================================!
!   Retrieve scheduled activities   !
!===================================!
! BASE $Id$
! External compatibility wrappers for OPGET2_MOD's OPGET2 (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPGET2(IACTK,IDT,IYR1,IYR2,ISQNUM,MXPM,NPRMS,PRMS,KODE)
  use OPGET2_MOD, only: OPGET2_CHECKED => OPGET2
  implicit none
  integer :: IACTK
  integer :: IDT
  integer :: IYR1
  integer :: IYR2
  integer :: ISQNUM
  integer :: MXPM
  integer :: NPRMS
  real :: PRMS(MXPM)
  integer :: KODE
  call OPGET2_CHECKED(IACTK,IDT,IYR1,IYR2,ISQNUM,MXPM,NPRMS,PRMS,KODE)
  return
end subroutine OPGET2
