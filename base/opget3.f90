!=============================================!
!   Retrieve scheduled activity expressions   !
!=============================================!
! BASE $Id$
! External compatibility wrappers for OPGET3_MOD's OPGET3 (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPGET3(IACTK,IDT,IYR1,IYR2,ISQNUM,MXPM,NPRMS,PRMS,KODE)
  use OPGET3_MOD, only: OPGET3_CHECKED => OPGET3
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
  call OPGET3_CHECKED(IACTK,IDT,IYR1,IYR2,ISQNUM,MXPM,NPRMS,PRMS,KODE)
  return
end subroutine OPGET3
