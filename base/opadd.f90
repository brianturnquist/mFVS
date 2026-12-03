!==============================!
!   Add scheduled activities   !
!==============================!
! BASE $Id$
! External compatibility wrappers for OPADD_MOD's OPADD, OPREDT, OPCOPY, OPSCHD
! and OPINCR (MOD13b). They keep the legacy external symbols and argument types
! for API clients and any caller not yet using the module.

subroutine OPADD(IDT,IACTK,ISTUS,NPRMS,PRMS,KODE)
  use OPADD_MOD, only: OPADD_CHECKED => OPADD
  implicit none
  integer :: IDT
  integer :: IACTK
  integer :: ISTUS
  integer :: NPRMS
  real :: PRMS(NPRMS)
  integer :: KODE
  call OPADD_CHECKED(IDT,IACTK,ISTUS,NPRMS,PRMS,KODE)
  return
end subroutine OPADD

subroutine OPREDT(IACTK,IYR1,IYR2,NREDTS)
  use OPADD_MOD, only: OPREDT_CHECKED => OPREDT
  implicit none
  integer :: IACTK
  integer :: IYR1
  integer :: IYR2
  integer :: NREDTS
  call OPREDT_CHECKED(IACTK,IYR1,IYR2,NREDTS)
  return
end subroutine OPREDT

subroutine OPCOPY(IACTK,IYR1,IYR2,NCOPYS,KODE)
  use OPADD_MOD, only: OPCOPY_CHECKED => OPCOPY
  implicit none
  integer :: IACTK
  integer :: IYR1
  integer :: IYR2
  integer :: NCOPYS
  integer :: KODE
  call OPCOPY_CHECKED(IACTK,IYR1,IYR2,NCOPYS,KODE)
  return
end subroutine OPCOPY

subroutine OPSCHD(IDT,IP1,IP2,NSCHDS,KODE)
  use OPADD_MOD, only: OPSCHD_CHECKED => OPSCHD
  implicit none
  integer :: IDT
  integer :: IP1
  integer :: IP2
  integer :: NSCHDS
  integer :: KODE
  call OPSCHD_CHECKED(IDT,IP1,IP2,NSCHDS,KODE)
  return
end subroutine OPSCHD

subroutine OPINCR(IY,ICYC,NCYC)
  use OPADD_MOD, only: OPINCR_CHECKED => OPINCR
  implicit none
  integer :: IY(1)
  integer :: ICYC
  integer :: NCYC
  call OPINCR_CHECKED(IY,ICYC,NCYC)
  return
end subroutine OPINCR
