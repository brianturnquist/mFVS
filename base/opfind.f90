!===============================!
!   Find scheduled activities   !
!===============================!
! BASE $Id$
! External compatibility wrappers for OPFIND_MOD's OPFIND, OPGET, OPGETC,
! OPCHPR, OPDONE, OPDEL1, OPDEL2 and OPDEL3 (MOD13b). They keep the legacy
! external symbols and argument types for API clients and any caller not yet
! using the module.

subroutine OPFIND(NMYA,MYACTS,NTODO)
  use OPFIND_MOD, only: OPFIND_CHECKED => OPFIND
  implicit none
  integer :: NMYA
  integer :: MYACTS(*)
  integer :: NTODO
  call OPFIND_CHECKED(NMYA,MYACTS,NTODO)
  return
end subroutine OPFIND

subroutine OPGET(ITODO1,MXPM,IDT,IACTK,NPRMS,PRMS)
  use OPFIND_MOD, only: OPGET_CHECKED => OPGET
  implicit none
  integer :: ITODO1
  integer :: MXPM
  integer :: IDT
  integer :: IACTK
  integer :: NPRMS
  real :: PRMS(*)
  call OPGET_CHECKED(ITODO1,MXPM,IDT,IACTK,NPRMS,PRMS)
  return
end subroutine OPGET

subroutine OPGETC(ITODO5,STR)
  use OPFIND_MOD, only: OPGETC_CHECKED => OPGETC
  implicit none
  integer :: ITODO5
  character(len=*) :: STR
  call OPGETC_CHECKED(ITODO5,STR)
  return
end subroutine OPGETC

subroutine OPCHPR(ITODO2,NPRMS1,PRMS)
  use OPFIND_MOD, only: OPCHPR_CHECKED => OPCHPR
  implicit none
  integer :: ITODO2
  integer :: NPRMS1
  real :: PRMS(*)
  call OPCHPR_CHECKED(ITODO2,NPRMS1,PRMS)
  return
end subroutine OPCHPR

subroutine OPDONE(ITODO3,IDT4)
  use OPFIND_MOD, only: OPDONE_CHECKED => OPDONE
  implicit none
  integer :: ITODO3
  integer :: IDT4
  call OPDONE_CHECKED(ITODO3,IDT4)
  return
end subroutine OPDONE

subroutine OPDEL1(ITODO4)
  use OPFIND_MOD, only: OPDEL1_CHECKED => OPDEL1
  implicit none
  integer :: ITODO4
  call OPDEL1_CHECKED(ITODO4)
  return
end subroutine OPDEL1

subroutine OPDEL2(IYR1,IYR2,IACTK,ISQNUM)
  use OPFIND_MOD, only: OPDEL2_CHECKED => OPDEL2
  implicit none
  integer :: IYR1
  integer :: IYR2
  integer :: IACTK
  integer :: ISQNUM
  call OPDEL2_CHECKED(IYR1,IYR2,IACTK,ISQNUM)
  return
end subroutine OPDEL2

subroutine OPDEL3(IACTK)
  use OPFIND_MOD, only: OPDEL3_CHECKED => OPDEL3
  implicit none
  integer :: IACTK
  call OPDEL3_CHECKED(IACTK)
  return
end subroutine OPDEL3
