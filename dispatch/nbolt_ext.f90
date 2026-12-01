!==========================!
!   dispatch : nbolt_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrapper for NBOLT_MOD's NBOLT (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine NBOLT(ISPC,H,D,DBHMIN,BFMIND,SINDX,TOPDOB,BFTDOB,JOSTND,DEBUG,IHT1,IHT2)
  use NBOLT_MOD, only: NBOLT_CHECKED => NBOLT
  implicit none
  include 'PRGPRM.f90'
  integer :: ISPC
  real :: H
  real :: D
  real :: DBHMIN(MAXSP)
  real :: BFMIND(MAXSP)
  real :: SINDX
  real :: TOPDOB
  real :: BFTDOB
  integer :: JOSTND
  logical :: DEBUG
  integer :: IHT1
  integer :: IHT2
  call NBOLT_CHECKED(ISPC,H,D,DBHMIN,BFMIND,SINDX,TOPDOB,BFTDOB,JOSTND,DEBUG,IHT1,IHT2)
  return
end subroutine NBOLT
