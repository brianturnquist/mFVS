!==========================!
!   dispatch : excov_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrappers for EXCOV_MOD's CVINIT, CVIN, CVGO, CVCNOP,
! CVBROW, CVOUT, CVKEY, CVGET, CVPUT (SP08 + MOD14). They keep the legacy
! external symbol and argument types for callers outside the model and for
! callers not using the module. They are kept apart from the module so that no
! file uses a module it defines.
subroutine CVINIT()
  use EXCOV_MOD, only: CVINIT_CHECKED => CVINIT
  implicit none
  call CVINIT_CHECKED()
  return
end subroutine CVINIT

subroutine CVIN(PASKEY,ARRAY,LNOTBK,LKECHO)
  use EXCOV_MOD, only: CVIN_CHECKED => CVIN
  implicit none
  character(len=8) :: PASKEY
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  logical :: LKECHO
  call CVIN_CHECKED(PASKEY,ARRAY,LNOTBK,LKECHO)
  return
end subroutine CVIN

subroutine CVGO(LCVATV)
  use EXCOV_MOD, only: CVGO_CHECKED => CVGO
  implicit none
  logical :: LCVATV
  call CVGO_CHECKED(LCVATV)
  return
end subroutine CVGO

subroutine CVCNOP(LTHIN)
  use EXCOV_MOD, only: CVCNOP_CHECKED => CVCNOP
  implicit none
  logical :: LTHIN
  call CVCNOP_CHECKED(LTHIN)
  return
end subroutine CVCNOP

subroutine CVBROW(LTHIN)
  use EXCOV_MOD, only: CVBROW_CHECKED => CVBROW
  implicit none
  logical :: LTHIN
  call CVBROW_CHECKED(LTHIN)
  return
end subroutine CVBROW

subroutine CVOUT()
  use EXCOV_MOD, only: CVOUT_CHECKED => CVOUT
  implicit none
  call CVOUT_CHECKED()
  return
end subroutine CVOUT

subroutine CVKEY(KEY,PASKEY)
  use EXCOV_MOD, only: CVKEY_CHECKED => CVKEY
  implicit none
  integer :: KEY
  character(len=8) :: PASKEY
  call CVKEY_CHECKED(KEY,PASKEY)
  return
end subroutine CVKEY

subroutine CVGET(WK3,IPNT,ILIMIT)
  use EXCOV_MOD, only: CVGET_CHECKED => CVGET
  implicit none
  include 'PRGPRM.f90'
  real :: WK3(MAXTRE)
  integer :: IPNT
  integer :: ILIMIT
  call CVGET_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine CVGET

subroutine CVPUT(WK3,IPNT,ILIMIT,ICYC,ITRN)
  use EXCOV_MOD, only: CVPUT_CHECKED => CVPUT
  implicit none
  include 'PRGPRM.f90'
  real :: WK3(MAXTRE)
  integer :: IPNT
  integer :: ILIMIT
  integer :: ICYC
  integer :: ITRN
  call CVPUT_CHECKED(WK3,IPNT,ILIMIT,ICYC,ITRN)
  return
end subroutine CVPUT
