!===========================!
!   dispatch : execon_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for EXECON_MOD's ECSETP, ECSTATUS, ECHARV,
! ECCALC, ECIN, ECKEY, ECINIT, ECNGET, ECNPUT, ECVOL, GETISPRETENDACTIVE (SP08
! + MOD14). They keep the legacy external symbol and argument types for callers
! outside the model and for callers not using the module. They are kept apart
! from the module so that no file uses a module it defines.
subroutine ECSETP(IY)
  use EXECON_MOD, only: ECSETP_CHECKED => ECSETP
  implicit none
  integer, intent(in) :: IY(*)
  call ECSETP_CHECKED(IY)
  return
end subroutine ECSETP

subroutine ECSTATUS(ICYC,NCYC,IY,BEFORECUTS)
  use EXECON_MOD, only: ECSTATUS_CHECKED => ECSTATUS
  implicit none
  integer, intent(in) :: ICYC
  integer, intent(in) :: NCYC
  integer, intent(in) :: IY(NCYC)
  integer, intent(in) :: BEFORECUTS
  call ECSTATUS_CHECKED(ICYC,NCYC,IY,BEFORECUTS)
  return
end subroutine ECSTATUS

subroutine ECHARV(BFPERTREE,DBH,FT3PERTREE,GROSPC,PREM2,SPID,TREEID,ICYC,IY)
  use EXECON_MOD, only: ECHARV_CHECKED => ECHARV
  implicit none
  include 'PRGPRM.f90'
  real, intent(in) :: BFPERTREE
  real, intent(in) :: DBH
  real, intent(in) :: FT3PERTREE
  real, intent(in) :: GROSPC
  real :: PREM2
  integer, intent(in) :: SPID
  integer, intent(in) :: TREEID
  integer, intent(in) :: ICYC
  integer, intent(in) :: IY(MAXCY1)
  call ECHARV_CHECKED(BFPERTREE,DBH,FT3PERTREE,GROSPC,PREM2,SPID,TREEID,ICYC,IY)
  return
end subroutine ECHARV

subroutine ECCALC(IY,ICYC,JSP,MGMID,NPLT,ITITLE)
  use EXECON_MOD, only: ECCALC_CHECKED => ECCALC
  implicit none
  include 'PRGPRM.f90'
  integer, intent(in) :: IY(MAXCY1)
  integer, intent(in) :: ICYC
  character(len=4), intent(in) :: JSP(MAXSP)
  character(len=4), intent(in) :: MGMID
  character(len=26), intent(in) :: NPLT
  character(len=72), intent(in) :: ITITLE
  call ECCALC_CHECKED(IY,ICYC,JSP,MGMID,NPLT,ITITLE)
  return
end subroutine ECCALC

subroutine ECIN(IRECNT,IREAD,JOSTND,NSP,ICYC,LKECHO,ISPGRP)
  use EXECON_MOD, only: ECIN_CHECKED => ECIN
  implicit none
  include 'PRGPRM.f90'
  integer, intent(inout) :: IRECNT
  integer, intent(inout) :: IREAD
  integer, intent(inout) :: JOSTND
  character(len=4), intent(in) :: NSP(MAXSP,3)
  integer, intent(inout) :: ICYC
  logical :: LKECHO
  integer, intent(in) :: ISPGRP(10,52)
  call ECIN_CHECKED(IRECNT,IREAD,JOSTND,NSP,ICYC,LKECHO,ISPGRP)
  return
end subroutine ECIN

subroutine ECKEY(ACTIVITYID,KEYWORD)
  use EXECON_MOD, only: ECKEY_CHECKED => ECKEY
  implicit none
  integer :: ACTIVITYID
  character(len=8) :: KEYWORD
  call ECKEY_CHECKED(ACTIVITYID,KEYWORD)
  return
end subroutine ECKEY

subroutine ECINIT()
  use EXECON_MOD, only: ECINIT_CHECKED => ECINIT
  implicit none
  call ECINIT_CHECKED()
  return
end subroutine ECINIT

subroutine ECNGET(WK3,IPNT,ILIMIT)
  use EXECON_MOD, only: ECNGET_CHECKED => ECNGET
  implicit none
  include 'PRGPRM.f90'
  real :: WK3(MAXTRE)
  integer :: IPNT
  integer :: ILIMIT
  call ECNGET_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine ECNGET

subroutine ECNPUT(WK3,IPNT,ILIMIT)
  use EXECON_MOD, only: ECNPUT_CHECKED => ECNPUT
  implicit none
  include 'PRGPRM.f90'
  real :: WK3(MAXTRE)
  integer :: IPNT
  integer :: ILIMIT
  call ECNPUT_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine ECNPUT

subroutine ECVOL(TREEID,LOGDIA,LOGVOL,ISCUBIC)
  use EXECON_MOD, only: ECVOL_CHECKED => ECVOL
  implicit none
  include 'PRGPRM.f90'
  include 'ECNCOM.f90'
  integer, intent(in) :: TREEID
  real, intent(in) :: LOGDIA(MAX_LOGS+1,3)
  real, intent(in) :: LOGVOL(7,MAX_LOGS)
  logical :: ISCUBIC
  call ECVOL_CHECKED(TREEID,LOGDIA,LOGVOL,ISCUBIC)
  return
end subroutine ECVOL

subroutine GETISPRETENDACTIVE(ISPRETEND)
  use EXECON_MOD, only: GETISPRETENDACTIVE_CHECKED => GETISPRETENDACTIVE
  implicit none
  logical, intent(out) :: ISPRETEND
  call GETISPRETENDACTIVE_CHECKED(ISPRETEND)
  return
end subroutine GETISPRETENDACTIVE
