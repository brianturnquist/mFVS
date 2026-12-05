!=======================!
!   dispatch : execon   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for the economics extension's entry points ECSETP,
! ECSTATUS, ECHARV, ECCALC, ECIN, ECKEY, ECINIT, ECNGET, ECNPUT, ECVOL and
! GETISPRETENDACTIVE (SP08 + MOD14). Callers import the names from this module,
! so the compiler checks their arguments. Each call goes to the implementation
! that the variant table binds at selection: a variant that links
! the extension binds its real routines, and one that does not binds the stubs
! that reproduce the former stub library. Implementations by suffix: _ECON (AK,
! BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT,
! WC, WS); _PG (AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN,
! SN, SO, TT, UT, WC, WS); the stubs (BC, ON). No legacy external symbol
! remains: BC's VOLS, the last external caller of ECVOL, was corrected for
! bug 80.
module EXECON_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: ECSETP, ECSETP_BIND, ECSTATUS, ECSTATUS_BIND, ECHARV, ECHARV_BIND
  public :: ECCALC, ECCALC_BIND, ECIN, ECIN_BIND, ECKEY, ECKEY_BIND, ECINIT
  public :: ECINIT_BIND, ECNGET, ECNGET_BIND, ECNPUT, ECNPUT_BIND, ECVOL
  public :: ECVOL_BIND, GETISPRETENDACTIVE, GETISPRETENDACTIVE_BIND

  public :: ECSETP_IFACE
  public :: ECSTATUS_IFACE
  public :: ECHARV_IFACE
  public :: ECCALC_IFACE
  public :: ECIN_IFACE
  public :: ECKEY_IFACE
  public :: ECINIT_IFACE
  public :: ECNGET_IFACE
  public :: ECNPUT_IFACE
  public :: ECVOL_IFACE
  public :: GETISPRETENDACTIVE_IFACE

  abstract interface
    subroutine ECSETP_IFACE(IY)
      implicit none
      integer, intent(in) :: IY(*)
    end subroutine ECSETP_IFACE
    subroutine ECSTATUS_IFACE(ICYC,NCYC,IY,BEFORECUTS)
      implicit none
      integer, intent(in) :: ICYC
      integer, intent(in) :: NCYC
      integer, intent(in) :: IY(NCYC)
      integer, intent(in) :: BEFORECUTS
    end subroutine ECSTATUS_IFACE
    subroutine ECHARV_IFACE(BFPERTREE,DBH,FT3PERTREE,GROSPC,PREM2,SPID,TREEID,ICYC,IY)
      import :: MAXCY1
      implicit none
      real, intent(in) :: BFPERTREE
      real, intent(in) :: DBH
      real, intent(in) :: FT3PERTREE
      real, intent(in) :: GROSPC
      real :: PREM2
      integer, intent(in) :: SPID
      integer, intent(in) :: TREEID
      integer, intent(in) :: ICYC
      integer, intent(in) :: IY(MAXCY1)
    end subroutine ECHARV_IFACE
    subroutine ECCALC_IFACE(IY,ICYC,JSP,MGMID,NPLT,ITITLE)
      import :: MAXCY1, MAXSP
      implicit none
      integer, intent(in) :: IY(MAXCY1)
      integer, intent(in) :: ICYC
      character(len=4), intent(in) :: JSP(MAXSP)
      character(len=4), intent(in) :: MGMID
      character(len=26), intent(in) :: NPLT
      character(len=72), intent(in) :: ITITLE
    end subroutine ECCALC_IFACE
    subroutine ECIN_IFACE(IRECNT,IREAD,JOSTND,NSP,ICYC,LKECHO,ISPGRP)
      import :: MAXSP
      implicit none
      integer, intent(inout) :: IRECNT
      integer, intent(inout) :: IREAD
      integer, intent(inout) :: JOSTND
      character(len=4), intent(in) :: NSP(MAXSP,3)
      integer, intent(inout) :: ICYC
      logical :: LKECHO
      integer, intent(in) :: ISPGRP(10,52)
    end subroutine ECIN_IFACE
    subroutine ECKEY_IFACE(ACTIVITYID,KEYWORD)
      implicit none
      integer :: ACTIVITYID
      character(len=8) :: KEYWORD
    end subroutine ECKEY_IFACE
    subroutine ECINIT_IFACE()
      implicit none
    end subroutine ECINIT_IFACE
    subroutine ECNGET_IFACE(WK3,IPNT,ILIMIT)
      import :: MAXTRE
      implicit none
      real :: WK3(MAXTRE)
      integer :: IPNT
      integer :: ILIMIT
    end subroutine ECNGET_IFACE
    subroutine ECNPUT_IFACE(WK3,IPNT,ILIMIT)
      import :: MAXTRE
      implicit none
      real :: WK3(MAXTRE)
      integer :: IPNT
      integer :: ILIMIT
    end subroutine ECNPUT_IFACE
    subroutine ECVOL_IFACE(TREEID,LOGDIA,LOGVOL,ISCUBIC)
      use ECNCOM_MOD, only: MAX_LOGS
      implicit none
      include 'PRGPRM.f90'
      integer, intent(in) :: TREEID
      real, intent(in) :: LOGDIA(MAX_LOGS+1,3)
      real, intent(in) :: LOGVOL(7,MAX_LOGS)
      logical :: ISCUBIC
    end subroutine ECVOL_IFACE
    subroutine GETISPRETENDACTIVE_IFACE(ISPRETEND)
      implicit none
      logical, intent(out) :: ISPRETEND
    end subroutine GETISPRETENDACTIVE_IFACE
  end interface

  procedure(ECSETP_IFACE), pointer :: ECSETP_IMPL => null()
  procedure(ECSTATUS_IFACE), pointer :: ECSTATUS_IMPL => null()
  procedure(ECHARV_IFACE), pointer :: ECHARV_IMPL => null()
  procedure(ECCALC_IFACE), pointer :: ECCALC_IMPL => null()
  procedure(ECIN_IFACE), pointer :: ECIN_IMPL => null()
  procedure(ECKEY_IFACE), pointer :: ECKEY_IMPL => null()
  procedure(ECINIT_IFACE), pointer :: ECINIT_IMPL => null()
  procedure(ECNGET_IFACE), pointer :: ECNGET_IMPL => null()
  procedure(ECNPUT_IFACE), pointer :: ECNPUT_IMPL => null()
  procedure(ECVOL_IFACE), pointer :: ECVOL_IMPL => null()
  procedure(GETISPRETENDACTIVE_IFACE), pointer :: GETISPRETENDACTIVE_IMPL => null()

contains

  subroutine ECSETP_BIND(IMPL)
    procedure(ECSETP_IFACE) :: IMPL
    ECSETP_IMPL => IMPL
  end subroutine ECSETP_BIND

  subroutine ECSETP(IY)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer, intent(in) :: IY(*)
    if (.not.associated(ECSETP_IMPL)) call DISPATCH_UNBOUND('ECSETP')
    call ECSETP_IMPL(IY)
  end subroutine ECSETP

  subroutine ECSTATUS_BIND(IMPL)
    procedure(ECSTATUS_IFACE) :: IMPL
    ECSTATUS_IMPL => IMPL
  end subroutine ECSTATUS_BIND

  subroutine ECSTATUS(ICYC,NCYC,IY,BEFORECUTS)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer, intent(in) :: ICYC
    integer, intent(in) :: NCYC
    integer, intent(in) :: IY(NCYC)
    integer, intent(in) :: BEFORECUTS
    if (.not.associated(ECSTATUS_IMPL)) call DISPATCH_UNBOUND('ECSTATUS')
    call ECSTATUS_IMPL(ICYC,NCYC,IY,BEFORECUTS)
  end subroutine ECSTATUS

  subroutine ECHARV_BIND(IMPL)
    procedure(ECHARV_IFACE) :: IMPL
    ECHARV_IMPL => IMPL
  end subroutine ECHARV_BIND

  subroutine ECHARV(BFPERTREE,DBH,FT3PERTREE,GROSPC,PREM2,SPID,TREEID,ICYC,IY)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real, intent(in) :: BFPERTREE
    real, intent(in) :: DBH
    real, intent(in) :: FT3PERTREE
    real, intent(in) :: GROSPC
    real :: PREM2
    integer, intent(in) :: SPID
    integer, intent(in) :: TREEID
    integer, intent(in) :: ICYC
    integer, intent(in) :: IY(MAXCY1)
    if (.not.associated(ECHARV_IMPL)) call DISPATCH_UNBOUND('ECHARV')
    call ECHARV_IMPL(BFPERTREE,DBH,FT3PERTREE,GROSPC,PREM2,SPID,TREEID,ICYC,IY)
  end subroutine ECHARV

  subroutine ECCALC_BIND(IMPL)
    procedure(ECCALC_IFACE) :: IMPL
    ECCALC_IMPL => IMPL
  end subroutine ECCALC_BIND

  subroutine ECCALC(IY,ICYC,JSP,MGMID,NPLT,ITITLE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer, intent(in) :: IY(MAXCY1)
    integer, intent(in) :: ICYC
    character(len=4), intent(in) :: JSP(MAXSP)
    character(len=4), intent(in) :: MGMID
    character(len=26), intent(in) :: NPLT
    character(len=72), intent(in) :: ITITLE
    if (.not.associated(ECCALC_IMPL)) call DISPATCH_UNBOUND('ECCALC')
    call ECCALC_IMPL(IY,ICYC,JSP,MGMID,NPLT,ITITLE)
  end subroutine ECCALC

  subroutine ECIN_BIND(IMPL)
    procedure(ECIN_IFACE) :: IMPL
    ECIN_IMPL => IMPL
  end subroutine ECIN_BIND

  subroutine ECIN(IRECNT,IREAD,JOSTND,NSP,ICYC,LKECHO,ISPGRP)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer, intent(inout) :: IRECNT
    integer, intent(inout) :: IREAD
    integer, intent(inout) :: JOSTND
    character(len=4), intent(in) :: NSP(MAXSP,3)
    integer, intent(inout) :: ICYC
    logical :: LKECHO
    integer, intent(in) :: ISPGRP(10,52)
    if (.not.associated(ECIN_IMPL)) call DISPATCH_UNBOUND('ECIN')
    call ECIN_IMPL(IRECNT,IREAD,JOSTND,NSP,ICYC,LKECHO,ISPGRP)
  end subroutine ECIN

  subroutine ECKEY_BIND(IMPL)
    procedure(ECKEY_IFACE) :: IMPL
    ECKEY_IMPL => IMPL
  end subroutine ECKEY_BIND

  subroutine ECKEY(ACTIVITYID,KEYWORD)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ACTIVITYID
    character(len=8) :: KEYWORD
    if (.not.associated(ECKEY_IMPL)) call DISPATCH_UNBOUND('ECKEY')
    call ECKEY_IMPL(ACTIVITYID,KEYWORD)
  end subroutine ECKEY

  subroutine ECINIT_BIND(IMPL)
    procedure(ECINIT_IFACE) :: IMPL
    ECINIT_IMPL => IMPL
  end subroutine ECINIT_BIND

  subroutine ECINIT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(ECINIT_IMPL)) call DISPATCH_UNBOUND('ECINIT')
    call ECINIT_IMPL()
  end subroutine ECINIT

  subroutine ECNGET_BIND(IMPL)
    procedure(ECNGET_IFACE) :: IMPL
    ECNGET_IMPL => IMPL
  end subroutine ECNGET_BIND

  subroutine ECNGET(WK3,IPNT,ILIMIT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(MAXTRE)
    integer :: IPNT
    integer :: ILIMIT
    if (.not.associated(ECNGET_IMPL)) call DISPATCH_UNBOUND('ECNGET')
    call ECNGET_IMPL(WK3,IPNT,ILIMIT)
  end subroutine ECNGET

  subroutine ECNPUT_BIND(IMPL)
    procedure(ECNPUT_IFACE) :: IMPL
    ECNPUT_IMPL => IMPL
  end subroutine ECNPUT_BIND

  subroutine ECNPUT(WK3,IPNT,ILIMIT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(MAXTRE)
    integer :: IPNT
    integer :: ILIMIT
    if (.not.associated(ECNPUT_IMPL)) call DISPATCH_UNBOUND('ECNPUT')
    call ECNPUT_IMPL(WK3,IPNT,ILIMIT)
  end subroutine ECNPUT

  subroutine ECVOL_BIND(IMPL)
    procedure(ECVOL_IFACE) :: IMPL
    ECVOL_IMPL => IMPL
  end subroutine ECVOL_BIND

  subroutine ECVOL(TREEID,LOGDIA,LOGVOL,ISCUBIC)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    use ECNCOM_MOD, only: MAX_LOGS
    implicit none
    integer, intent(in) :: TREEID
    real, intent(in) :: LOGDIA(MAX_LOGS+1,3)
    real, intent(in) :: LOGVOL(7,MAX_LOGS)
    logical :: ISCUBIC
    if (.not.associated(ECVOL_IMPL)) call DISPATCH_UNBOUND('ECVOL')
    call ECVOL_IMPL(TREEID,LOGDIA,LOGVOL,ISCUBIC)
  end subroutine ECVOL

  subroutine GETISPRETENDACTIVE_BIND(IMPL)
    procedure(GETISPRETENDACTIVE_IFACE) :: IMPL
    GETISPRETENDACTIVE_IMPL => IMPL
  end subroutine GETISPRETENDACTIVE_BIND

  subroutine GETISPRETENDACTIVE(ISPRETEND)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical, intent(out) :: ISPRETEND
    if (.not.associated(GETISPRETENDACTIVE_IMPL)) call DISPATCH_UNBOUND('GETISPRETENDACTIVE')
    call GETISPRETENDACTIVE_IMPL(ISPRETEND)
  end subroutine GETISPRETENDACTIVE

end module EXECON_MOD
