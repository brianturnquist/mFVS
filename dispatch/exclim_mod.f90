!=======================!
!   dispatch : exclim   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for the climate extension's entry points CLINIT,
! CLACTV, CLSETACTV, CLPUT, CLGET, CLIN, CLKEY, CLGMULT, CLMORTS, CLMAXDEN,
! CLAUESTB and CLSPVIAB (SP08 + MOD14). Callers import the names from this
! module, so the compiler checks their arguments. Each call goes to the
! implementation that the variant table binds at selection: a variant
! that links the extension binds its real routines, and one that does not binds
! the stubs that reproduce the former stub library. Implementations by suffix:
! _BASE (BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC,
! WS); the stubs (AK, CS, LS, NE, ON, SN). dispatch/exclim_ext.f90 keeps the
! legacy external symbols for callers outside the model.
module EXCLIM_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: CLINIT, CLINIT_BIND, CLACTV, CLACTV_BIND, CLSETACTV, CLSETACTV_BIND
  public :: CLPUT, CLPUT_BIND, CLGET, CLGET_BIND, CLIN, CLIN_BIND, CLKEY
  public :: CLKEY_BIND, CLGMULT, CLGMULT_BIND, CLMORTS, CLMORTS_BIND, CLMAXDEN
  public :: CLMAXDEN_BIND, CLAUESTB, CLAUESTB_BIND, CLSPVIAB, CLSPVIAB_BIND

  public :: CLINIT_IFACE
  public :: CLACTV_IFACE
  public :: CLSETACTV_IFACE
  public :: CLPUT_IFACE
  public :: CLGET_IFACE
  public :: CLIN_IFACE
  public :: CLKEY_IFACE
  public :: CLGMULT_IFACE
  public :: CLMORTS_IFACE
  public :: CLMAXDEN_IFACE
  public :: CLAUESTB_IFACE
  public :: CLSPVIAB_IFACE

  abstract interface
    subroutine CLINIT_IFACE()
      implicit none
    end subroutine CLINIT_IFACE
    subroutine CLACTV_IFACE(L)
      implicit none
      logical :: L
    end subroutine CLACTV_IFACE
    subroutine CLSETACTV_IFACE(L)
      implicit none
      logical :: L
    end subroutine CLSETACTV_IFACE
    subroutine CLPUT_IFACE(WK3,IPNT,ILIMIT)
      implicit none
      real :: WK3(*)
      integer :: IPNT
      integer :: ILIMIT
    end subroutine CLPUT_IFACE
    subroutine CLGET_IFACE(WK3,IPNT,ILIMIT)
      implicit none
      real :: WK3(*)
      integer :: IPNT
      integer :: ILIMIT
    end subroutine CLGET_IFACE
    subroutine CLIN_IFACE(DEBUG,LKECHO)
      implicit none
      logical :: DEBUG
      logical :: LKECHO
    end subroutine CLIN_IFACE
    subroutine CLKEY_IFACE(IPAS,PASKEY)
      implicit none
      integer :: IPAS
      character(len=8) :: PASKEY
    end subroutine CLKEY_IFACE
    subroutine CLGMULT_IFACE(TREEMULT)
      import :: MAXTRE
      implicit none
      real :: TREEMULT(MAXTRE)
    end subroutine CLGMULT_IFACE
    subroutine CLMORTS_IFACE()
      implicit none
    end subroutine CLMORTS_IFACE
    subroutine CLMAXDEN_IFACE(SDIDEF,XMAX)
      import :: MAXSP
      implicit none
      real :: SDIDEF(MAXSP)
      real :: XMAX
    end subroutine CLMAXDEN_IFACE
    subroutine CLAUESTB_IFACE()
      implicit none
    end subroutine CLAUESTB_IFACE
    subroutine CLSPVIAB_IFACE(ISP,VIA,IRC)
      implicit none
      integer :: ISP
      real :: VIA
      integer :: IRC
    end subroutine CLSPVIAB_IFACE
  end interface

  procedure(CLINIT_IFACE), pointer :: CLINIT_IMPL => null()
  procedure(CLACTV_IFACE), pointer :: CLACTV_IMPL => null()
  procedure(CLSETACTV_IFACE), pointer :: CLSETACTV_IMPL => null()
  procedure(CLPUT_IFACE), pointer :: CLPUT_IMPL => null()
  procedure(CLGET_IFACE), pointer :: CLGET_IMPL => null()
  procedure(CLIN_IFACE), pointer :: CLIN_IMPL => null()
  procedure(CLKEY_IFACE), pointer :: CLKEY_IMPL => null()
  procedure(CLGMULT_IFACE), pointer :: CLGMULT_IMPL => null()
  procedure(CLMORTS_IFACE), pointer :: CLMORTS_IMPL => null()
  procedure(CLMAXDEN_IFACE), pointer :: CLMAXDEN_IMPL => null()
  procedure(CLAUESTB_IFACE), pointer :: CLAUESTB_IMPL => null()
  procedure(CLSPVIAB_IFACE), pointer :: CLSPVIAB_IMPL => null()

contains

  subroutine CLINIT_BIND(IMPL)
    procedure(CLINIT_IFACE) :: IMPL
    CLINIT_IMPL => IMPL
  end subroutine CLINIT_BIND

  subroutine CLINIT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(CLINIT_IMPL)) call DISPATCH_UNBOUND('CLINIT')
    call CLINIT_IMPL()
  end subroutine CLINIT

  subroutine CLACTV_BIND(IMPL)
    procedure(CLACTV_IFACE) :: IMPL
    CLACTV_IMPL => IMPL
  end subroutine CLACTV_BIND

  subroutine CLACTV(L)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: L
    if (.not.associated(CLACTV_IMPL)) call DISPATCH_UNBOUND('CLACTV')
    call CLACTV_IMPL(L)
  end subroutine CLACTV

  subroutine CLSETACTV_BIND(IMPL)
    procedure(CLSETACTV_IFACE) :: IMPL
    CLSETACTV_IMPL => IMPL
  end subroutine CLSETACTV_BIND

  subroutine CLSETACTV(L)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: L
    if (.not.associated(CLSETACTV_IMPL)) call DISPATCH_UNBOUND('CLSETACTV')
    call CLSETACTV_IMPL(L)
  end subroutine CLSETACTV

  subroutine CLPUT_BIND(IMPL)
    procedure(CLPUT_IFACE) :: IMPL
    CLPUT_IMPL => IMPL
  end subroutine CLPUT_BIND

  subroutine CLPUT(WK3,IPNT,ILIMIT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(*)
    integer :: IPNT
    integer :: ILIMIT
    if (.not.associated(CLPUT_IMPL)) call DISPATCH_UNBOUND('CLPUT')
    call CLPUT_IMPL(WK3,IPNT,ILIMIT)
  end subroutine CLPUT

  subroutine CLGET_BIND(IMPL)
    procedure(CLGET_IFACE) :: IMPL
    CLGET_IMPL => IMPL
  end subroutine CLGET_BIND

  subroutine CLGET(WK3,IPNT,ILIMIT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(*)
    integer :: IPNT
    integer :: ILIMIT
    if (.not.associated(CLGET_IMPL)) call DISPATCH_UNBOUND('CLGET')
    call CLGET_IMPL(WK3,IPNT,ILIMIT)
  end subroutine CLGET

  subroutine CLIN_BIND(IMPL)
    procedure(CLIN_IFACE) :: IMPL
    CLIN_IMPL => IMPL
  end subroutine CLIN_BIND

  subroutine CLIN(DEBUG,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: DEBUG
    logical :: LKECHO
    if (.not.associated(CLIN_IMPL)) call DISPATCH_UNBOUND('CLIN')
    call CLIN_IMPL(DEBUG,LKECHO)
  end subroutine CLIN

  subroutine CLKEY_BIND(IMPL)
    procedure(CLKEY_IFACE) :: IMPL
    CLKEY_IMPL => IMPL
  end subroutine CLKEY_BIND

  subroutine CLKEY(IPAS,PASKEY)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IPAS
    character(len=8) :: PASKEY
    if (.not.associated(CLKEY_IMPL)) call DISPATCH_UNBOUND('CLKEY')
    call CLKEY_IMPL(IPAS,PASKEY)
  end subroutine CLKEY

  subroutine CLGMULT_BIND(IMPL)
    procedure(CLGMULT_IFACE) :: IMPL
    CLGMULT_IMPL => IMPL
  end subroutine CLGMULT_BIND

  subroutine CLGMULT(TREEMULT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: TREEMULT(MAXTRE)
    if (.not.associated(CLGMULT_IMPL)) call DISPATCH_UNBOUND('CLGMULT')
    call CLGMULT_IMPL(TREEMULT)
  end subroutine CLGMULT

  subroutine CLMORTS_BIND(IMPL)
    procedure(CLMORTS_IFACE) :: IMPL
    CLMORTS_IMPL => IMPL
  end subroutine CLMORTS_BIND

  subroutine CLMORTS()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(CLMORTS_IMPL)) call DISPATCH_UNBOUND('CLMORTS')
    call CLMORTS_IMPL()
  end subroutine CLMORTS

  subroutine CLMAXDEN_BIND(IMPL)
    procedure(CLMAXDEN_IFACE) :: IMPL
    CLMAXDEN_IMPL => IMPL
  end subroutine CLMAXDEN_BIND

  subroutine CLMAXDEN(SDIDEF,XMAX)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: SDIDEF(MAXSP)
    real :: XMAX
    if (.not.associated(CLMAXDEN_IMPL)) call DISPATCH_UNBOUND('CLMAXDEN')
    call CLMAXDEN_IMPL(SDIDEF,XMAX)
  end subroutine CLMAXDEN

  subroutine CLAUESTB_BIND(IMPL)
    procedure(CLAUESTB_IFACE) :: IMPL
    CLAUESTB_IMPL => IMPL
  end subroutine CLAUESTB_BIND

  subroutine CLAUESTB()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(CLAUESTB_IMPL)) call DISPATCH_UNBOUND('CLAUESTB')
    call CLAUESTB_IMPL()
  end subroutine CLAUESTB

  subroutine CLSPVIAB_BIND(IMPL)
    procedure(CLSPVIAB_IFACE) :: IMPL
    CLSPVIAB_IMPL => IMPL
  end subroutine CLSPVIAB_BIND

  subroutine CLSPVIAB(ISP,VIA,IRC)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISP
    real :: VIA
    integer :: IRC
    if (.not.associated(CLSPVIAB_IMPL)) call DISPATCH_UNBOUND('CLSPVIAB')
    call CLSPVIAB_IMPL(ISP,VIA,IRC)
  end subroutine CLSPVIAB

end module EXCLIM_MOD
