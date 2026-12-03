!=======================!
!   dispatch : htcalc   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for HTCALC (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection.
! Implementations: HTCALC_AK (AK); HTCALC_BM (BM); HTCALC_CA (CA, OC);
! HTCALC_EC (EC); HTCALC_LS (CS, LS, NE); HTCALC_NC (NC); HTCALC_ON (ON);
! HTCALC_PN (OP, PN); HTCALC_SN (SN); HTCALC_SO (SO); HTCALC_WC (WC);
! HTCALC_WS (WS). HTCALC has implementations with different argument lists, so
! its name is a generic interface with one specific per argument list and no
! legacy external symbol; each variant binds only the specific its
! implementation has.
module HTCALC_MOD
  implicit none
  private

  public :: HTCALC, HTCALC_ARGS6_BIND, HTCALC_ARGS7_BIND, HTCALC_ARGS8_BIND
  public :: HTCALC_ARGS11_BIND, HTCALC_ARGS14_BIND

  public :: HTCALC_ARGS6_IFACE
  public :: HTCALC_ARGS7_IFACE
  public :: HTCALC_ARGS8_IFACE
  public :: HTCALC_ARGS11_IFACE
  public :: HTCALC_ARGS14_IFACE

  abstract interface
    subroutine HTCALC_ARGS6_IFACE(SINDX,ISPC,AG,HGUESS,JOSTND,DEBUG)
      implicit none
      real :: SINDX
      integer :: ISPC
      real :: AG
      real :: HGUESS
      integer :: JOSTND
      logical :: DEBUG
    end subroutine HTCALC_ARGS6_IFACE
    subroutine HTCALC_ARGS7_IFACE(JFOR,SINDX,KSPEC,AG,HGUESS,JOSTND,DEBUG)
      implicit none
      integer :: JFOR
      real :: SINDX
      integer :: KSPEC
      real :: AG
      real :: HGUESS
      integer :: JOSTND
      logical :: DEBUG
    end subroutine HTCALC_ARGS7_IFACE
    subroutine HTCALC_ARGS8_IFACE(N,ISPC,AGET,H,HTMAX,HTG,JOSTND,DEBUG)
      implicit none
      integer :: N
      integer :: ISPC
      real :: AGET
      real :: H
      real :: HTMAX
      real :: HTG
      integer :: JOSTND
      logical :: DEBUG
    end subroutine HTCALC_ARGS8_IFACE
    subroutine HTCALC_ARGS11_IFACE(N,IVAR,ISPC,SI,YRS,H,AGET,HTMAX,HTG1,JOSTND,DEBUG)
      implicit none
      integer :: N
      integer :: IVAR
      integer :: ISPC
      real :: SI
      real :: YRS
      real :: H
      real :: AGET
      real :: HTMAX
      real :: HTG1
      integer :: JOSTND
      logical :: DEBUG
    end subroutine HTCALC_ARGS11_IFACE
    subroutine HTCALC_ARGS14_IFACE(N,IVAR,ISPC,SI,BA,YRS,H,AGET,HTMAX,HTG1,JOSTND,DEBUG,D,PCT1)
      implicit none
      integer :: N
      integer :: IVAR
      integer :: ISPC
      real :: SI
      real :: BA
      real :: YRS
      real :: H
      real :: AGET
      real :: HTMAX
      real :: HTG1
      integer :: JOSTND
      logical :: DEBUG
      real :: D
      real :: PCT1
    end subroutine HTCALC_ARGS14_IFACE
  end interface

  procedure(HTCALC_ARGS6_IFACE), pointer :: HTCALC_ARGS6_IMPL => null()
  procedure(HTCALC_ARGS7_IFACE), pointer :: HTCALC_ARGS7_IMPL => null()
  procedure(HTCALC_ARGS8_IFACE), pointer :: HTCALC_ARGS8_IMPL => null()
  procedure(HTCALC_ARGS11_IFACE), pointer :: HTCALC_ARGS11_IMPL => null()
  procedure(HTCALC_ARGS14_IFACE), pointer :: HTCALC_ARGS14_IMPL => null()

  interface HTCALC
    module procedure HTCALC_ARGS6
    module procedure HTCALC_ARGS7
    module procedure HTCALC_ARGS8
    module procedure HTCALC_ARGS11
    module procedure HTCALC_ARGS14
  end interface

contains

  subroutine HTCALC_ARGS6_BIND(IMPL)
    procedure(HTCALC_ARGS6_IFACE) :: IMPL
    HTCALC_ARGS6_IMPL => IMPL
  end subroutine HTCALC_ARGS6_BIND

  subroutine HTCALC_ARGS6(SINDX,ISPC,AG,HGUESS,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: SINDX
    integer :: ISPC
    real :: AG
    real :: HGUESS
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(HTCALC_ARGS6_IMPL)) call DISPATCH_UNBOUND('HTCALC')
    call HTCALC_ARGS6_IMPL(SINDX,ISPC,AG,HGUESS,JOSTND,DEBUG)
  end subroutine HTCALC_ARGS6

  subroutine HTCALC_ARGS7_BIND(IMPL)
    procedure(HTCALC_ARGS7_IFACE) :: IMPL
    HTCALC_ARGS7_IMPL => IMPL
  end subroutine HTCALC_ARGS7_BIND

  subroutine HTCALC_ARGS7(JFOR,SINDX,KSPEC,AG,HGUESS,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: JFOR
    real :: SINDX
    integer :: KSPEC
    real :: AG
    real :: HGUESS
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(HTCALC_ARGS7_IMPL)) call DISPATCH_UNBOUND('HTCALC')
    call HTCALC_ARGS7_IMPL(JFOR,SINDX,KSPEC,AG,HGUESS,JOSTND,DEBUG)
  end subroutine HTCALC_ARGS7

  subroutine HTCALC_ARGS8_BIND(IMPL)
    procedure(HTCALC_ARGS8_IFACE) :: IMPL
    HTCALC_ARGS8_IMPL => IMPL
  end subroutine HTCALC_ARGS8_BIND

  subroutine HTCALC_ARGS8(N,ISPC,AGET,H,HTMAX,HTG,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: N
    integer :: ISPC
    real :: AGET
    real :: H
    real :: HTMAX
    real :: HTG
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(HTCALC_ARGS8_IMPL)) call DISPATCH_UNBOUND('HTCALC')
    call HTCALC_ARGS8_IMPL(N,ISPC,AGET,H,HTMAX,HTG,JOSTND,DEBUG)
  end subroutine HTCALC_ARGS8

  subroutine HTCALC_ARGS11_BIND(IMPL)
    procedure(HTCALC_ARGS11_IFACE) :: IMPL
    HTCALC_ARGS11_IMPL => IMPL
  end subroutine HTCALC_ARGS11_BIND

  subroutine HTCALC_ARGS11(N,IVAR,ISPC,SI,YRS,H,AGET,HTMAX,HTG1,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: N
    integer :: IVAR
    integer :: ISPC
    real :: SI
    real :: YRS
    real :: H
    real :: AGET
    real :: HTMAX
    real :: HTG1
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(HTCALC_ARGS11_IMPL)) call DISPATCH_UNBOUND('HTCALC')
    call HTCALC_ARGS11_IMPL(N,IVAR,ISPC,SI,YRS,H,AGET,HTMAX,HTG1,JOSTND,DEBUG)
  end subroutine HTCALC_ARGS11

  subroutine HTCALC_ARGS14_BIND(IMPL)
    procedure(HTCALC_ARGS14_IFACE) :: IMPL
    HTCALC_ARGS14_IMPL => IMPL
  end subroutine HTCALC_ARGS14_BIND

  subroutine HTCALC_ARGS14(N,IVAR,ISPC,SI,BA,YRS,H,AGET,HTMAX,HTG1,JOSTND,DEBUG,D,PCT1)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: N
    integer :: IVAR
    integer :: ISPC
    real :: SI
    real :: BA
    real :: YRS
    real :: H
    real :: AGET
    real :: HTMAX
    real :: HTG1
    integer :: JOSTND
    logical :: DEBUG
    real :: D
    real :: PCT1
    if (.not.associated(HTCALC_ARGS14_IMPL)) call DISPATCH_UNBOUND('HTCALC')
    call HTCALC_ARGS14_IMPL(N,IVAR,ISPC,SI,BA,YRS,H,AGET,HTMAX,HTG1,JOSTND,DEBUG,D,PCT1)
  end subroutine HTCALC_ARGS14

end module HTCALC_MOD
