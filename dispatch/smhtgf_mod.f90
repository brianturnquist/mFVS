!=======================!
!   dispatch : smhtgf   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for SMHTGF (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection.
! Implementations: SMHTGF_BM (BM); SMHTGF_CA (CA, OC); SMHTGF_CI (CI);
! SMHTGF_EC (EC); SMHTGF_EM (EM); SMHTGF_SO (SO); SMHTGF_TT (TT); SMHTGF_WS
! (WS). SMHTGF has implementations with different argument lists, so its name
! is a generic interface with one specific per argument list and no legacy
! external symbol; each variant binds only the specific its implementation
! has.
module SMHTGF_MOD
  implicit none
  private

  public :: SMHTGF, SMHTGF_ARGS5_BIND, SMHTGF_ARGS7_BIND, SMHTGF_ARGS8_BIND
  public :: SMHTGF_ARGS8_EC_BIND, SMHTGF_ARGS10_SO_BIND, SMHTGF_ARGS10_BIND
  public :: SMHTGF_ARGS11_BIND

  public :: SMHTGF_ARGS5_IFACE
  public :: SMHTGF_ARGS7_IFACE
  public :: SMHTGF_ARGS8_IFACE
  public :: SMHTGF_ARGS8_EC_IFACE
  public :: SMHTGF_ARGS10_SO_IFACE
  public :: SMHTGF_ARGS10_IFACE
  public :: SMHTGF_ARGS11_IFACE

  abstract interface
    subroutine SMHTGF_ARGS5_IFACE(ISPC,I,HTGRTH,CR,TPCCF)
      implicit none
      integer :: ISPC
      integer :: I
      real :: HTGRTH
      real :: CR
      real :: TPCCF
    end subroutine SMHTGF_ARGS5_IFACE
    subroutine SMHTGF_ARGS7_IFACE(ISPC,I,HTGRTH,CR,TPCCF,LESTB,DEBUG)
      implicit none
      integer :: ISPC
      integer :: I
      real :: HTGRTH
      real :: CR
      real :: TPCCF
      logical :: LESTB
      logical :: DEBUG
    end subroutine SMHTGF_ARGS7_IFACE
    subroutine SMHTGF_ARGS8_IFACE(I,HHT,H,MODE,DTIME,ICYC,JOSTND,DEBUG)
      implicit none
      integer :: I
      real :: HHT
      real :: H
      integer :: MODE
      real :: DTIME
      integer :: ICYC
      integer :: JOSTND
      logical :: DEBUG
    end subroutine SMHTGF_ARGS8_IFACE
    subroutine SMHTGF_ARGS8_EC_IFACE(MODE,ICYC,ISPC,H,DTIME,HHT,JOSTND,DEBUG)
      implicit none
      integer :: MODE
      integer :: ICYC
      integer :: ISPC
      real :: H
      real :: DTIME
      real :: HHT
      integer :: JOSTND
      logical :: DEBUG
    end subroutine SMHTGF_ARGS8_EC_IFACE
    subroutine SMHTGF_ARGS10_SO_IFACE(MODE,ICYC,I,H,CR1,PCT1,DTIME,HHT,JOSTND,DEBUG)
      implicit none
      integer :: MODE
      integer :: ICYC
      integer :: I
      real :: H
      real :: CR1
      real :: PCT1
      real :: DTIME
      real :: HHT
      integer :: JOSTND
      logical :: DEBUG
    end subroutine SMHTGF_ARGS10_SO_IFACE
    subroutine SMHTGF_ARGS10_IFACE(NSPC,D,CR,BA,BAL,SI,H,JOSTND,DEBUG,HTGR)
      implicit none
      integer :: NSPC
      real :: D
      real :: CR
      real :: BA
      real :: BAL
      real :: SI
      real :: H
      integer :: JOSTND
      logical :: DEBUG
      real :: HTGR
    end subroutine SMHTGF_ARGS10_IFACE
    subroutine SMHTGF_ARGS11_IFACE(NSPC,D,H,CR,BA,BAL,SI,HTGR,RELHT,DEBUG,JOSTND)
      implicit none
      integer :: NSPC
      real :: D
      real :: H
      real :: CR
      real :: BA
      real :: BAL
      real :: SI
      real :: HTGR
      real :: RELHT
      logical :: DEBUG
      integer :: JOSTND
    end subroutine SMHTGF_ARGS11_IFACE
  end interface

  procedure(SMHTGF_ARGS5_IFACE), pointer :: SMHTGF_ARGS5_IMPL => null()
  procedure(SMHTGF_ARGS7_IFACE), pointer :: SMHTGF_ARGS7_IMPL => null()
  procedure(SMHTGF_ARGS8_IFACE), pointer :: SMHTGF_ARGS8_IMPL => null()
  procedure(SMHTGF_ARGS8_EC_IFACE), pointer :: SMHTGF_ARGS8_EC_IMPL => null()
  procedure(SMHTGF_ARGS10_SO_IFACE), pointer :: SMHTGF_ARGS10_SO_IMPL => null()
  procedure(SMHTGF_ARGS10_IFACE), pointer :: SMHTGF_ARGS10_IMPL => null()
  procedure(SMHTGF_ARGS11_IFACE), pointer :: SMHTGF_ARGS11_IMPL => null()

  interface SMHTGF
    module procedure SMHTGF_ARGS5
    module procedure SMHTGF_ARGS7
    module procedure SMHTGF_ARGS8
    module procedure SMHTGF_ARGS8_EC
    module procedure SMHTGF_ARGS10_SO
    module procedure SMHTGF_ARGS10
    module procedure SMHTGF_ARGS11
  end interface

contains

  subroutine SMHTGF_ARGS5_BIND(IMPL)
    procedure(SMHTGF_ARGS5_IFACE) :: IMPL
    SMHTGF_ARGS5_IMPL => IMPL
  end subroutine SMHTGF_ARGS5_BIND

  subroutine SMHTGF_ARGS5(ISPC,I,HTGRTH,CR,TPCCF)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    integer :: I
    real :: HTGRTH
    real :: CR
    real :: TPCCF
    if (.not.associated(SMHTGF_ARGS5_IMPL)) call DISPATCH_UNBOUND('SMHTGF')
    call SMHTGF_ARGS5_IMPL(ISPC,I,HTGRTH,CR,TPCCF)
  end subroutine SMHTGF_ARGS5

  subroutine SMHTGF_ARGS7_BIND(IMPL)
    procedure(SMHTGF_ARGS7_IFACE) :: IMPL
    SMHTGF_ARGS7_IMPL => IMPL
  end subroutine SMHTGF_ARGS7_BIND

  subroutine SMHTGF_ARGS7(ISPC,I,HTGRTH,CR,TPCCF,LESTB,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    integer :: I
    real :: HTGRTH
    real :: CR
    real :: TPCCF
    logical :: LESTB
    logical :: DEBUG
    if (.not.associated(SMHTGF_ARGS7_IMPL)) call DISPATCH_UNBOUND('SMHTGF')
    call SMHTGF_ARGS7_IMPL(ISPC,I,HTGRTH,CR,TPCCF,LESTB,DEBUG)
  end subroutine SMHTGF_ARGS7

  subroutine SMHTGF_ARGS8_BIND(IMPL)
    procedure(SMHTGF_ARGS8_IFACE) :: IMPL
    SMHTGF_ARGS8_IMPL => IMPL
  end subroutine SMHTGF_ARGS8_BIND

  subroutine SMHTGF_ARGS8(I,HHT,H,MODE,DTIME,ICYC,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    real :: HHT
    real :: H
    integer :: MODE
    real :: DTIME
    integer :: ICYC
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(SMHTGF_ARGS8_IMPL)) call DISPATCH_UNBOUND('SMHTGF')
    call SMHTGF_ARGS8_IMPL(I,HHT,H,MODE,DTIME,ICYC,JOSTND,DEBUG)
  end subroutine SMHTGF_ARGS8

  subroutine SMHTGF_ARGS8_EC_BIND(IMPL)
    procedure(SMHTGF_ARGS8_EC_IFACE) :: IMPL
    SMHTGF_ARGS8_EC_IMPL => IMPL
  end subroutine SMHTGF_ARGS8_EC_BIND

  subroutine SMHTGF_ARGS8_EC(MODE,ICYC,ISPC,H,DTIME,HHT,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: MODE
    integer :: ICYC
    integer :: ISPC
    real :: H
    real :: DTIME
    real :: HHT
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(SMHTGF_ARGS8_EC_IMPL)) call DISPATCH_UNBOUND('SMHTGF')
    call SMHTGF_ARGS8_EC_IMPL(MODE,ICYC,ISPC,H,DTIME,HHT,JOSTND,DEBUG)
  end subroutine SMHTGF_ARGS8_EC

  subroutine SMHTGF_ARGS10_SO_BIND(IMPL)
    procedure(SMHTGF_ARGS10_SO_IFACE) :: IMPL
    SMHTGF_ARGS10_SO_IMPL => IMPL
  end subroutine SMHTGF_ARGS10_SO_BIND

  subroutine SMHTGF_ARGS10_SO(MODE,ICYC,I,H,CR1,PCT1,DTIME,HHT,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: MODE
    integer :: ICYC
    integer :: I
    real :: H
    real :: CR1
    real :: PCT1
    real :: DTIME
    real :: HHT
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(SMHTGF_ARGS10_SO_IMPL)) call DISPATCH_UNBOUND('SMHTGF')
    call SMHTGF_ARGS10_SO_IMPL(MODE,ICYC,I,H,CR1,PCT1,DTIME,HHT,JOSTND,DEBUG)
  end subroutine SMHTGF_ARGS10_SO

  subroutine SMHTGF_ARGS10_BIND(IMPL)
    procedure(SMHTGF_ARGS10_IFACE) :: IMPL
    SMHTGF_ARGS10_IMPL => IMPL
  end subroutine SMHTGF_ARGS10_BIND

  subroutine SMHTGF_ARGS10(NSPC,D,CR,BA,BAL,SI,H,JOSTND,DEBUG,HTGR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: NSPC
    real :: D
    real :: CR
    real :: BA
    real :: BAL
    real :: SI
    real :: H
    integer :: JOSTND
    logical :: DEBUG
    real :: HTGR
    if (.not.associated(SMHTGF_ARGS10_IMPL)) call DISPATCH_UNBOUND('SMHTGF')
    call SMHTGF_ARGS10_IMPL(NSPC,D,CR,BA,BAL,SI,H,JOSTND,DEBUG,HTGR)
  end subroutine SMHTGF_ARGS10

  subroutine SMHTGF_ARGS11_BIND(IMPL)
    procedure(SMHTGF_ARGS11_IFACE) :: IMPL
    SMHTGF_ARGS11_IMPL => IMPL
  end subroutine SMHTGF_ARGS11_BIND

  subroutine SMHTGF_ARGS11(NSPC,D,H,CR,BA,BAL,SI,HTGR,RELHT,DEBUG,JOSTND)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: NSPC
    real :: D
    real :: H
    real :: CR
    real :: BA
    real :: BAL
    real :: SI
    real :: HTGR
    real :: RELHT
    logical :: DEBUG
    integer :: JOSTND
    if (.not.associated(SMHTGF_ARGS11_IMPL)) call DISPATCH_UNBOUND('SMHTGF')
    call SMHTGF_ARGS11_IMPL(NSPC,D,H,CR,BA,BAL,SI,HTGR,RELHT,DEBUG,JOSTND)
  end subroutine SMHTGF_ARGS11

end module SMHTGF_MOD
