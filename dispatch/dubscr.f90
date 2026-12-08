!=======================!
!   dispatch : dubscr   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for DUBSCR (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection.
! Implementations: DUBSCR_AK (AK); DUBSCR_BC (BC); DUBSCR_BM (BM); DUBSCR_CA
! (CA, OC); DUBSCR_CI (CI); DUBSCR_CR (CR); DUBSCR_EC (EC); DUBSCR_EM (EM);
! DUBSCR_IE (IE); DUBSCR_KT (KT); DUBSCR_NC (NC); DUBSCR_SN (SN); DUBSCR_SO
! (SO); DUBSCR_TT (TT); DUBSCR_UT (UT); DUBSCR_WC (OP, PN, WC); DUBSCR_WS
! (WS). DUBSCR has implementations with different argument lists, so its name
! is a generic interface with one specific per argument list and no legacy
! external symbol; each variant binds only the specific its implementation
! has.
module DUBSCR_MOD
  implicit none
  private

  public :: DUBSCR, DUBSCR_ARGS2_BIND, DUBSCR_ARGS5_BIND, DUBSCR_ARGS6_BIND
  public :: DUBSCR_ARGS8_BIND, DUBSCR_ARGS8_BC_BIND

  public :: DUBSCR_ARGS2_IFACE
  public :: DUBSCR_ARGS5_IFACE
  public :: DUBSCR_ARGS6_IFACE
  public :: DUBSCR_ARGS8_IFACE
  public :: DUBSCR_ARGS8_BC_IFACE

  abstract interface
    subroutine DUBSCR_ARGS2_IFACE(D,CR)
      implicit none
      real :: D
      real :: CR
    end subroutine DUBSCR_ARGS2_IFACE
    subroutine DUBSCR_ARGS5_IFACE(ISPC,D,H,BA,CR)
      implicit none
      integer :: ISPC
      real :: D
      real :: H
      real :: BA
      real :: CR
    end subroutine DUBSCR_ARGS5_IFACE
    subroutine DUBSCR_ARGS6_IFACE(ISPC,D,H,PRD,QMDPLT,CR)
      implicit none
      integer :: ISPC
      real :: D
      real :: H
      real :: PRD
      real :: QMDPLT
      real :: CR
    end subroutine DUBSCR_ARGS6_IFACE
    subroutine DUBSCR_ARGS8_IFACE(ISPC,D,H,PRD,QMDPLT,CR,TPCT,TPCCF)
      implicit none
      integer :: ISPC
      real :: D
      real :: H
      real :: PRD
      real :: QMDPLT
      real :: CR
      real :: TPCT
      real :: TPCCF
    end subroutine DUBSCR_ARGS8_IFACE
    subroutine DUBSCR_ARGS8_BC_IFACE(LVER,ISPC,XC,D,H,BAX,BAL,CR)
      implicit none
      logical :: LVER
      integer :: ISPC
      real :: XC
      real :: D
      real :: H
      real :: BAX
      real :: BAL
      real :: CR
    end subroutine DUBSCR_ARGS8_BC_IFACE
  end interface

  procedure(DUBSCR_ARGS2_IFACE), pointer :: DUBSCR_ARGS2_IMPL => null()
  procedure(DUBSCR_ARGS5_IFACE), pointer :: DUBSCR_ARGS5_IMPL => null()
  procedure(DUBSCR_ARGS6_IFACE), pointer :: DUBSCR_ARGS6_IMPL => null()
  procedure(DUBSCR_ARGS8_IFACE), pointer :: DUBSCR_ARGS8_IMPL => null()
  procedure(DUBSCR_ARGS8_BC_IFACE), pointer :: DUBSCR_ARGS8_BC_IMPL => null()

  interface DUBSCR
    module procedure DUBSCR_ARGS2
    module procedure DUBSCR_ARGS5
    module procedure DUBSCR_ARGS6
    module procedure DUBSCR_ARGS8
    module procedure DUBSCR_ARGS8_BC
  end interface

contains

  subroutine DUBSCR_ARGS2_BIND(IMPL)
    procedure(DUBSCR_ARGS2_IFACE) :: IMPL
    DUBSCR_ARGS2_IMPL => IMPL
  end subroutine DUBSCR_ARGS2_BIND

  subroutine DUBSCR_ARGS2(D,CR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: D
    real :: CR
    if (.not.associated(DUBSCR_ARGS2_IMPL)) call DISPATCH_UNBOUND('DUBSCR')
    call DUBSCR_ARGS2_IMPL(D,CR)
  end subroutine DUBSCR_ARGS2

  subroutine DUBSCR_ARGS5_BIND(IMPL)
    procedure(DUBSCR_ARGS5_IFACE) :: IMPL
    DUBSCR_ARGS5_IMPL => IMPL
  end subroutine DUBSCR_ARGS5_BIND

  subroutine DUBSCR_ARGS5(ISPC,D,H,BA,CR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: H
    real :: BA
    real :: CR
    if (.not.associated(DUBSCR_ARGS5_IMPL)) call DISPATCH_UNBOUND('DUBSCR')
    call DUBSCR_ARGS5_IMPL(ISPC,D,H,BA,CR)
  end subroutine DUBSCR_ARGS5

  subroutine DUBSCR_ARGS6_BIND(IMPL)
    procedure(DUBSCR_ARGS6_IFACE) :: IMPL
    DUBSCR_ARGS6_IMPL => IMPL
  end subroutine DUBSCR_ARGS6_BIND

  subroutine DUBSCR_ARGS6(ISPC,D,H,PRD,QMDPLT,CR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: H
    real :: PRD
    real :: QMDPLT
    real :: CR
    if (.not.associated(DUBSCR_ARGS6_IMPL)) call DISPATCH_UNBOUND('DUBSCR')
    call DUBSCR_ARGS6_IMPL(ISPC,D,H,PRD,QMDPLT,CR)
  end subroutine DUBSCR_ARGS6

  subroutine DUBSCR_ARGS8_BIND(IMPL)
    procedure(DUBSCR_ARGS8_IFACE) :: IMPL
    DUBSCR_ARGS8_IMPL => IMPL
  end subroutine DUBSCR_ARGS8_BIND

  subroutine DUBSCR_ARGS8(ISPC,D,H,PRD,QMDPLT,CR,TPCT,TPCCF)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: H
    real :: PRD
    real :: QMDPLT
    real :: CR
    real :: TPCT
    real :: TPCCF
    if (.not.associated(DUBSCR_ARGS8_IMPL)) call DISPATCH_UNBOUND('DUBSCR')
    call DUBSCR_ARGS8_IMPL(ISPC,D,H,PRD,QMDPLT,CR,TPCT,TPCCF)
  end subroutine DUBSCR_ARGS8

  subroutine DUBSCR_ARGS8_BC_BIND(IMPL)
    procedure(DUBSCR_ARGS8_BC_IFACE) :: IMPL
    DUBSCR_ARGS8_BC_IMPL => IMPL
  end subroutine DUBSCR_ARGS8_BC_BIND

  subroutine DUBSCR_ARGS8_BC(LVER,ISPC,XC,D,H,BAX,BAL,CR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: LVER
    integer :: ISPC
    real :: XC
    real :: D
    real :: H
    real :: BAX
    real :: BAL
    real :: CR
    if (.not.associated(DUBSCR_ARGS8_BC_IMPL)) call DISPATCH_UNBOUND('DUBSCR')
    call DUBSCR_ARGS8_BC_IMPL(LVER,ISPC,XC,D,H,BAX,BAL,CR)
  end subroutine DUBSCR_ARGS8_BC

end module DUBSCR_MOD
