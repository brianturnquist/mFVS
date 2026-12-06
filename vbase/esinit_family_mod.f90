!=======================================!
!   Initialize establishment reports   !
!=======================================!
! CI and ESTB clear the shared stocking word. STRP clears its private
! legacy word. The caller selects those targets and retains
! the original lengths of the report name buffers. ESTB opens the
! report even if its unit is already connected. CI and STRP open it
! only when closed, and STRP has the shorter retry delay.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   ESINIT_CI    ci/esinit.f    CI
!   ESINIT_ESTB  estb/esinit.f  AK, EM, IE, KT
!   ESINIT_STRP  strp/esinit.f  BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS
module ESINIT_FAMILY_MOD
  implicit none
  private
  public :: ESINIT_FAMILY, ESEZCR_FAMILY

  real, parameter :: ESINIT_STOADJ_ESTB = 1.0, ESINIT_STOADJ_CI = 0.0, ESINIT_STOADJ_STRP = 0.0
  integer, parameter :: ESINIT_DELAY_USFS = 100, ESINIT_DELAY_STRP = 1

contains

  subroutine ESINIT_FAMILY
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    use ESHAP2_MOD, only: NSTK => SUMPRB_INT
    implicit none

    character(len=256) :: FULL_NAME
    character(len=255) :: STRP_NAME
    integer :: STRP_NSTK
    real :: STRP_SUMPRB
    equivalence (STRP_NSTK,STRP_SUMPRB)

    !     SPECIES LIST FOR CENTRAL IDAHO VARIANT.

    !     1 = WESTERN WHITE PINE (WP)          PINUS MONTICOLA
    !     2 = WESTERN LARCH (WL)               LARIX OCCIDENTALIS
    !     3 = DOUGLAS-FIR (DF)                 PSEUDOTSUGA MENZIESII
    !     4 = GRAND FIR (GF)                   ABIES GRANDIS
    !     5 = WESTERN HEMLOCK (WH)             TSUGA HETEROPHYLLA
    !     6 = WESTERN REDCEDAR (RC)            THUJA PLICATA
    !     7 = LODGEPOLE PINE (LP)              PINUS CONTORTA
    !     8 = ENGLEMANN SPRUCE (ES)            PICEA ENGELMANNII
    !     9 = SUBALPINE FIR (AF)               ABIES LASIOCARPA
    !    10 = PONDEROSA PINE (PP)              PINUS PONDEROSA
    !    11 = WHITEBARK PINE (WB)              PINUS ALBICAULIS
    !    12 = PACIFIC YEW (PY)                 TAXUS BREVIFOLIA
    !    13 = QUAKING ASPEN (AS)               POPULUS TREMULOIDES
    !    14 = WESTERN JUNIPER (WJ)             JUNIPERUS OCCIDENTALIS
    !    15 = CURLLEAF MOUNTAIN-MAHOGANY (MC)  CERCOCARPUS LEDIFOLIUS
    !    16 = LIMBER PINE (LM)                 PINUS FLEXILIS
    !    17 = BLACK COTTONWOOD (CW)            POPULUS BALSAMIFERA VAR. TRICHOCARPA
    !    18 = OTHER SOFTWOODS (OS)
    !    19 = OTHER HARDWOODS (OH)

    select case (CFG_VARIANTCD)
    case ('CI')
      call INIT_ESTABLISHMENT(NSTK,FULL_NAME,ESINIT_STOADJ_CI,.false.,.false.,ESINIT_DELAY_USFS)
    case ('AK','EM','IE','KT')
      call INIT_ESTABLISHMENT(NSTK,FULL_NAME,ESINIT_STOADJ_ESTB,.true.,.true.,ESINIT_DELAY_USFS)
    case ('BC','BM','CA','CR','CS','EC','LS','NC','NE','OC','ON','OP','PN','SN','SO','TT','UT','WC','WS')
      call INIT_ESTABLISHMENT(STRP_NSTK,STRP_NAME,ESINIT_STOADJ_STRP,.false.,.false.,ESINIT_DELAY_STRP)
    case default
      call DISPATCH_UNBOUND('ESINIT_FAMILY')
    end select

  contains

    subroutine INIT_ESTABLISHMENT(NSTK,CNAME,INITIAL_STOADJ,FULL_ESTABLISHMENT,REOPEN_REPORT,RETRY_DELAY)
      use MYOPEN_MOD, only: MYOPEN
      use VARCFG_MOD, only: CFG_MAXSP
      use ESRANN_MOD, only: ESRNSD
      use ESHAP_MOD, only: LAUTAL, LINGRW, LSPRUT, IBLK, IDSDAT, INADV, IPINFO, IPRINT, ITRNRM, &
           &IYRLRM, JOREGT, KDTOLD, LOAD, MINREP, NPTIDS, NTALLY, CONFID, STOADJ, THRES1, THRES2, &
           &XTES, HTADJ, XESMLT
      use ESWSBW_MOD, only: NBWHST
      use CONTRL_MOD, only: KWDFIL
      implicit none

      !     CALLED FROM INITRE, ONLY ONCE, TO INITIALIZE REGEN. MODEL.

      ! Common blocks
      include 'PRGPRM.f90'

      ! Variables
      integer, intent(inout) :: NSTK
      character(len=*), intent(out) :: CNAME
      real, intent(in) :: INITIAL_STOADJ
      logical, intent(in) :: FULL_ESTABLISHMENT, REOPEN_REPORT
      integer, intent(in) :: RETRY_DELAY
      integer :: I,KODE,ICOUNT
      real    :: X
      logical :: LTEMP
      do I = 1,CFG_MAXSP
         HTADJ(I) = 0.0
         XESMLT(I) = 1.0
         10 continue
      end do
      ICOUNT = 0
      ITRNRM = 0
      NSTK = 0
      NBWHST = 0
      STOADJ = INITIAL_STOADJ
      CONFID = 5.0
      LINGRW = FULL_ESTABLISHMENT
      LAUTAL = FULL_ESTABLISHMENT
      LSPRUT = .true.
      IPRINT = 1
      INADV = 0
      LOAD = 0
      IBLK = 0
      MINREP = 50
      KDTOLD = -99
      IPINFO = 0
      NTALLY = 0
      IDSDAT = -9999
      IYRLRM = -9999
      XTES = 0.0
      THRES1 = 0.10
      THRES2 = 0.30
      call ESRNSD (.false.,X)
      NPTIDS = 0
      inquire (UNIT = JOREGT,OPENED = LTEMP)
      if (REOPEN_REPORT .or. .not.LTEMP) then
         CNAME = TRIM(KWDFIL)//'_RegenRpt.txt'
         !        CALL MYOPEN (JOREGT,CNAME,4,133, 0,1,1,0,KODE)
         call MYOPEN (JOREGT,CNAME,1,133, 0,1,1,0,KODE)
         do while (KODE /= 0)
            ICOUNT = ICOUNT + 1
            call SLEEP(RETRY_DELAY)
            call MYOPEN (JOREGT,CNAME,1,133, 0,1,1,0,KODE)
            if (ICOUNT .ge.5) then
               write(*,'(''OPEN FAILED FOR '',I4)') JOREGT
               exit
            end if
         end do
      end if
    end subroutine INIT_ESTABLISHMENT

  end subroutine ESINIT_FAMILY

  subroutine ESEZCR_FAMILY (JSTND,LKECHO)
    use ESHAP_MOD, only: INADV
    implicit none

    !     CALLED FROM INITRE WHEN NOTREES KEYWORD IS ENTERED.

    integer :: JSTND
    logical :: LKECHO

    INADV = 1
    if (LKECHO)write(JSTND,30)
    30 format(T12,'(EZCRUISE OPTION IN REGENERATION ESTABLISHMENT ',&
         &'MODEL IS AUTOMATICALLY INVOKED.)'  )
    return
  end subroutine ESEZCR_FAMILY

end module ESINIT_FAMILY_MOD
