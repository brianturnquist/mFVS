!=========================================!
!   Compute stand mean annual increment   !
!=========================================!
! EM, IE, SO and UT compute the stand MAI from the site species with
! ADJMAI, using the FIA code of each species' proxy equation. IE also
! reports the site species and index on entry, and SO converts DF and
! hemlock site indices first. For the other variants MAICAL does nothing.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   MAICAL_EM  em/maical.f  EM
!   MAICAL_IE  ie/maical.f  IE
!   MAICAL_KT  kt/maical.f  CA, CI, CS, EC, KT, LS, NC, NE, OC, ON, OP, PN, SN, WC, WS
!   MAICAL_SO  so/maical.f  SO
!   MAICAL_UT  ut/maical.f  UT
module MAICAL_SHARED_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_EM, MAXSP_IE, MAXSP_SO, MAXSP_UT
  implicit none
  private
  public :: MAICAL_SHARED

  ! EM: FIA codes of the proxy equations, by EM species (formerly MAICAL_EM).
  !  SPECIES ORDER:
  !   1=WB,  2=WL,  3=DF,  4=LM,  5=LL,  6=RM,  7=LP,  8=ES,
  !   9=AF, 10=PP, 11=GA, 12=AS, 13=CW, 14=BA, 15=PW, 16=NC,
  !  17=PB, 18=OS, 19=OH
  !  SPECIES EXPANSION
  !  LM USES IE LM (ORIGINALLY FROM TT VARIANT)
  !  LL USES IE AF (ORIGINALLY FROM NI VARIANT)
  !  RM USES IE JU (ORIGINALLY FROM UT VARIANT)
  !  AS,PB USE IE AS (ORIGINALLY FROM UT VARIANT)
  !  GA,CW,BA,PW,NC,OH USE IE CO (ORIGINALLY FROM CR VARIANT)
  !  (ISPNUM CONTAINS THE FIA CODE FOR THE PROXY EQUATION FOR THE CALL TO
  !   SUBROUTINE **ADJMAI**)
  integer, parameter :: MAICAL_ISPNUM_EM(MAXSP_EM) = [&
       &119, 117, 202, 101, 019, 101, 108, 093, 021, 122,&
       &101, 101, 101, 101, 101, 101, 101, 122, 101]

  ! IE: FIA codes of the proxy equations, by IE species (formerly MAICAL_IE).
  integer, parameter :: MAICAL_ISPNUM_IE(MAXSP_IE) = [&
       &119,073,202,017,263,242,108,093,019,122,264,&
       &101,101,101,101,101,101,746,740,746,375,998,&
       &101]

  ! SO: FIA codes of the proxy equations, by SO species (formerly MAICAL_SO).
  !  SPECIES ORDER:
  !  1=WP,  2=SP,  3=DF,  4=WF,  5=MH,  6=IC,  7=LP,  8=ES,  9=SH,  10=PP,
  ! 11=JU, 12=GF, 13=AF, 14=SF, 15=NF, 16=WB, 17=WL, 18=RC, 19=WH,  20=PY,
  ! 21=WA, 22=RA, 23=BM, 24=AS, 25=CW, 26=CH, 27=WO, 28=WI, 29=GC,  30=MC,
  ! 31=MB, 32=OS, 33=OH
  integer, parameter :: MAICAL_ISPNUM_SO(MAXSP_SO) = [&
       &119, 117, 202, 015, 264, 122, 108, 093, 101, 122,&
       &101, 015, 021, 101, 101, 101, 101, 101, 101, 101,&
       &746, 746, 746, 746, 746, 746, 746, 746, 746, 746,&
       &746, 202, 746]

  ! UT: FIA codes of the proxy equations, by UT species (formerly MAICAL_UT).
  ! SPECIES ORDER FOR UTAH VARIANT:
  !  1=WB,  2=LM,  3=DF,  4=WF,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
  ! 11=PI, 12=WJ, 13=GO, 14=PM, 15=RM, 16=UJ, 17=GB, 18=NC, 19=FC, 20=MC,
  ! 21=BI, 22=BE, 23=OS, 24=OH
  ! VARIANT EXPANSION:
  ! GO AND OH USE OA (OAK SP.) EQUATIONS FROM UT
  ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
  ! RM AND UJ USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
  ! GB USES BC (BRISTLECONE PINE) EQUATIONS FROM CR
  ! NC, FC, AND BE USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
  ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
  ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
  ! OS USES OT (OTHER SP.) EQUATIONS FROM UT
  integer, parameter :: MAICAL_ISPNUM_UT(MAXSP_UT) = [&
       &101, 101, 202, 015, 093, 746, 108, 093, 019, 122,&
       &101, 101, 101, 101, 101, 101, 101, 101, 101, 746,&
       &746, 101, 101, 101]

contains

  subroutine MAICAL_SHARED
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    !  THIS SUBROUTINE CALCULATES THE MAI FOR THE STAND. IT IS CALLED
    !  FROM CRATET.

    select case (CFG_VARIANTCD)
    case ('EM')
      call ADJUST_MAI(MAICAL_ISPNUM_EM,.false.,.false.)
    case ('IE')
      call ADJUST_MAI(MAICAL_ISPNUM_IE,.true.,.false.)
    case ('CA','CI','CS','EC','KT','LS','NC','NE','OC','ON','OP','PN','SN','WC','WS')
      ! FOR INLAND EMPIRE THIS ROUTINE IS A DUMMY.
    case ('SO')
      call ADJUST_MAI(MAICAL_ISPNUM_SO,.false.,.true.)
    case ('UT')
      call ADJUST_MAI(MAICAL_ISPNUM_UT,.false.,.false.)
    case default
      call DISPATCH_UNBOUND('MAICAL_SHARED')
    end select

  contains

    subroutine ADJUST_MAI(ISPNUM,REPORT_SITE,CONVERT_SITE)
      use ADJMAI_MOD, only: ADJMAI
      use DBCHK_MOD, only: DBCHK
      use PLOT_MOD, only: ISISP, RMAI, SITEAR
      use CONTRL_MOD, only: ICYC, JOSTND
      implicit none

      ! Variables
      integer, intent(in) :: ISPNUM(:)
      logical, intent(in) :: REPORT_SITE,CONVERT_SITE
      logical :: DEBUG
      integer :: ISICD,IERR
      real    :: SSSI

      ! Check whether debugging is enabled
      call DBCHK (DEBUG,'MAICAL',6,ICYC)

      if (ISISP .eq.0) ISISP = 3
      if (REPORT_SITE) then
         if (DEBUG) write(JOSTND,4)ICYC,ISISP,SITEAR(ISISP)
         4 format(' ENTERING SUBROUTINE MAICAL  CYCLE =',I5,1X,I3,&
              &F6.2)
      else
         if (DEBUG) write(JOSTND,3)ICYC
         3 format(' ENTERING SUBROUTINE MAICAL  CYCLE =',I5)
      end if

      !   RMAI IS FUNCTION TO CALCULATE ADJUSTED MAI.

      SSSI = SITEAR(ISISP)
      if (SSSI .eq.0.) SSSI = 140.0
      if (CONVERT_SITE) then
         !   IF SPECIES IS DF CONVERT COCHRAN SITE INDEX TO MCARDLE SITE
         !   INDEX. IF SPECIES IS HEMLOCK CONVERT SITE INDEX TO ENGLISH
         !   (SITE INDEX WAS PUBLISHED IN METRIC).
         if (ISISP .eq.3) SSSI = -43.78 + 2.16*SSSI
         if (ISISP .eq.5) SSSI = SSSI*3.28
      end if
      ISICD = ISPNUM(ISISP)
      RMAI = ADJMAI(ISICD,SSSI,10.0,IERR)
      if (RMAI .gt.128.0)RMAI = 128.0
      if (DEBUG) write(JOSTND,10)ICYC,RMAI
      10 format(' LEAVING SUBROUTINE MAICAL  CYCLE =',I5,5X,'RMAI =',F10.3)
      return
    end subroutine ADJUST_MAI

  end subroutine MAICAL_SHARED

end module MAICAL_SHARED_MOD
