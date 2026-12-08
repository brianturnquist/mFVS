!=====================!
!   Snag fall rates   !
!=====================!
! All five forms share the post-fire rates RSOFT and RSMAL. They differ
! in the base fall rate and its use: the linear base equation (with
! the CS, SN and CI rules of FMSFALL_BASE), EM's 12-inch break, LS's
! newer equation, NE's interpolated rates, and the R6 model of FMR6SDCY
! and FMR6FALL. Each form keeps its original statements.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   FMSFALL_BASE  fire/base/fmsfall.f  BC, CA, CI, CS, IE, KT, NC, OC, SN, WS
!   FMSFALL_EM    fire/em/fmsfall.f  EM
!   FMSFALL_LS    fire/ls/fmsfall.f  LS, ON
!   FMSFALL_NE    fire/ne/fmsfall.f  NE
!   FMSFALL_PN    fire/pn/fmsfall.f  AK, BM, EC, OP, PN, WC
module FMSFALL_SHARED_MOD
  implicit none
  private
  public :: FMSFALL_SHARED

  ! Fall-rate forms, one for each former implementation.
  integer, parameter :: FALL_BASE = 1, FALL_EM = 2, FALL_LS = 3, FALL_NE = 4, FALL_R6 = 5

contains

  subroutine FMSFALL_SHARED(IYR,KSP,D,ORIGDEN,DENTTL,ISWTCH,&
       &RSOFT,RSMAL,DFALLN)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    integer :: ISWTCH,IYR,KSP
    real    :: D,DENTTL,DFALLN,ORIGDEN,RSOFT,RSMAL

    select case (CFG_VARIANTCD)
    case ('BC','CA','CI','CS','IE','KT','NC','OC','SN','WS')
      call SNAG_FALL(FALL_BASE)
    case ('EM')
      call SNAG_FALL(FALL_EM)
    case ('LS','ON')
      call SNAG_FALL(FALL_LS)
    case ('NE')
      call SNAG_FALL(FALL_NE)
    case ('AK','BM','EC','OP','PN','WC')
      call SNAG_FALL(FALL_R6)
    case default
      call DISPATCH_UNBOUND('FMSFALL_SHARED')
    end select

  contains

    subroutine SNAG_FALL(FORM)
      use VARCFG_MOD, only: CFG_VARIANTCD
      use ALGSLP_MOD, only: ALGSLP
      use FMR6SDCY_MOD, only: FMR6SDCY
      use FMR6FALL_MOD, only: FMR6FALL
      use DBCHK_MOD, only: DBCHK
      use FMCOM_MOD, only: ALLDWN, BURNYR, FALLX, NZERO, PBSOFT, PBSMAL, PBTIME
      use CONTRL_MOD, only: ICYC, JOSTND
      implicit none

      !     SNAG FALL PREDICTION

      !   Purpose:
      !     This routine calculates the base fall rates for snags, based
      !     on species, DBH (large vs small), and whether we're down to the
      !     last 5% of the snag's original stem/ac representation.

      !     The logic in this routine was extracted from its original
      !     location in FMSNAG, in order to generalize the logic for use
      !     with both the FFE snag pools, and the base FVS model snag records.

      !   Called from: FMSNAG to compute fall rate for a given FFE snag pool.
      !                SVSNAGE to compute fall rate for a given FVS snag record.

      !   Local variable definitions:
      !     BASE:    Base rate-of-fall for snags of this size (I.E., rate for
      !              snags with FALLX=1)
      !     D:       Diameter of current snag pool/record.
      !     DENTTL:  If called from FMSNAG:
      !                 Sum of DENIH + DENIS for current snag pool (sum of
      !                 hard + soft snags/ac).
      !              If called from SVSNAGE:
      !                 The total number of SVS snag records still standing
      !                 that were generated from the same source tree, in
      !                 the same year, as the current snag record.
      !     DFALLN:  Target density of snags to fall under normal conditions
      !              (where hard and soft snags fall at the same rate).
      !     DZERO:   Density level (#/acre), at which snag is considered
      !              equal to ZERO.
      !     FALLM2:  Rate-of-fall for last 5% of lrg snags in current record
      !     ISWTCH:  =1 if FMSNAG called this subroutine.
      !              =2 if SVSNAGE called this subroutine.
      !     KSP:     Species number for current snag pool/record.
      !     ORIGDEN: If called from FMSNAG:
      !                 The density (stems per acre) of snags at the time of
      !                 death, for the current snag pool.
      !              If called from SVSNAGE:
      !                 The total number of SVS snag records that were
      !                 generated from the same source tree, in the same
      !                 year, as the current snag record.
      !     RSMAL:   Rate of snag fall implied by PBSMAL and PBTIME
      !     RSOFT:   Rate of snag fall implied by PBSOFT and PBTIME

      !   Common variable definitions:
      !     ALLDWN:  Time by which the last 5% of lrg snags in each group
      !              have all fallen.
      !     FALLX:   Rate-of-FALL correction factors for each species.
      !              Adjusts fall rates for each species, relative to rate
      !              predicted by base equation for a single base spp (PP in
      !              NI variant).
      !              Internal FALLX values can be overridden by the user, via
      !              the SNAGFALL keyword.

      ! Common blocks
      include 'PRGPRM.f90'
      include 'FMPARM.f90'

      ! Variables
      integer, intent(in) :: FORM
      integer :: JADJ,JSML,JYRSOFT
      logical :: DEBUG
      real    :: BASE,DVALS(3),DZERO,FALLM2,FRATE(3),MODRATE,X
      real    :: RDANUW
      integer :: IDANUW

      ! NE rates at its diameter breakpoints.
      data DVALS / 1.0, 5.0, 12.0 /
      data FRATE / 0.20, 0.0667, 0.04 /

      !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

      IDANUW = ISWTCH
      if (FORM .eq. FALL_R6) then
         RDANUW = ORIGDEN

         !  Check for debug:

         call DBCHK (DEBUG,'FMSFALL',7,ICYC)
      end if

      !  In the first year after a fire, some work is required to determine
      !  what fall rates to use in the coming years.  First, calculate
      !  RSOFT and RSMAL.  These rates are the constant proportion
      !  of snags that must fall each year in order for a total proportion
      !  PBSOFT (or PBSMAL) of snags to have fallen after PBTIME (e.g.,
      !  28% of remaining snags must fall every year in order for 90% of
      !  the initial number to have fallen in 7 years:  (1-0.28)**7 = 0.1).
      !  This could be done outside the snag loop except when either PBSOFT
      !  or PBSMAL equals 1, which may often be the case.  So it's done here.

      DFALLN = 0.
      RSOFT = 0.0
      RSMAL = 0.0
      if (DENTTL .le.0) return
      if ((IYR - BURNYR) .lt. PBTIME) then
         DZERO = NZERO / 50.0

         if (PBSOFT .gt.0.0) then
            if (PBSOFT .lt.1.0) then
               RSOFT = 1 - EXP( LOG(1-PBSOFT) / PBTIME )
            else
               RSOFT = 1 - EXP( LOG(DZERO/DENTTL) / PBTIME )
            end if
         end if

         if (PBSMAL .gt.0.0) then
            if (PBSMAL .lt.1.0) then
               RSMAL = 1 - EXP( LOG(1-PBSMAL) / PBTIME )
            else
               RSMAL = 1 - EXP( LOG(DZERO/DENTTL) / PBTIME )
            end if
         end if
      end if

      select case (FORM)
      case (FALL_BASE)
         !  Calculate the density of snags in this record that would fall under
         !  normal conditions. This depends on species, DBH and whether 5% are
         !  left.

         BASE = -0.001679 * D + 0.064311
         if (BASE .lt.0.01) BASE = 0.01

         !     CS/SN SHARE THE CAPPED-RATE, 12-INCH ALGORITHM. KEEP THEIR
         !     SPECIES-1 DIFFERENCE, THEN RETURN BEFORE THE CI/IE ALGORITHM.

         if (CFG_VARIANTCD.eq.'CS'.or.CFG_VARIANTCD.eq.'SN') then
            !  In Ozarks, fall down breakpt dbh is 12 inches. Also for redcedar
            !  and juniper species snags, the last 5% last long, even for small trees.

            MODRATE = BASE * FALLX(KSP)
            if (MODRATE .gt.1) MODRATE = 1
            if ((D .lt.12.0) .and. ((CFG_VARIANTCD.eq.'CS'.and.KSP.gt.2).or.&
                 &(CFG_VARIANTCD.eq.'SN'.and.KSP.ne.2))) then
               DFALLN = MODRATE * ORIGDEN
            else

               !  Near 5%, fall at least as many lrg snags as should fall at
               !  final rate-of-fall, but be sure not to fall more than this
               !  many below 5% all at once. This requires calculating FALLM2.
               !  First, find the time X at which 5% of snags will be left
               !  (proportion standing = -BASE*FALLX*time + 1).

               X = (0.05 - 1) / (-1*MODRATE)

               !  Then find the slope of the line that passes from
               !  5% at this time to 0% at ALLDWN (adjusted for the different
               !  FALLX values). If ALLDWN <= time at which 5% left, assign
               !  a slope of -2 (removes last 5% of snags immediately). The
               !  negative of this slope is the rate FALLM2.

               if (ALLDWN(KSP) .le. X) then
                  FALLM2 = 2
               else
                  FALLM2 = 0.05 / (ALLDWN(KSP) - X)
               end if

               !  Now proceed to calculate how many snags should normally fall.

               if (DENTTL .le. (0.05*ORIGDEN)) then
                  DFALLN = FALLM2 * ORIGDEN
               else
                  DFALLN = MODRATE * ORIGDEN
                  if (DENTTL .lt. (DFALLN + 0.05*ORIGDEN)) then
                     DFALLN = DENTTL - (ORIGDEN * (0.05 - FALLM2))
                  end if
               end if
            end if

            return
         end if

         if (D .lt.18.0) then
            DFALLN = BASE * FALLX(KSP) * ORIGDEN
         else

            !  Reduce base rate for larger spruce and larger larch.
            !  Marcot's eqn is too fast (20 yrs @ 15 in DBH vs 95 yrs @ 24 in DBH)

            ! THIS ADJUSTMENT BELONGS ONLY TO CI. THE OTHER CONSUMERS USED
            ! THE IE IMPLEMENTATION, WHICH LEAVES BASE UNCHANGED HERE.

            if (CFG_VARIANTCD .eq. 'CI') then
               if (KSP .eq.8.or. KSP .eq.2) BASE = MAX(0.01, BASE * 0.32)
            end if

            !  Near 5%, fall at least as many lrg snags as should fall at
            !  final rate-of-fall, but be sure not to fall more than this
            !  many below 5% all at once. This requires calculating FALLM2.
            !  First, find the time X at which 5% of snags will be left
            !  (proportion standing = -BASE*FALLX*time + 1).

            X = (0.05 - 1) / (-BASE*FALLX(KSP))

            !  Then find the slope of the line that passes from
            !  5% at this time to 0% at ALLDWN (adjusted for the different
            !  FALLX values). If ALLDWN <= time at which 5% left, assign
            !  a slope of -2 (removes last 5% of snags immediately). The
            !  negative of this slope is the rate FALLM2.

            if (ALLDWN(KSP) .le. X) then
               FALLM2 = 2
            else
               FALLM2 = 0.05 / (ALLDWN(KSP) - X)
            end if

            !  Now proceed to calculate how many snags should normally fall.

            if (DENTTL .le. (0.05*ORIGDEN)) then
               DFALLN = FALLM2 * ORIGDEN
            else
               DFALLN = BASE * FALLX(KSP) * ORIGDEN
               if (DENTTL .lt. (DFALLN + 0.05*ORIGDEN)) then
                  DFALLN = DENTTL - (ORIGDEN * (0.05 - FALLM2))
               end if
            end if
         end if

      case (FALL_EM)
         !     Calculate the density of snags in this record that would fall under
         !     normal conditions.  This depends on species, dbh and whether 5% are
         !     left.

         BASE = -0.001679 * D + 0.064311
         if (BASE .lt.0.01) BASE = 0.01
         if (D .lt.12.0) then
            DFALLN = BASE * FALLX(KSP) * ORIGDEN
         else

            !     Near 5%, fall at least as many lg. snags as should fall at
            !     final rate-of-fall, but be sure not to fall more than this
            !     many below 5% all at once.  This requires calculating FALLM2.
            !     First, find the time X at which 5% of snags will be left
            !     (proportion standing = -BASE*FALLX*time + 1).

            X = (0.05 - 1) / (-BASE*FALLX(KSP))

            !     Then find the slope of the line that passes from
            !     5% at this time to 0% at ALLDWN (adjusted for the different
            !     FALLX values).  If ALLDWN <= time at which 5% left, assign
            !     a slope of -2 (removes last 5% of snags immediately).  The
            !     negative of this slope is the rate FALLM2.

            if (ALLDWN(KSP) .le. X) then
               FALLM2 = 2
            else
               FALLM2 = 0.05 / (ALLDWN(KSP) - X)
            end if

            !       Now proceed to calculate how many snags should normally fall.

            if (DENTTL .le. (0.05*ORIGDEN)) then
               DFALLN = FALLM2 * ORIGDEN
            else
               DFALLN = BASE * FALLX(KSP) * ORIGDEN
               if (DENTTL .lt. (DFALLN + 0.05*ORIGDEN)) then
                  DFALLN = DENTTL - (ORIGDEN * (0.05 - FALLM2))
               end if
            end if
         end if

      case (FALL_LS)
         !  Calculate the density of snags in this record that would fall under
         !  normal conditions. This depends on species, DBH and whether 5% are
         !  left.

         BASE = -0.006 * D + 0.18 ! note - this is a new equation

         !  In LS-FFE, fall down breakpt dbh is 18 inches (except for cedar and
         !  tamarack, where it is 12 inches).

         MODRATE = BASE * FALLX(KSP)
         if (MODRATE .lt.0.01) MODRATE = 0.01
         if (MODRATE .gt.1) MODRATE = 1
         if (D .lt.12.0) then
            DFALLN = MODRATE * ORIGDEN
         else if ((D .lt.18.0) .and. (KSP .ne.10) .and.&
              &(KSP .ne.11) .and. (KSP .ne.14)) then
            DFALLN = MODRATE * ORIGDEN
         else

            !  Near 5%, fall at least as many lrg snags as should fall at
            !  final rate-of-fall, but be sure not to fall more than this
            !  many below 5% all at once. This requires calculating FALLM2.
            !  First, find the time X at which 5% of snags will be left
            !  (proportion standing = -BASE*FALLX*time + 1).

            X = (0.05 - 1) / (-1*MODRATE)

            !  Then find the slope of the line that passes from
            !  5% at this time to 0% at ALLDWN (adjusted for the different
            !  FALLX values). If ALLDWN <= time at which 5% left, assign
            !  a slope of -2 (removes last 5% of snags immediately). The
            !  negative of this slope is the rate FALLM2.

            if (ALLDWN(KSP) .le. X) then
               FALLM2 = 2
            else
               FALLM2 = 0.05 / (ALLDWN(KSP) - X)
            end if

            !  Now proceed to calculate how many snags should normally fall.

            if (DENTTL .le. (0.05*ORIGDEN)) then
               DFALLN = FALLM2 * ORIGDEN
            else
               DFALLN = MODRATE * ORIGDEN
               if (DENTTL .lt. (DFALLN + 0.05*ORIGDEN)) then
                  DFALLN = DENTTL - (ORIGDEN * (0.05 - FALLM2))
               end if
            end if
         end if

      case (FALL_NE)
         !  Calculate the density of snags in this record that would fall under
         !  normal conditions. This depends on species, DBH and whether 5% are
         !  left.

         BASE = ALGSLP(D,DVALS,FRATE,3)

         !  In NE-FFE, fall down breakpt DBH is 20 inches.

         MODRATE = BASE * FALLX(KSP)
         if (MODRATE .lt.0.01) MODRATE = 0.01
         if (MODRATE .gt.1) MODRATE = 1
         if (D .lt.20.0) then
            DFALLN = MODRATE * ORIGDEN
         else

            !  Near 5%, fall at least as many lrg snags as should fall at
            !  final rate-of-fall, but be sure not to fall more than this
            !  many below 5% all at once. This requires calculating FALLM2.
            !  First, find the time X at which 5% of snags will be left
            !  (proportion standing = -BASE*FALLX*time + 1).

            X = (0.05 - 1) / (-1*MODRATE)

            !  Then find the slope of the line that passes from
            !  5% at this time to 0% at ALLDWN (adjusted for the different
            !  FALLX values). If ALLDWN <= time at which 5% left, assign
            !  a slope of -2 (removes last 5% of snags immediately). The
            !  negative of this slope is the rate FALLM2.

            if (ALLDWN(KSP) .le. X) then
               FALLM2 = 2
            else
               FALLM2 = 0.05 / (ALLDWN(KSP) - X)
            end if

            !  Now proceed to calculate how many snags should normally fall.

            if (DENTTL .le. (0.05*ORIGDEN)) then
               DFALLN = FALLM2 * ORIGDEN
            else
               DFALLN = MODRATE * ORIGDEN
               if (DENTTL .lt. (DFALLN + 0.05*ORIGDEN)) then
                  DFALLN = DENTTL - (ORIGDEN * (0.05 - FALLM2))
               end if
            end if
         end if

      case (FALL_R6)
         !  Calculate the density of snags in this record that would fall under
         !  normal conditions.  This depends on species, dbh and whether 5% are
         !  left.

         !  Call fmr6sdcy now because snag decay affects the snag fall rate through
         !  an adjustment factor.  Also, fmr6sdcy holds the dbh breakpoints used
         !  to determine whether a snag is small, or large.

         call FMR6SDCY(KSP, D, JYRSOFT, JADJ, JSML)

         !  Call fmr6all to determine the snag fall rate.

         call FMR6FALL(KSP, JSML, JADJ, BASE)
         DFALLN = BASE * FALLX(KSP) * DENTTL

         if (DEBUG) then
            write(JOSTND,8) KSP, D, JSML, JADJ, JYRSOFT
            8 format(' FMSFALL KSP=',I5,' DBHS=',F6.2,' JSML=',I3,' JADJ=',I3,&
                 &' JYRSOFT=',I5)
            write(JOSTND,9) BASE, FALLX(KSP)
            9 format(' FMSNAG BASE=',F6.3,' FALLX=',F6.2)
         end if
      end select
      return
    end subroutine SNAG_FALL

  end subroutine FMSFALL_SHARED

end module FMSFALL_SHARED_MOD
