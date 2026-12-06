!===============================================!
!   Adjust cubic volume for broken or dead tops   !
!===============================================!
! KT may return its species-specific merchantable factor early. When
! the factor does not apply, KT uses the shared taper equations with
! its original volume bounds. The other variants clamp merchantable
! volume to total volume and sawtimber volume to merchantable volume.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   CFTOPK_IE  ie/cftopk.f  AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS
!   CFTOPK_KT  kt/cftopk.f  KT
module CFTOPK_FAMILY_MOD
  implicit none
  private
  public :: CFTOPK_FAMILY

contains

  subroutine CFTOPK_FAMILY(ISPC,D,H,TCF,MCF,SCF,VMAX,LCONE,BARK,ITHT)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    logical :: LCONE
    integer :: ITHT,ISPC
    real    :: BARK,VMAX,MCF,TCF,SCF,H,D

    select case (CFG_VARIANTCD)
    case ('AK','BC','BM','CA','CI','CR','CS','EC','EM','IE','LS','NC','NE','OC','ON','OP','PN','SN','SO','TT','UT','WC','WS')
      call CORRECT_TOPKILL_VOLUME(.false.)
    case ('KT')
      call CORRECT_TOPKILL_VOLUME(.true.)
    case default
      call DISPATCH_UNBOUND('CFTOPK_FAMILY')
    end select

  contains

    subroutine CORRECT_TOPKILL_VOLUME(USE_KT_FACTOR)
      use KTFCTR_MOD, only: KTFCTR
      use BEHPRM_MOD, only: BEHPRM
      use BEHRE_MOD, only: BEHRE
      use COEFFS_MOD, only: AHAT, BHAT
      use CONTRL_MOD, only: STMP, TOPD, SCFTOPD, SCFSTMP
      implicit none

      ! THIS ROUTINE CORRECTS TOTAL CUBIC FOOT VOLUME AND MERCHANTABLE
      ! CUBIC FOOT VOLUME FOR BROKEN/DEAD TOPS.

      ! Routine updated May 2024 to account for both merchantiable top kill,
      ! as well as sawtimber cubic top kill.  -DW

      ! Common blocks
      include 'PRGPRM.f90'

      !  DIMENSION STATEMENT FOR INTERNAL ARRAYS.

      ! Variables
      logical, intent(in) :: USE_KT_FACTOR
      real    :: VOLT,HTRUNC,VOLTK,STUMP
      real    :: DMRCH,S3,VOLM,HTMRCH,DTRUNC,PHT,RCF

      !  IF TOTAL VOLUME IS GREATER THAN ZERO, ADJUST TOTAL VOLUME
      !  ESTIMATE FOR DEAD OR MISSING TOP; OTHERWISE RETURN.
      !  ASSUME IF TCFV = 0, THEN MCFV = 0 ALSO.

      if (TCF .le.0.) go to 50
      call BEHPRM (VMAX,D,H,BARK,LCONE)
      VOLT = BEHRE(0.0,1.0)

      !     COMPUTE TOTAL CUBIC VOLUME LOSS DUE TO TOPKILL. HEIGHT AT
      !     POINT OF TRUNCATION (HTRUNC) IS COMPUTED FROM ITRUNC. HEIGHT
      !     AND DIAMETER AT THE POINT OF TRUNCATION ARE THEN EXPRESSED AS
      !     RATIOS OF "NORMAL" HEIGHT AND DBH (PHT AND DTRUNC).

      HTRUNC = ITHT / 100.0
      PHT = 1. - (HTRUNC/H)
      if (PHT .lt.0.) PHT = 0.
      DTRUNC = PHT / (AHAT*PHT + BHAT)

      !     CORRECT FOR THE TRUNCATED TOP IN THE VN ESTIMATE USING THE
      !     RATIO OF VOLUME BELOW TRUNCATION TO TOTAL VOLUME.

      if (.not.LCONE) then
         VOLTK = BEHRE(PHT,1.0)
         TCF = TCF  *VOLTK/VOLT

         !     PROCESS CONES.

      else
         TCF = TCF  *(1.0-PHT**3)
      end if
      50 continue

      !  IF MERCHANTABLE CUBIC VOLUME IS GREATER THAN ZERO, ADJUST
      !  MERCHANTABLE VOLUME ESTIMATES FOR DEAD OR MISSING TOP.

      if (MCF.le.0.)go to 100

      !  SPECIAL KT VARIANT SECTION

      ! COMPUTE MERCH CUBIC FOOT VOLUME ADJUSTED FOR TOPKILL BY
      ! MULTIPLYING TOTAL CUBIC FOOT VOLUME BY A REDUCTION FACTOR
      ! FOR WP, WL, DF, GF, LP, AND PP.

      if (USE_KT_FACTOR) then
         RCF = 0.
         call KTFCTR(ISPC,TOPD(ISPC),D,RCF)
         if (RCF .gt.0.) then
            MCF = RCF*TCF
            SCF = MCF
            return
         end if
      end if

      STUMP = 1. - (STMP(ISPC)/H)
      DMRCH = TOPD(ISPC)/D
      HTMRCH = ((BHAT*DMRCH)/(1.0-(AHAT*DMRCH)))
      VOLT = BEHRE(HTMRCH,STUMP)
      if (.not.LCONE) then
         if (DTRUNC.gt.DMRCH) then

            !     CORRECT MERCHANTABLE VOLUME FOR TOP KILL.

            VOLTK = BEHRE(PHT,STUMP)
            MCF = MCF  *VOLTK/VOLT
         end if
      else

         !     PROCESS CONES.

         S3 = STUMP**3
         VOLM = S3-HTMRCH**3
         if (DTRUNC.gt.DMRCH) then

            !     CORRECT MERCHANTABLE VOLUME FOR TOP KILL (CONES ONLY).

            VOLTK = S3-PHT**3
            MCF = MCF*VOLTK/VOLM
         end if
      end if
      if (.not.USE_KT_FACTOR) then
         if (MCF.gt.TCF) MCF = TCF
         if (MCF.lt.0.) MCF = 0
      end if

      !  IF SAWTIMBER CUBIC VOLUME IS GREATER THAN ZERO, ADJUST
      !  SAWTIMBER CUBIC VOLUME ESTIMATES FOR DEAD OR MISSING TOP.

      if (SCF.le.0.)go to 100
      STUMP = 1. - (SCFSTMP(ISPC)/H)
      DMRCH = SCFTOPD(ISPC)/D
      HTMRCH = ((BHAT*DMRCH)/(1.0-(AHAT*DMRCH)))
      VOLT = BEHRE(HTMRCH,STUMP)
      if (.not.LCONE) then
         if (DTRUNC.gt.DMRCH) then

            !     CORRECT MERCHANTABLE VOLUME FOR TOP KILL.

            VOLTK = BEHRE(PHT,STUMP)
            SCF = SCF  *VOLTK/VOLT
         end if
      else

         !     PROCESS CONES.

         S3 = STUMP**3
         VOLM = S3-HTMRCH**3
         if (DTRUNC.gt.DMRCH) then

            !     CORRECT MERCHANTABLE VOLUME FOR TOP KILL (CONES ONLY).

            VOLTK = S3-PHT**3
            SCF = SCF*VOLTK/VOLM
         end if
      end if
      if (.not.USE_KT_FACTOR) then
         if (SCF.gt.MCF) SCF = MCF
         if (SCF.lt.0.) SCF = 0
      end if

      100 continue
      return
    end subroutine CORRECT_TOPKILL_VOLUME

  end subroutine CFTOPK_FAMILY

end module CFTOPK_FAMILY_MOD
