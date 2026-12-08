!========================!
!   fire/base : fmmain   !
!========================!
! FIRE-BASE $Id$
! Checked home of FMMAIN (SP11 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; fire/base/fmmain.f90 keeps
! the legacy external procedure.
module FMMAIN_MOD
  implicit none
  private
  public :: FMMAIN

contains

  subroutine FMMAIN
    use CMDLINE_MOD, only: fvsGetRtnCode
    use EVTSTV_MOD, only: EVSET4, EVTSTV
    use FMCBA_MOD, only: FMCBA
    use FMSOUT_MOD, only: FMSOUT
    use FMPOFL_MOD, only: FMPOFL
    use FMTRET_MOD, only: FMTRET, FMFMOV
    use FMUSRFM_MOD, only: FMUSRFM
    use FMBURN_MOD, only: FMBURN
    use FMSSUM_MOD, only: FMSSUM
    use FMPOCR_MOD, only: FMPOCR
    use FMCFMD2_MOD, only: FMCFMD3
    use FMDOUT_MOD, only: FMDOUT
    use FMCRBOUT_MOD, only: FMCRBOUT
    use FMCHRVOUT_MOD, only: FMCHRVOUT
    use FMSNAG_MOD, only: FMSNAG
    use FMCWD_MOD, only: FMCWD
    use FMCADD_MOD, only: FMCADD
    use FMOLDC_MOD, only: FMOLDC
    use FMSVSYNC_MOD, only: FMSVSYNC
    use DBCHK_MOD, only: DBCHK
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use FMCOM_MOD, only: BURNYR, CRBURN, CWD2B, CWD2B2, FIRKIL, FMICR, FMORTMLT, FMPROB, &
         &IFMYR1, IFMYR2, LFMON, NYRS
    use FMFCOM_MOD, only: BURNED, BURNLV, BURNCR, PBRNCR, SMOKE
    use ARRAYS_MOD, only: DBH, ICR, ISP, PROB
    use CONTRL_MOD, only: LFIRE, ICYC, ITRN, JOSTND, NSPGRP, ISPGRP, IY
    implicit none

    !     THIS ROUTINE IS THE 'MAIN' FIRE ROUTINE. IT LOOPS OVER
    !     THE YEARS WITHIN A CYCLE, AND LOOPS OVER EACH STAND, EACH
    !     YEAR. IT CALLS MANY OF THE DIFFERENT PARTS OF THE FIRE MODEL.
    !     FMD IS DOMINANT FUEL MODEL.

    !     CALLED FROM -- GRADD  (SINGLE-STAND)
    !     CALLS: EVSET4
    !            FMCBA
    !            FMBURN
    !            FMCADD
    !            FMCWD
    !            FMDOUT
    !            FMGSTD
    !            FMSNAG
    !            FMSOUT
    !            FMSSUM
    !            FMTRET

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    ! Variables
    logical :: DEBUG
    integer :: I,IYR,IL,ISZ,IDC,ITM,IRTNCD
    integer :: FMD
    !     Variables that support the use of FMORTMLT
    integer :: MYACTS(1),NTODO,ITODO,NPRM,IACT,IDSP
    real    :: PRMS(4)
    data     MYACTS/2554/

    !     CHECK FOR DEBUG.

    call DBCHK (DEBUG,'FMMAIN',6,ICYC)
    if (DEBUG) write(JOSTND,6) ICYC,LFMON
    6 format(' ENTERING FMMAIN CYCLE = ',I2,' LFMON=',L2)

    !     RETURN IF THE FIRE MODEL IS NOT ACTIVE

    if (.not. LFMON) return

    !     SET EVENT MONITOR VARIABLES (FROM **EVTSTV**)
    !     420 FIRE 0 IF STAND HAS NO FIRE, 1 IF FIRE OCCURS (FM)

    call EVSET4(20, 0.0)
    LFIRE = .false.

    !     Calculate the number of years in this cycle so that the decomposition
    !     rates can be adjusted correctly for variable cycle lengths.
    !     This is necessary as we move from the FFE working on annual timesteps
    !     to cycle timesteps. (note: this value is the same as IFINT)

    NYRS = IY(ICYC+1) - IY(ICYC)

    !     Loop over the years within the cycle

    IFMYR1 = IY(ICYC)
    IFMYR2 = IY(ICYC+1) - 1
    if (DEBUG) write(JOSTND,7) IFMYR1,IFMYR2, BURNYR, ITRN
    7 format(' IN FMMAIN IFMYR1 IFMYR2 BURNYR ITRN= ',5I5)

    !     Process FMORTMLT

    FMORTMLT = 1.
    call OPFIND(1,MYACTS,NTODO)
    if (NTODO.gt.0) then
       do ITODO = 1,NTODO
          call OPGET(ITODO,4,IDSP,IACT,NPRM,PRMS)
          call OPDONE(ITODO,IY(ICYC))
          IDSP = IFIX(PRMS(2))
          do I = 1,ITRN
             if (IDSP .gt.0.and. ISP(I) .ne. IDSP) cycle
             if (IDSP .lt.0) then
                if (-IDSP .gt. NSPGRP) cycle
                if (.not.any(ISPGRP(-IDSP,2:ISPGRP(-IDSP,1)+1) .eq. ISP(I))) cycle
             end if
             if (DBH(I).ge.PRMS(3) .and. DBH(I).lt.PRMS(4))&
                  &FMORTMLT(I) = PRMS(1)
          end do
          if (DEBUG) write(JOSTND,8) PRMS(1),IDSP,PRMS(3),PRMS(4)
          8 format(' FMORTMLT SET TO',F10.4,' FOR SPECIES I=',I3,&
               &' MIND=',F6.2,' MAXD=',F7.1)
       end do
    end if

    ! REMOVE THE LOOP FOR RUNNING THIS JUST ON CYCLE BOUNDARIES...
    !     and set IYR to be the cycle year.
    IYR = IFMYR1
    !      DO IYR = IFMYR1,IFMYR2

    if (DEBUG) write(JOSTND,9) IYR,BURNYR
    9 format(' IN FMMAIN IYR BURNYR= ',2I5)

    !        INITIALIZE THE CROWN RATIO IF ON THE FIRST YEAR
    !        OF THE CYCLE.  THIS IS REQUIRED BECAUSE CUTS MAY HAVE
    !        CHANGED THE CROWN RATIO IN SUPPORT OF THE PRUNE KEYWORD
    !        AND REGENT MAY CHANGE IT IN THE NI VARIANT.
    !         NOTE: cycle-boundary version no longer needs to check year

    do I = 1,ITRN
       FMPROB(I) = PROB(I)
       FMICR(I) = ICR(I)
       FIRKIL(I) = 0.0
    end do

    !        Initialize some Key variables. (R&C 07/09/96)

    SMOKE(1) = 0.0
    SMOKE(2) = 0.0
    CRBURN = 0.0
    BURNCR = 0.0
    PBRNCR = 0.0
    do IL = 1,MXFLCL
       BURNED(1,IL) = 0.0
       BURNED(2,IL) = 0.0
       BURNED(3,IL) = 0.0
    end do
    BURNLV(1) = 0.0
    BURNLV(2) = 0.0

    !        Calculate the dominant cover type (as basal area)
    !        Note that in the single stand case, this only needs to be
    !        done once per cycle unless a burn has occurred during the cycle

    call FMCBA (IYR,0)

    !        This resets the value of cwdcut, which is based on salvage
    !        removal, back to zero in all but the first year of a cycle.
    !        This is necessary since the call to fmsalv was moved to fmsdit,
    !        which is only called at the beginning of each cycle.  since
    !        salvage cuts now only occur on cycle breaks, cwdcut should
    !        always be zero in all other years.
    !         NOTE: cycle-bouncary version no longer needs this, since
    !                 IYR=IFMYR1 always

    !         IF (IYR .NE. IFMYR1) CWDCUT = 0.

    !     END OF INITIALIZATION PART OF ROUTINE

    !     DO VARIOUS ACTIVITIES AND TREATMENTS

    !        Do fuel treatment (jackpot burns and pile burns).

    call FMTRET (IYR)

    !        Do FuelMove keyword (formerly in FMCWD)

    call FMFMOV(IYR)

    !        Check on user-specified fm definitions and
    !        process any fueltret keywords.

    call FMUSRFM (IYR, FMD)

    !        Simulate actual fires
    call FMBURN (IYR, FMD, .true.)

    !     PRINT ALL OUTPUT FILES

    !        Print out the current snag list (if requested)

    call FMSOUT (IYR)
    call FMSSUM (IYR)

    !        Potential fire report

    !  CALL FMPOCR SO THE CANOPY FUELS PROFILE TABLE IS PRINTED
    !  AT THE CORRECT TIME.
    !  CALL NEW ROUTINE TO LOAD INFORMATION FOR CALCULATING THE
    !  FUEL MODEL VARIABLES, BUT ONLY CALL THIS TIME IF A FIRE OCCURRED.

    call FMPOCR(IYR,2)
    if (BURNYR .eq. IYR) then
       call FMCFMD3(IYR, FMD)
    end if

    !  CALCULATE AND PRINT THE POTENTIAL FLAME LENGTH REPORT

    call FMPOFL (IYR, FMD, .true.)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    !        Print the stand-level fuel output table

    call FMDOUT (IYR)

    !        Print the stand-level main carbon report

    call FMCRBOUT (IYR)

    !        Print the stand-level harvest products carbon report

    call FMCHRVOUT (IYR)

    !        If this is the first year, call evtstv to compute user-defined
    !        variables. there will not be any to compute unless some are a
    !        function of previously undefined variables. We set all the fire-
    !        related variables to undefined so any compute expressions that
    !        are functions of them will be undefined...this call attempts to
    !        compute them after they have been defined. There may be unintended
    !        side effects of this code!

    call EVTSTV (iyr)

    !        UPDATE SNAG AND CWD POOLS

    !        temporarlily reset teh value of NYRS to 1 so that we don't need to change the code again
    NYRS = 1

    do IYR = IFMYR1,IFMYR2

       !          Update conditon of existing snags for the current year.

       call FMSNAG (IYR, IY(1))

       !          Update coarse woody debris pools

       call FMCWD(IYR)

       !          Add this year's litterfall, crown breakage, and snag-crown-fall
       !          to the CWD pools.

       call FMCADD

       !          Copy CWD2B2 onto CWD2B (i.e., add debris from all snags
       !          killed in the previous year to the pools of material
       !          scheduled to fall in the upcoming years), and zero out CWD2B2.
       !          (This used to be in FMSDIT and was moved so that it occurs
       !          before any cuts that may occur next cycle.)

       do ISZ = 0,5
          do IDC = 1,4
             do ITM = 1,TFMAX
                CWD2B(IDC,ISZ,ITM) = CWD2B(IDC,ISZ,ITM)&
                     &+ CWD2B2(IDC,ISZ,ITM)
                CWD2B2(IDC,ISZ,ITM) = 0.0
             end do
          end do
       end do

    end do

    !        change NYRS back to its original value
    NYRS = IY(ICYC+1) - IY(ICYC)

    !        In the last year of each cycle, record some information about
    !        crown size for use in determining litterfall in the next cycle.

    !        IF (IYR .EQ. IFMYR2) CALL FMOLDC
    call FMOLDC

    call FMSVSYNC

    return
  end subroutine FMMAIN

end module FMMAIN_MOD
