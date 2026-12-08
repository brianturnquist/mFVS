!=================!
!   rd : rdprin   !
!=================!
! RD $Id$
! BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS implementation of
! RDPRIN (SP08 + MOD14), renamed RDPRIN_RD. Each of these variants' BINDIMPL
! routine binds it to the dispatcher in dispatch/exrd_mod.f90 when the program
! is loaded; callers use the dispatcher. The bodies are unchanged.
module RDPRIN_RD_MOD
  implicit none
  private
  public :: RDPRIN_RD

contains

  subroutine RDPRIN_RD (IRRTR)
    use RDROOT_MOD, only: RDROOT
    use RDSSIZ_MOD, only: RDSSIZ
    use RDSTP_MOD, only: RDSTP
    use DBCHK_MOD, only: DBCHK
    use RDCOM_MOD, only: IDITYP, IRTSPC, ISPS, ISTFLG, JRAGED, PROOT, RSLOP, SAREA, STCUT
    use RDARRY_MOD, only: FPROB, PROBI, PROBIU
    use RDADD_MOD, only: RRTINV, DEDAGE, IPRFL, MAXRR
    use ARRAYS_MOD, only: DBH, ISP, PROB
    use PLOT_MOD, only: FINT, GROSPC
    use CONTRL_MOD, only: ICYC, JOSTND, FINTM
    implicit none

    !  THIS SUBROUTINE CALCULATES THE NUMBER OF TREES PER ACRE THAT EACH
    !  TREE RECORD REPRESENTS FOR THE ROOT DISEASE MODEL TREE CLASSES PROBI,
    !  FPROB,PROBIU AND PROPI. THIS ROUTINE IS CALLED FROM NOTRE. THESE
    !  INITIAL CALCULATIONS ARE MODIFIED IN RRINIT TO PUT THEM ON THE PROPER
    !  ACERAGE BASIS. IPRFL=0 IF TREE IS OUTSIDE DISEASE PATCH,IPRFL=1-3
    !  IF TREE IS INSIDE PATCH AND INFECTED WITH CORRESPONDING SEVERITY,
    !  IPRFL=4 IF IT IS A DEAD INFECTED STUMP AND IPRFL=5 IF TREE IS INSIDE
    !  PATCH AND NOT INFECTED
    !  THIS ROUTINE IS SKIPPED IF THE DISEASE IS BEING INITIALIZED MANUALLY

    !  CALLED BY :
    !     NOTRE   [PROGNOSIS]

    !  CALLS     :
    !     NONE

    !  PARAMETERS :
    !     IRRTR  -

    ! REVISION HISTORY:
    !   21-MAY-2002  Lance R. David (FHTET)
    !     The previous date of change was March 1, 1995.
    !     The TPA represented by dead tree records was unadjusted as
    !     described at the point of change below and further described in
    !     the FVS subroutine NOTRE. To facilitate the unadjustment, FVS
    !     common PLOT.F77 was added.
    !     This error was discovered by Don Robinson of ESSA.
    !   17-JUN-2002  Lance R. David (FHTET)
    !     Added debug.
    !   08/29/14 Lance R. David (FMSC)
    !     Added implicit none and declared variables.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'RDPARM.f90'

    ! Variables
    logical :: DEBUG
    integer :: IDI,IRRTR,ISL,KSP
    real    :: ANS,HHT,PROBB,RTD

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'RDPRIN',6,ICYC)

    !     IF ROOT DISEASE NOT BEING INITIALIZED BY INPUT TREELIST SKIP
    !     TREES/ACRE ASSIGNMENTS. ALSO SKIP IF NUMBER OF TREES > IRRTRE
    !     UNLESS THEY ARE DISEASED STUMPS

    !      IF (.NOT. RRTINV .OR. IRRTR .GT. IRRTRE) GOTO 50
    if (.not. RRTINV) goto 50
    if (IRRTR .gt. IRRTRE .and. IPRFL(IRRTR) .ne.4) goto 50

    !     PROCESS TREES TO MAKE INITIAL CALCULATION

    if (IPRFL(IRRTR) .eq.0) then

       !       TREE IS UNINFECTED

       FPROB(IRRTR) = PROB(IRRTR)

    else if (IPRFL(IRRTR) .ge.1.and. IPRFL(IRRTR) .le.3) then

       !       TREE IS INFECTED

       IDI = MAXRR
       if (MAXRR .lt.3) IDI = IDITYP(IRTSPC(ISP(IRRTR)))
       PROBI(IRRTR,1,1) = PROB(IRRTR)
       !        PROPI(IRRTR,1) = RRINCS(IDI)

    else if (IPRFL(IRRTR) .eq.5) then

       !       TREE IS UNINFECTED BUT INSIDE THE CENTER
       PROBIU(IRRTR) = PROB(IRRTR)

    else if (IPRFL(IRRTR) .eq.4) then

       !        TREE IS AN INFECTED STUMP

       !        CALCULATE THE ROOT RADIUS OF THE STUMP.

       KSP = ISP(IRRTR)
       call RDROOT(KSP,DBH(IRRTR),ANS,PROOT(IRTSPC(KSP)),&
            &RSLOP(IRTSPC(KSP)),HHT)
       RTD = ANS

       !        FIND THE SIZE CLASS FOR THE STUMP AND PLACE THE STUMP
       !        INTO THE STUMP ARRAY.
       !        THE PROB FOR THIS DEAD TREE RECORD NEEDS TO BE UNADJUSTED
       !        AS EXPLAINED IN THE FVS SUBROUTINE NOTRE. SIMPLY STATED, THIS
       !        RECORD WAS ADJUSTED BASED ON THE GROWTH MEASUREMENT PERIOD AND
       !        MORTALITY OBSERVATION PERIOD SO THAT BACKDATED DENSITY IS
       !        IS ACCURATE FOR FVS CALIBRATION. FOR EXAMPLE, LIVE TREES MEASURED
       !        WITH A GROWTH PERIOD OF 10 YEARS AND DEAD TREES MEASURED WITH A
       !        MORTALITY OBSERVATION PERIOD OF 5 YEARS LEAVES THE NUMBER OF DEAD
       !        TREES UNDER-REPRESENTED FOR THE 10 YEAR PERIOD.

       ISTFLG = 0
       PROBB = (PROB(IRRTR)/GROSPC/(FINT/FINTM))* SAREA
       call RDSSIZ(KSP,DBH(IRRTR),STCUT,ISL,ISPS,IRTSPC)
       call RDSTP (ISL,KSP,PROBB,DBH(IRRTR),RTD)

       !        RESET AGE. ASSUME ALL LARGER STUMPS IN THE TREE LIST ARE
       !        15 YRS OLD (OR HOWEVER OLD USER DECIDES.)

       IDI = MAXRR
       if (MAXRR .lt.3) IDI = IDITYP(IRTSPC(KSP))
       JRAGED(IDI,ISPS(IRTSPC(KSP)),ISL,1) = -DEDAGE(ISL)

    end if
    if (DEBUG) write(JOSTND,777) ICYC,IRRTR,PROBI(IRRTR,1,1),&
         &PROBIU(IRRTR),FPROB(IRRTR)
    777 format(' IN RDPRIN: ICYC,IRRTR,PROBI,PROBIU,FPROB',2(I4),3F8.2)

    50 continue
    return
  end subroutine RDPRIN_RD

end module RDPRIN_RD_MOD
