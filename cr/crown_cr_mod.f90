!============================================!
!   Compute crown ratios and crown changes   !
!============================================!
! CR $Id$
! CR implementation of CROWN, CRCONS (MOD12 + SP10), renamed CROWN_CR,
! CRCONS_CR. The CR BINDIMPL routine binds them to the dispatcher in
! dispatch/crown_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module CROWN_CR_MOD
  implicit none
  private
  public :: CROWN_CR, CRCONS_CR

contains

  subroutine CROWN_CR
    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXTP1, CFG_MAXTRE
    use BADIST_MOD, only: BADIST
    use BRATIO_MOD, only: BRATIO
    use GEMCR_MOD, only: GEMCR
    use DBCHK_MOD, only: DBCHK
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use GGCOM_MOD, only: BAU
    use ARRAYS_MOD, only: DBH, DG, HT, HTG, ICR, IND1, ISP, ITRUNC, NORMHT, PCT
    use PLOT_MOD, only: IMODTY, BA, FINT, RELDEN, TPROB
    use CONTRL_MOD, only: LSTART, ICYC, IREC2, ITRN, JOSTND, ISCT, ISPGRP
    implicit none

    !  THIS SUBROUTINE IS USED TO DUB MISSING CROWN RATIOS AND
    !  COMPUTE CROWN RATIO CHANGES.
    !  THIS ROUTINE IS CALLED FROM **CRATET** TO DUB
    !  MISSING VALUES, AND BY **TREGRO** TO COMPUTE CHANGE DURING
    !  REGULAR CYCLING.  ENTRY **CRCONS** IS CALLED BY **RCON** TO
    !  LOAD MODEL CONSTANTS THAT ARE SITE DEPENDENT AND NEED ONLY
    !  BE RESOLVED ONCE.  PROCESSING OF
    !  CROWN CHANGE FOR SMALL TREES IS CONTROLLED BY **REGENT**.

    ! Common blocks
    include 'PRGPRM.f90'








    ! Variables
    real    :: CRNMLT(MAXSP),DLOW(MAXSP),DHI(MAXSP),CRNEW(MAXTRE),PRM(5)
    integer :: ICFLG(MAXSP),MYACTS(1)
    integer :: NTODO,I,NP,IACTK,IDATE,IDT,ISPCC,IGRP,IULIM,IG,IGSP,ISPC
    integer :: I1,I2,I3,ICLS,ICRI,JJ
    real    :: D,H,PCTI,TBAU,HF,DF,CR,CHG,PDIFPY,CRLN,CRMAX,HN,HD,CL
    data MYACTS/81/
    logical :: DEBUG

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'CROWN',5,ICYC)
    if (DEBUG) write(JOSTND,3)ICYC
    3 format(' ENTERING SUBROUTINE CROWN CYCLE =',I5)

    ! INITIALIZE CROWN VARIABLES TO BEGINNING OF CYCLE VALUES.

    call BADIST(DEBUG)
    if (LSTART) then
       do JJ = 1,CFG_MAXTRE
          CRNEW(JJ) = 0.0
          10 continue
       end do
    end if

    !  DUB CROWNS ON DEAD TREES IF NO LIVE TREES IN INVENTORY

    if ((ITRN.le.0).and.(IREC2.lt.CFG_MAXTP1))go to 74

    ! IF THERE ARE NO TREE RECORDS, THEN RETURN

    if (ITRN.eq.0) then
       return
    else if (TPROB.le.0.0) then
       do I = 1,ITRN
          ICR(I) = ABS(ICR(I))
       end do
       return
    end if

    !  PROCESS CRNMULT KEYWORD.

    call OPFIND(1,MYACTS,NTODO)
    if (NTODO .eq.0)go to 25
    do I = 1,NTODO
       call OPGET(I,5,IDATE,IACTK,NP,PRM)
       IDT = IDATE
       call OPDONE(I,IDT)
       ISPCC = INT(PRM(1))

       !  ISPCC<0 CHANGE FOR ALL SPECIES IN THE SPECIES GROUP
       !  ISPCC=0 CHANGE FOR ALL SPEICES
       !  ISPCC>0 CHANGE THE INDICATED SPECIES

       if (ISPCC .lt.0) then
          IGRP = -ISPCC
          IULIM = ISPGRP(IGRP,1)+1
          do IG = 2,IULIM
             IGSP = ISPGRP(IGRP,IG)
             if (PRM(2) .ge.0.0)CRNMLT(IGSP) = PRM(2)
             if (PRM(3) .gt.0.0)DLOW(IGSP) = PRM(3)
             if (PRM(4) .gt.0.0)DHI(IGSP) = PRM(4)
             if (PRM(5) .gt.0.0)ICFLG(IGSP) = 1
             21 continue
          end do
       else if (ISPCC .eq.0) then
          do ISPCC = 1,CFG_MAXSP
             if (PRM(2) .ge.0.0)CRNMLT(ISPCC) = PRM(2)
             if (PRM(3) .gt.0.0)DLOW(ISPCC) = PRM(3)
             if (PRM(4) .gt.0.0)DHI(ISPCC) = PRM(4)
             if (PRM(5) .gt.0.0)ICFLG(ISPCC) = 1
             22 continue
          end do
       else
          if (PRM(2) .ge.0.0)CRNMLT(ISPCC) = PRM(2)
          if (PRM(3) .gt.0.0)DLOW(ISPCC) = PRM(3)
          if (PRM(4) .gt.0.0)DHI(ISPCC) = PRM(4)
          if (PRM(5) .gt.0.0)ICFLG(ISPCC) = 1
       end if
       24 continue
    end do
    25 continue
    if (DEBUG)write(JOSTND,9024)ICYC,CRNMLT(1:CFG_MAXSP)
    9024 format(/' IN CROWN 9024 ICYC,CRNMLT= ',&
         &I5/((1X,11F6.2)/))

    !  ENTER THE LOOP FOR SPECIES DEPENDENT VARIABLES

    do ISPC = 1,CFG_MAXSP
       I1 = ISCT(ISPC,1)
       if (I1.eq.0) go to 70
       I2 = ISCT(ISPC,2)
       do I3 = I1,I2
          I = IND1(I3)

          !  IF THIS IS THE INITIAL ENTRY TO 'CROWN' AND THE TREE IN QUESTION
          !  HAS A CROWN RATIO ASCRIBED TO IT, THE WHOLE PROCESS IS BYPASSED.

          if (LSTART .and. ICR(I).gt.0)goto 60

          !  IF ICR(I) IS NEGATIVE, CROWN RATIO CHANGE WAS COMPUTED IN A
          !  PEST DYNAMICS EXTENSION.  SWITCH THE SIGN ON ICR(I) AND BYPASS
          !  CHANGE CALCULATIONS.

          if (LSTART) goto 40
          if (ICR(I).ge.0) go to 40
          ICR(I) = -ICR(I)
          if (DEBUG) write (JOSTND,35) I,ICR(I)
          35 format (' ICR(',I4,') WAS CALCULATED ELSEWHERE AND IS ',I4)
          goto 60
          40 continue
          D = DBH(I)
          H = HT(I)
          PCTI = PCT(I)
          ICLS = INT(D+1.0)
          if (ICLS .gt.41) ICLS = 41
          TBAU = BAU(ICLS)
          HF = H + HTG(I)
          DF = D + DG(I)/BRATIO(ISP(I),DBH(I),HF)
          if (DF .lt. D) DF = D

          !   CALL GEMCR TO CALCULATE CROWN RATIO.

          call GEMCR(IMODTY,ISPC,CR,TBAU,BA,HF,DF,H,RELDEN,PCTI)
          CRNEW(I) = CR*100.

          !  COMPUTE THE CHANGE IN CROWN RATIO
          !  CALC THE DIFFERENCE BETWEEN THE MODEL AND THE OLD(OBS)
          !  LIMIT CHANGE TO 1% PER YEAR

          if (LSTART .or. ICR(I).eq.0) go to 9052
          CHG = CRNEW(I) - ICR(I)
          PDIFPY = CHG/real(ICR(I))/FINT
          if (PDIFPY.gt.0.01)CHG = real(ICR(I))*(0.01)*FINT
          if (PDIFPY.lt.-0.01)CHG = real(ICR(I))*(-0.01)*FINT
          if (DEBUG)write(JOSTND,9020)I,CRNEW(I),ICR(I),PDIFPY,CHG
          9020 format(/' IN CROWN 9020 I,CRNEW,ICR,PDIFPY,CHG =',&
               &I5,F10.3,I5,3F10.3)
          if (DBH(I) .ge. DLOW(ISPC) .and. DBH(I) .le. DHI(ISPC)) then
             CRNEW(I) = real(ICR(I)) + CHG * CRNMLT(ISPC)
          else
             CRNEW(I) = real(ICR(I)) + CHG
          end if
          9052 ICRI = INT(CRNEW(I)+0.5)
          if (LSTART .or. ICR(I).eq.0) then
             if (DBH(I).ge.DLOW(ISPC) .and. DBH(I).le.DHI(ISPC))&
                  &ICRI = INT(real(ICRI) * CRNMLT(ISPC))
          end if

          ! CALC CROWN LENGTH NOW

          if (LSTART .or. ICR(I).eq.0)go to 55
          CRLN = HT(I)*real(ICR(I))/100.

          ! CALC CROWN LENGTH MAX POSSIBLE IF ALL HTG GOES TO NEW CROWN

          CRMAX = (CRLN+HTG(I))/(HT(I)+HTG(I))*100.0
          if (DEBUG)write(JOSTND,9004)CRMAX,CRLN,ICRI,I,CRNEW(I),CHG
          9004 format(' CRMAX=',F10.2,' CRLN=',F10.2,&
               &' ICRI=',I10,' I=',I5,' CRNEW=',F10.2,' CHG=',F10.3)

          ! IF NEW CROWN EXCEEDS MAX POSSIBLE LIMIT IT TO MAX POSSIBLE

          if (ICRI.gt.CRMAX) ICRI = INT(CRMAX+0.5)
          if (ICRI.lt.10.and. CRNMLT(ISPC).eq.1.0)ICRI = INT(CRMAX+0.5)

          !  REDUCE CROWNS OF TREES  FLAGGED AS TOP-KILLED ON INVENTORY

          55 if (.not.LSTART .or. ITRUNC(I).eq.0) go to 59
          HN = real(NORMHT(I))/100.0
          HD = HN-real(ITRUNC(I))/100.0
          CL = (real(ICRI)/100.)*HN-HD
          ICRI = INT((CL*100./HN)+.5)
          if (DEBUG)write(JOSTND,9030)I,ITRUNC(I),NORMHT(I),HN,HD,ICRI,CL
          9030 format(' IN CROWN 9030 I,ITRUNC,NORMHT,HN,HD,ICRI,CL = ',&
               &3I5,2F10.3,I5,F10.3)

          !  BALANCING ACT BETWEEN TWO CROWN MODELS OCCURS HERE
          !  END OF CROWN RATIO CALCULATION LOOP.  BOUND CR ESTIMATE AND FILL
          !  THE ICR VECTOR.

          59 continue
          if (ICRI.gt.95) ICRI = 95
          if (ICRI .lt.10.and. CRNMLT(ISPC).eq.1) ICRI = 10
          if (ICRI.lt.1)ICRI = 1
          ICR(I) = ICRI
          60 continue
       end do
       if (LSTART .and. ICFLG(ISPC).eq.1) then
          CRNMLT(ISPC) = 1.0
          ICFLG(ISPC) = 0
       end if
       70 continue
    end do
    74 continue

    !  DUB MISSING CROWNS ON CYCLE 0 DEAD TREES.

    if (IREC2.gt. CFG_MAXTRE) go to 80
    do I = IREC2,CFG_MAXTRE
       if (ICR(I) .gt.0) go to 79
       ISPC = ISP(I)
       D = DBH(I)
       H = HT(I)
       PCTI = PCT(I)
       ICLS = INT(D+1.0)
       if (ICLS .gt.41)ICLS = 41
       TBAU = BAU(ICLS)
       call GEMCR(IMODTY,ISPC,CR,TBAU,BA,H,D,H,RELDEN,PCTI)
       ICRI = INT(CR*100.)
       if (ITRUNC(I).eq.0) go to 78
       HN = real(NORMHT(I))/100.0
       HD = HN-real(ITRUNC(I))/100.0
       CL = (real(ICRI)/100.)*HN-HD
       ICRI = INT((CL*100./HN)+.5)
       78 continue
       if (ICRI.gt.95) ICRI = 95
       if (ICRI .lt.10) ICRI = 10
       ICR(I) = ICRI
       79 continue
    end do

    80 continue
    if (DEBUG)write(JOSTND,9010)ITRN,(ICR(JJ),JJ = 1,ITRN)
    9010 format(' LEAVING CROWN 9010 ITRN,ICR= ',I10,/,&
         &43(1H ,32I4,/))
    if (DEBUG)write(JOSTND,90)ICYC
    90 format(' LEAVING SUBROUTINE CROWN CYCLE =',I5)
    return
    entry CRCONS_CR

    !  ENTRY POINT FOR LOADING CROWN RATIO MODEL COEFFICIENTS

    data CRNMLT/MAXSP*1.0/
    data ICFLG/MAXSP*0/
    data DLOW/MAXSP*0.0/
    data DHI/MAXSP*99.0/
    return
  end subroutine CROWN_CR

end module CROWN_CR_MOD
