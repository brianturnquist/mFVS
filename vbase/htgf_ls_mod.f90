!======================================!
!   Compute large tree height growth   !
!======================================!
! CS, LS, NE $Id$
! CS, LS, NE implementation of HTGF, HTCONS (MOD12 + SP10), renamed HTGF_LS,
! HTCONS_LS. Each of these variants' BINDIMPL routine binds them to the
! dispatcher in dispatch/htgf_mod.f90 when the program is loaded; callers use
! the dispatcher. The bodies are unchanged.
module HTGF_LS_MOD
  use VARCFG_MOD, only: CFG_VARIANTCD
  implicit none
  private
  public :: HTGF_LS, HTCONS_LS

contains

  subroutine HTGF_LS
    use VARCFG_MOD, only: CFG_MAXSP
    use BALMOD_MOD, only: BALMOD
    use HTCALC_MOD, only: HTCALC
    use DBCHK_MOD, only: DBCHK
    use MULTS_MOD, only: MULTS
    use COEFFS_MOD, only: HTCON
    use MULTCM_MOD, only: XHMULT
    use HTCAL_MOD, only: LHCOR2, HCOR2
    use ARRAYS_MOD, only: DBH, HT, HTG, IND1, OLDRN, PCT
    use PLOT_MOD, only: AVH, BA, FINT, RMSQD, SITEAR
    use CONTRL_MOD, only: LTRIP, ICYC, ITRN, JOSTND, ISCT, IY, YR, SIZCAP
    implicit none

    !  THIS SUBROUTINE COMPUTES THE PREDICTED PERIODIC HEIGHT
    !  INCREMENT FOR EACH CYCLE AND LOADS IT INTO THE ARRAY HTG.
    !  HEIGHT INCREMENT IS PREDICTED FROM SPECIES, SITE INDEX,
    !  BASAL AREA/ACRE, AND DBH.  THIS ROUTINE IS CALLED FROM
    !  **TREGRO** DURING REGULAR CYCLING.  ENTRY **HTCONS**
    !  IS CALLED FROM **RCON** TO LOAD SITE DEPENDENT CONSTANTS
    !  THAT NEED ONLY BE RESOLVED ONCE.

    !  SHARED BY CS, LS AND NE. THE VARIANTS DIFFER ONLY IN THE HTCALC
    !  EQUATION SET (IVAR: CS 2, LS 1, NE 3), THE BALMOD FORM (CS: BAL AND
    !  BA; LS: BA AND RMSQD; NE: THREE ARGUMENTS) AND THE UNIT OF TWO
    !  DIAGNOSTICS (CS/NE: 16; LS: JOSTND). EXPLICIT INTERFACES CHECK EACH
    !  BALMOD CALL.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG

    integer :: I,ISPC,I1,I2,I3,ITFN
    real    :: SCALE,XHT,TEMHTG,BAL
    integer :: MODE0,IVAR,IVARSP
    real    :: YRS,H,HTG1,HTMAX,AGET,GMOD,RELHTA


    !  HTCALC EQUATION SET

    select case (CFG_VARIANTCD)
    case ('CS')
       IVARSP = 2
    case ('NE')
       IVARSP = 3
    case default
       IVARSP = 1
    end select

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'HTGF',4,ICYC)
    if (DEBUG) write(JOSTND,3)ICYC
    3 format(' ENTERING SUBROUTINE HTGF CYCLE =',I5)
    SCALE = FINT/YR

    !  GET THE HEIGHT GROWTH MULTIPLIERS.

    call MULTS (2,IY(ICYC),XHMULT)

    !  BEGIN SPECIES LOOP.

    do ISPC = 1,CFG_MAXSP
       I1 = ISCT(ISPC,1)
       if (I1.eq.0) go to 40
       I2 = ISCT(ISPC,2)
       XHT = XHMULT(ISPC)

       !  BEGIN TREE LOOP WITHIN SPECIES LOOP

       do I3 = I1,I2
          I = IND1(I3)
          if (CFG_VARIANTCD .eq. 'CS') BAL = (1.0-(PCT(I)/100.))*BA

          !   CALL HTCALC TO CALCULATE AGE BASED ON CURRENT TREE HEIGHT

          MODE0 = 0
          IVAR = IVARSP
          YRS = 10.
          H = HT(I)
          AGET = 0.
          call HTCALC (MODE0,IVAR,ISPC,SITEAR(ISPC),YRS,H,AGET,HTMAX,&
               &HTG1,JOSTND,DEBUG)

          !   CALL HTCALC TO CALCULATE HTG BASED ON AGE GIVEN CURRENT TREE HEIGHT

          MODE0 = 9
          IVAR = IVARSP
          YRS = 10.
          H = HT(I)
          HTG1 = 0.
          call HTCALC (MODE0,IVAR,ISPC,SITEAR(ISPC),YRS,H,AGET,HTMAX,&
               &HTG1,JOSTND,DEBUG)
          HTG(I) = HTG1
          if (DEBUG)write(JOSTND,*) ' I,SI,H,AGET,HTMAX,HTG1= ',&
               &I,SITEAR(ISPC),H,AGET,HTMAX,HTG1

          !  GET BAL MODIFIER BORROWED FROM THE DIAMETER GROWTH EQUATIONS AND
          !  ADJUST THE HEIGHT GROWTH ESTIMATE.
          !  POTENTIALLY ONLY AFFECT HEIGHT GROWTH HALF AS MUCH AS DIA GROWTH
          !  TEMPER THE ADJUSTMENT BY RELATIVE HEIGHT
          !  ADD A RANDOM INCREMENT COMMENSURATE WITH DG RANDOM INCREMENT.

          if (CFG_VARIANTCD .eq. 'CS') then
             call BALMOD(ISPC,DBH(I),BAL,BA,GMOD,DEBUG)
          else if (CFG_VARIANTCD .eq. 'LS') then
             call BALMOD(ISPC,DBH(I),BA,RMSQD,GMOD,DEBUG)
          else
             call NEBALM(ISPC,DBH(I),GMOD)
          end if
          if (CFG_VARIANTCD .eq. 'LS') then
             if (DEBUG)write(JOSTND,*)' AFTER BALMOD GMOD,HT,AVH= ',&
                  &GMOD,HT(I),AVH
          else
             if (DEBUG)write(16,*)' AFTER BALMOD GMOD,HT,AVH= ',GMOD,HT(I),AVH
          end if
          !      GMOD = (GMOD+1.0)/2.0
          RELHTA = 0.
          if (AVH .gt.0.)RELHTA = MIN((HT(I)/AVH),1.0)
          GMOD = (1.0-((1.0-GMOD)*(1.0-RELHTA)))*0.8
          HTG(I) = HTG(I)*(1.0+OLDRN(I))*GMOD

          if (CFG_VARIANTCD .eq. 'LS') then
             if (DEBUG)write(JOSTND,*)' I,HTG,RELHTA,GMOD,OLDRN= ',&
                  &I,HTG(I),RELHTA,GMOD,OLDRN(I)
          else
             if (DEBUG)write(16,*)' I,HTG,RELHTA,GMOD,OLDRN= ',&
                  &I,HTG(I),RELHTA,GMOD,OLDRN(I)
          end if

          if (HTG(I) .lt.0.1)HTG(I) = 0.1
          HTG(I) = SCALE*XHT*HTG(I)*EXP(HTCON(ISPC))
          if (DEBUG) write(JOSTND,*) 'I= ',I,'  SCALE= ',SCALE,'  XHT= ',&
               &XHT, '  HTG(I)= ',HTG(I),' HTCON= ',HTCON(ISPC)
          TEMHTG = HTG(I)

          ! CHECK FOR SIZE CAP COMPLIANCE.

          if ((HT(I)+HTG(I)).gt.SIZCAP(ISPC,4)) then
             HTG(I) = SIZCAP(ISPC,4)-HT(I)
             if (HTG(I) .lt.0.1) HTG(I) = 0.1
          end if

          if (.not.LTRIP) go to 30
          ITFN = ITRN+2*I-1
          HTG(ITFN) = TEMHTG

          ! CHECK FOR SIZE CAP COMPLIANCE.

          if ((HT(ITFN)+HTG(ITFN)).gt.SIZCAP(ISPC,4)) then
             HTG(ITFN) = SIZCAP(ISPC,4)-HT(ITFN)
             if (HTG(ITFN) .lt.0.1) HTG(ITFN) = 0.1
          end if

          HTG(ITFN+1) = TEMHTG

          ! CHECK FOR SIZE CAP COMPLIANCE.

          if ((HT(ITFN+1)+HTG(ITFN+1)).gt.SIZCAP(ISPC,4)) then
             HTG(ITFN+1) = SIZCAP(ISPC,4)-HT(ITFN+1)
             if (HTG(ITFN+1) .lt.0.1) HTG(ITFN+1) = 0.1
          end if

          if (DEBUG) write(JOSTND,9001) HTG(ITFN),HTG(ITFN+1)
          9001 format( ' UPPER HTG =',F8.4,'LOWER HTG =',F8.4)

          !  END OF TREE LOOP

          30 continue
       end do

       !  END OF SPECIES LOOP

       40 continue
    end do
    return

    entry HTCONS_LS

    !  ENTRY POINT FOR LOADING HEIGHT INCREMENT MODEL COEFFICIENTS THAT
    !  ARE SITE DEPENDENT AND REQUIRE ONE-TIME RESOLUTION.  HGHC
    !  CONTAINS HABITAT TYPE INTERCEPTS, HGLDD CONTAINS HABITAT DEPENDENT
    !  COEFFICIENTS FOR THE DIAMETER INCREMENT TERM,HGH2 CONTAINS
    !  HABITAT DEPENDENT COEFFICIENTS FOR THE HEIGHT-SQUARED TERM, AND
    !  HGHC CONTAINS SPECIES DEPENDENT INTERCEPTS.  HABITAT TYPE IS
    !  INDEXED BY ITYPE (SEE /PLOT/ COMMON AREA).

    !  LOAD OVERALL INTERCEPT FOR EACH SPECIES

    do ISPC = 1,CFG_MAXSP
       HTCON(ISPC) = 0.0
       if (LHCOR2.and. HCOR2(ISPC).gt.0.0) HTCON(ISPC) = &
            &HTCON(ISPC)+ALOG(HCOR2(ISPC))
       60 continue
    end do
    return

  contains

    subroutine NEBALM(ISPC,D,GMOD)
      implicit none

      ! NE'S THREE-ARGUMENT BALMOD IS DISTINCT FROM CS/LS'S SIX-ARGUMENT
      ! FORM. BALMOD_MOD'S GENERIC INTERFACE CHECKS THIS CALL AGAINST IT.
      integer :: ISPC
      real :: D,GMOD

      call BALMOD(ISPC,D,GMOD)
    end subroutine NEBALM

  end subroutine HTGF_LS

end module HTGF_LS_MOD
