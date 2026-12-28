REM 3D SOLID BUILDINGS + GROUND GRID - SHOOTING FLIGHT
REM SPACE fires a small cube bullet at the crosshair
REM Buttons or USB keyboard: arrows move/turn, F=fire, S=start
REM Based on PU3D-OVC.BAS (camera path and buildings unchanged)
REM Method: back-face culling + painter's algorithm
REM   Visible faces are sorted far-to-near, filled with black,
REM   then outlined. This hides edges behind other buildings.
REM Set FILLON=0 for back-face culling only (faster, see-through).

SYSTEM 51,15
SYSTEM 50,315000000

REM Single-letter A-Z variables (F,I,B,V,K,J,P,X#,Y#,Z#,D#,T#)
REM are built in and must not be listed in USEVAR.
USEVAR FILLON,NB,NF,FPSCNT,FPSDC,FPSVAL,FPSDT
USEVAR MVX#,MVY#,MVZ#,COLX#,COLY#,COLZ#,COLL,CB,DT,LASTDC,NOWDC,KM
USEVAR eyeX#,eyeY#,eyeZ#,eyeYaw#,eyePitch#
USEVAR CYAW#,SYAW#,CPITCH#,SPITCH#
USEVAR FC,K2,FI,IDX,VIS,LCOL
USEVAR VISB,VIST,VISF,VISBK,VISL,VISR
USEVAR HW#,HD#,TX#,TY#,TZ#,TZ2#,SUM#
USEVAR NP,NQ,CUR,PRV,DC#,DP#
USEVAR YMIN,YMAX,SYL,XMIN,XMAX,XI,FCOL,WINON,PMINX,PMAXX
USEVAR GRIDON,ANACOL,EYEOFS#,GAX,GAZ,GBX,GBZ,GOX#,GOZ#
USEVAR WW,WCOLS,WROWS,WC,WR,WH,WSX,WSY,WV#,LANDED,WASLAND
USEVAR E1X#,E1Y#,E1Z#,E2X#,E2Y#,E2Z#,CRX#,CRY#,CRZ#
USEVAR STX#,STY#,STZ#,PTX#,PTY#,PTZ#
USEVAR NTOT,BI,BN,BACT,BPX#,BPY#,BPZ#,BDX#,BDY#,BDZ#,BCOOL,BHIT,BSUB,BLX#,BLY#,BLZ#
USEVAR BALIVE,PN,PLIFE,PPX#,PPY#,PPZ#,PVX#,PVY#,PVZ#,HX#,HY#,HZ#
USEVAR BYF#,FVEL#,SUP#,SB,OVX#,OVZ#,DXI,DZI
USEVAR TSTART,TSTATE,TTIME#,TCLEAR#
USEVAR AMMO,ROOFB,LANDOK,ABV,LAND0,LAND00,GREENN,ACTN
USEVAR BEST,BRANK,BTMP

USEVAR BX,BY,BZ,BW,BH,BD,BC
USEVAR VX#,VY#,VZ#,FB,FF,FD#
USEVAR FV,SGNX,SGNY,SGNZ
USEVAR PA#,PB#,PC#,PD#
USEVAR PX#,PY#,PZ#,QX#,QY#,QZ#,SX,SY,SHCOL,OX#,OY#,OZ#

DIM BX(37),BY(37),BZ(37),BW(37),BH(37),BD(37),BC(37)
DIM BACT(8),BPX#(8),BPY#(8),BPZ#(8),BDX#(8),BDY#(8),BDZ#(8)
DIM BALIVE(29),LAND0(29),LAND00(29),PLIFE(64),PPX#(64),PPY#(64),PPZ#(64)
DIM PVX#(64),PVY#(64),PVZ#(64)
DIM BEST(5)
DIM BYF#(37),FVEL#(37)
DIM VX#(296),VY#(296),VZ#(296)
DIM FB(144),FF(144),FD#(144)
DIM FV(24),SGNX(8),SGNY(8),SGNZ(8)
DIM PA#(5),PB#(5),PC#(5),PD#(5)
DIM PX#(16),PY#(16),PZ#(16),QX#(16),QY#(16),QZ#(16)
DIM SX(16),SY(16)
DIM SHCOL(6),OX#(4),OY#(4),OZ#(4)

REM --- read building data: cx,cy,cz,width,height,depth,color ---
NB=29
RESTORE BDATA
FOR I=1 TO NB
  BX(I)=READ(): BY(I)=READ(): BZ(I)=READ()
  BW(I)=READ(): BH(I)=READ(): BD(I)=READ(): BC(I)=READ()
NEXT

REM --- face vertex table (6 faces x 4 vertices) ---
RESTORE FDATA
FOR I=1 TO 24
  FV(I)=READ()
NEXT

REM --- vertex sign table ---
RESTORE SDATA
FOR I=1 TO 8
  SGNX(I)=READ()
NEXT
FOR I=1 TO 8
  SGNY(I)=READ()
NEXT
FOR I=1 TO 8
  SGNZ(I)=READ()
NEXT

REM --- clip planes: PA#*x+PB#*y+PC#*z+PD# >= 0 is inside ---
REM near / left / right / top / bottom of the 320x240 screen
RESTORE PDATA
FOR I=1 TO 5
  PA#(I)=FLOAT#(READ()): PB#(I)=FLOAT#(READ())
  PC#(I)=FLOAT#(READ()): PD#(I)=FLOAT#(READ())
NEXT

RESTORE SHDATA
FOR I=1 TO 6
  SHCOL(I)=READ()
NEXT

FILLON=1
REM GRIDON=1 draws a ground grid (20-unit spacing)
GRIDON=1
BCOOL=0: BHIT=0: AMMO=10: ROOFB=0: TSTATE=0: TTIME#=0.0: WASLAND=1
FOR I=1 TO 29: BALIVE(I)=1: BYF#(I)=FLOAT#(BY(I)): FVEL#(I)=0.0: NEXT
REM Original roofs only: 8x8 or wider, nothing stacked above.
REM Destroying the box above never creates a new refill roof.
FOR I=1 TO 28
  LAND0(I)=0
  IF BW(I)>=8 AND BD(I)>=8 THEN
    REM only four refill roofs, spread over the city
    IF BX(I)=0 AND BZ(I)=20 THEN LAND0(I)=1
    IF BX(I)=20 AND BZ(I)=60 THEN LAND0(I)=1
    IF BX(I)=40 AND BZ(I)=0 THEN LAND0(I)=1
    IF BX(I)=60 AND BZ(I)=20 THEN LAND0(I)=1
    FOR J=1 TO 28
      IF J!=I AND BX(J)=BX(I) AND BZ(J)=BZ(I) THEN
        IF BY(J)>=BY(I)+BH(I) THEN LAND0(I)=0
      ENDIF
    NEXT
  ENDIF
  LAND00(I)=LAND0(I)
NEXT
WINON=1
eyeX#=-30.0
eyeY#=2.5
eyeZ#=-30.0
eyeYaw#=-45.0
eyePitch#=0.0

GOSUB LoadScores
USEGRAPHIC 2,2
GPALETTE 0,0,0,0
GPALETTE 8,120,140,170
GPALETTE 9,70,90,120
GPALETTE 10,45,60,85
GPALETTE 11,55,75,100
GPALETTE 12,85,105,135
GPALETTE 13,50,210,90
GPALETTE 14,255,220,120
GPALETTE 15,210,235,255
F=1
FPSCNT=0: FPSVAL=0: FPSDC=DRAWCOUNT(): LASTDC=DRAWCOUNT()

DO
  GCLS

  REM --- frame time (1/60 sec units) so speed is FPS-independent ---
  NOWDC=DRAWCOUNT()
  DT=(NOWDC-LASTDC) AND 65535
  LASTDC=NOWDC
  IF DT=0 THEN DT=1
  IF DT>6 THEN DT=6

  REM --- controls: UP/DOWN move, LEFT/RIGHT turn, FIRE up, START down ---
  K=KEYS()
  REM USB keyboard: arrows=38/40/37/39, F=70 (fire), S=83 (start)
  IF INKEY(38) THEN K=K OR 1
  IF INKEY(40) THEN K=K OR 2
  IF INKEY(37) THEN K=K OR 4
  IF INKEY(39) THEN K=K OR 8
  IF INKEY(83) THEN K=K OR 16
  IF INKEY(70) THEN K=K OR 32
  IF K AND 4 THEN eyeYaw#=eyeYaw#+0.75*FLOAT#(DT)
  IF K AND 8 THEN eyeYaw#=eyeYaw#-0.75*FLOAT#(DT)
  IF eyeYaw#>180.0 THEN eyeYaw#=eyeYaw#-360.0
  IF eyeYaw#<-180.0 THEN eyeYaw#=eyeYaw#+360.0
  SYAW#=SIN#(eyeYaw#*3.14159265/180.0)
  CYAW#=COS#(eyeYaw#*3.14159265/180.0)
  MVX#=0.0: MVY#=0.0: MVZ#=0.0
  REM FIRE+UP looks up, START+DOWN looks down (instead of moving)
  KM=K AND 33
  IF KM=33 THEN
    eyePitch#=eyePitch#+0.75*FLOAT#(DT)
  ELSE
    IF K AND 1 THEN MVX#=MVX#-SYAW#*0.35*FLOAT#(DT): MVZ#=MVZ#+CYAW#*0.35*FLOAT#(DT)
    IF K AND 32 THEN MVY#=MVY#+0.25*FLOAT#(DT)
  ENDIF
  KM=K AND 18
  IF KM=18 THEN
    eyePitch#=eyePitch#-0.75*FLOAT#(DT)
  ELSE
    IF K AND 2 THEN MVX#=MVX#+SYAW#*0.35*FLOAT#(DT): MVZ#=MVZ#-CYAW#*0.35*FLOAT#(DT)
    IF K AND 16 THEN MVY#=MVY#-0.25*FLOAT#(DT)
  ENDIF

  REM --- move axis by axis; a blocked axis is cancelled (wall sliding) ---
  COLX#=eyeX#+MVX#: COLY#=eyeY#: COLZ#=eyeZ#
  GOSUB CheckColl
  IF COLL=0 THEN eyeX#=COLX#
  COLX#=eyeX#: COLY#=eyeY#: COLZ#=eyeZ#+MVZ#
  GOSUB CheckColl
  IF COLL=0 THEN eyeZ#=COLZ#
  COLX#=eyeX#: COLY#=eyeY#+MVY#: COLZ#=eyeZ#
  GOSUB CheckColl
  IF COLL=0 THEN eyeY#=COLY#

  REM --- stay above ground and near the city ---
  IF eyeY#<2.0 THEN eyeY#=2.0
  IF eyeY#>90.0 THEN eyeY#=90.0
  IF eyeX#<-40.0 THEN eyeX#=-40.0
  IF eyeX#>100.0 THEN eyeX#=100.0
  IF eyeZ#<-40.0 THEN eyeZ#=-40.0
  IF eyeZ#>100.0 THEN eyeZ#=100.0

  REM --- pitch limit: -10 (down) to +10 (up) degrees ---
  IF TSTATE!=4 THEN
    IF eyePitch#<-10.0 THEN eyePitch#=-10.0
    IF eyePitch#>10.0 THEN eyePitch#=10.0
  ENDIF

  REM --- on the ground pad at the start point (-30,-30)? ---
  LANDED=0
  IF eyeX#>=-34.0 AND eyeX#<=-26.0 AND eyeZ#>=-34.0 AND eyeZ#<=-26.0 THEN
    IF eyeY#<=3.0 THEN LANDED=1
  ENDIF
  REM --- timer: starts at takeoff, stops when all 28 are destroyed ---
  IF TSTATE=0 AND LANDED=0 THEN TSTATE=1: TSTART=DRAWCOUNT()
  IF TSTATE=1 THEN TTIME#=FLOAT#((DRAWCOUNT()-TSTART) AND 65535)/60.0
  IF TSTATE=1 AND BHIT>=28 THEN TSTATE=2
  IF TSTATE=2 THEN TTIME#=FLOAT#((DRAWCOUNT()-TSTART) AND 65535)/60.0
  IF TSTATE=2 AND LANDED THEN
    TSTATE=4: TCLEAR#=TTIME#: SOUND FANFARE
    REM Clear view: rise up and look over the city and fireworks
    eyeX#=-45.0: eyeY#=55.0: eyeZ#=-45.0
    eyeYaw#=-45.0: eyePitch#=-25.0
    REM Clear view: rise up and look over the city and fireworks
    eyeX#=-45.0: eyeY#=55.0: eyeZ#=-45.0
    eyeYaw#=-45.0: eyePitch#=-25.0
    REM Clear view: rise up and look over the city and fireworks
    eyeX#=-45.0: eyeY#=55.0: eyeZ#=-45.0
    eyeYaw#=-45.0: eyePitch#=-25.0
    REM Clear view: rise up and look over the city and fireworks
    eyeX#=-45.0: eyeY#=55.0: eyeZ#=-45.0
    eyeYaw#=-45.0: eyePitch#=-25.0
    GOSUB RegisterScore
  ENDIF
  REM Game over when remaining boxes exceed all possible rounds:
  REM ammo in hand + bullets in flight + 10 per unused green roof
  IF TSTATE=1 THEN
    GREENN=0
    FOR I=1 TO 28
      IF BALIVE(I) AND LAND0(I) THEN GREENN=GREENN+1
    NEXT
    ACTN=0
    FOR I=1 TO 8
      IF BACT(I) THEN ACTN=ACTN+1
    NEXT
    IF 28-BHIT>AMMO+ACTN+GREENN*10 THEN
      TSTATE=3: SOUND EXPSND
    ENDIF
  ENDIF
  REM --- R key: reset the game ---
  IF INKEY(82) THEN GOSUB ResetGame
  REM a new SOUND stops the previous one; do not let the
  REM landing jingle cut off the clear fanfare
  IF LANDED=1 AND WASLAND=0 AND TSTATE!=4 THEN SOUND LANDSND
  WASLAND=LANDED

  GOSUB CheckRoofLand
  GOSUB UpdateFalling
  GOSUB UpdateBullets
  GOSUB RenderScene
  GOSUB DrawParticles
  GOSUB DrawCross

  CURSOR 8,0
  COLOR 6
  PRINT "*** MACHIKANIA TYPE-PU ***"
  CURSOR 0,1
  COLOR 7
  PRINT "ARROWS:MOVE/TURN F:UP S:DOWN (KB OK)"
  CURSOR 0,2
  PRINT "F+UP:LOOK UP S+DN:LOOK DOWN ESC:END"
  CURSOR 0,3
  PRINT "SPACE:SHOOT R:RESET DESTROY ALL 28! "
  CURSOR 0,23
  COLOR 4
  PRINT "YAW=";INT(eyeYaw#);" PITCH=";INT(eyePitch#);" "
  PRINT eyeX#,eyeY#,eyeZ#
  CURSOR 0,22
  COLOR 7
  PRINT "FPS=";FPSVAL;" HIT=";BHIT;"/28 AMMO=";AMMO;" TIME=";FLOAT#(INT(TTIME#*10.0))/10.0;" "
  IF LANDED THEN
    CURSOR 13,10
    COLOR 6
    PRINT "*** ON PAD ***  "
    CURSOR 11,11
    PRINT "TAKE OFF TO START!  "
  ELSE
    CURSOR 13,10
    PRINT "               "
    CURSOR 11,11
    PRINT "                    "
  ENDIF

  IF TSTATE=3 THEN
    CURSOR 11,12
    COLOR 6
    PRINT "*** GAME OVER ***"
    CURSOR 10,13
    PRINT "OUT OF AMMO   R:RETRY   "
  ENDIF
  IF TSTATE=2 THEN
    CURSOR 8,12
    COLOR 6
    PRINT "ALL DESTROYED! RETURN TO PAD"
  ENDIF
  IF TSTATE=4 THEN
    CURSOR 10,12
    COLOR 6
    PRINT "*** GAME CLEAR! ***"
    CURSOR 10,13
    PRINT "TIME=";FLOAT#(INT(TCLEAR#*10.0))/10.0;" SEC  R:RETRY"
    CURSOR 10,15
    COLOR 7
    PRINT "BEST TIMES"
    FOR I=1 TO 5
      CURSOR 10,15+I
      IF BEST(I)>0 THEN
        PRINT I;". ";FLOAT#(BEST(I))/10.0;" SEC   "
      ELSE
        PRINT I;". ---      "
      ENDIF
    NEXT
  ENDIF
  USEGRAPHIC 3,F
  F=3-F
  WAIT 1
  I=INKEY(27)
  FPSCNT=FPSCNT+1
  FPSDT=(DRAWCOUNT()-FPSDC) AND 65535
  IF FPSDT>=60 THEN FPSVAL=FPSCNT*60/FPSDT: FPSCNT=0: FPSDC=DRAWCOUNT()
LOOP UNTIL I
END

REM ============================================================
REM Transform all vertices, collect visible faces sorted
REM far-to-near (insertion sort), then draw them in that order.
REM ============================================================
LABEL RenderScene
  CYAW#=COS#(eyeYaw#*3.14159265/180.0)
  SYAW#=SIN#(eyeYaw#*3.14159265/180.0)
  CPITCH#=COS#(eyePitch#*3.14159265/180.0)
  SPITCH#=SIN#(eyePitch#*3.14159265/180.0)
  IF GRIDON THEN GOSUB DrawGround
  NF=0
  FOR B=1 TO NTOT
   IF B>29 OR BALIVE(B) THEN
    HW#=FLOAT#(BW(B))/2.0
    HD#=FLOAT#(BD(B))/2.0
    FOR V=1 TO 8
      X#=FLOAT#(BX(B))+FLOAT#(SGNX(V))*HW#-eyeX#
      Y#=BYF#(B)+FLOAT#(SGNY(V)*BH(B))-eyeY#
      Z#=FLOAT#(BZ(B))+FLOAT#(SGNZ(V))*HD#-eyeZ#
      TX#=X#*CYAW#+Z#*SYAW#
      TZ#=-X#*SYAW#+Z#*CYAW#
      TY#=Y#*CPITCH#-TZ#*SPITCH#
      TZ2#=Y#*SPITCH#+TZ#*CPITCH#
      IDX=(B-1)*8+V
      VX#(IDX)=TX#: VY#(IDX)=TY#: VZ#(IDX)=TZ2#
    NEXT
    REM A face of an axis-aligned box is visible exactly when
    REM the eye is on the outer side of its plane.
    VISB=0: IF eyeY#<BYF#(B) THEN VISB=1
    VIST=0: IF eyeY#>BYF#(B)+FLOAT#(BH(B)) THEN VIST=1
    VISF=0: IF eyeZ#<FLOAT#(BZ(B))-HD# THEN VISF=1
    VISBK=0: IF eyeZ#>FLOAT#(BZ(B))+HD# THEN VISBK=1
    VISL=0: IF eyeX#<FLOAT#(BX(B))-HW# THEN VISL=1
    VISR=0: IF eyeX#>FLOAT#(BX(B))+HW# THEN VISR=1
    FOR FC=1 TO 6
      VIS=0
      IF FC=1 THEN VIS=VISB
      IF FC=2 THEN VIS=VIST
      IF FC=3 THEN VIS=VISF
      IF FC=4 THEN VIS=VISBK
      IF FC=5 THEN VIS=VISL
      IF FC=6 THEN VIS=VISR
      IF VIS THEN
        SUM#=0.0
        FOR K=1 TO 4
          IDX=(B-1)*8+FV((FC-1)*4+K)
          SUM#=SUM#+VZ#(IDX)
        NEXT
        D#=SUM#/4.0
        NF=NF+1
        J=NF
        DO
          IF J<=1 THEN BREAK
          IF FD#(J-1)>=D# THEN BREAK
          FB(J)=FB(J-1): FF(J)=FF(J-1): FD#(J)=FD#(J-1)
          J=J-1
        LOOP
        FB(J)=B: FF(J)=FC: FD#(J)=D#
      ENDIF
    NEXT
   ENDIF
  NEXT

  FOR FI=1 TO NF
    B=FB(FI): FC=FF(FI): LCOL=BC(B): FCOL=SHCOL(FC)
    IF B=29 THEN FCOL=15
    IF B>29 THEN FCOL=14: LCOL=14
    IF B<=28 AND FC=2 THEN
      GOSUB CheckLandable
      IF LANDOK THEN FCOL=13
    ENDIF
    NP=4
    FOR K=1 TO 4
      IDX=(B-1)*8+FV((FC-1)*4+K)
      PX#(K)=VX#(IDX): PY#(K)=VY#(IDX): PZ#(K)=VZ#(IDX)
      OX#(K)=VX#(IDX): OY#(K)=VY#(IDX): OZ#(K)=VZ#(IDX)
    NEXT
    GOSUB ClipPoly
    IF NP>=3 THEN GOSUB DrawPoly
  NEXT
RETURN


REM ============================================================
REM Ground grid on y=0, drawn first so buildings paint over it.
REM Lines every 20 units from -60 to 120 in x and z.
REM ============================================================
LABEL DrawGround
  FOR GAX=-60 TO 120 STEP 20
    GAZ=-60: GBX=GAX: GBZ=120
    GOSUB DrawSeg
  NEXT
  FOR GAZ=-60 TO 120 STEP 20
    GAX=-60: GBX=120: GBZ=GAZ
    GOSUB DrawSeg
  NEXT
RETURN

LABEL DrawSeg
  X#=FLOAT#(GAX)-eyeX#: Y#=-eyeY#: Z#=FLOAT#(GAZ)-eyeZ#
  TX#=X#*CYAW#+Z#*SYAW#
  TZ#=-X#*SYAW#+Z#*CYAW#
  TY#=Y#*CPITCH#-TZ#*SPITCH#
  TZ2#=Y#*SPITCH#+TZ#*CPITCH#
  GOX#=TX#: GOZ#=TZ2#
  PX#(1)=TX#: PY#(1)=TY#: PZ#(1)=TZ2#
  X#=FLOAT#(GBX)-eyeX#: Y#=-eyeY#: Z#=FLOAT#(GBZ)-eyeZ#
  TX#=X#*CYAW#+Z#*SYAW#
  TZ#=-X#*SYAW#+Z#*CYAW#
  TY#=Y#*CPITCH#-TZ#*SPITCH#
  TZ2#=Y#*SPITCH#+TZ#*CPITCH#
  OX#(1)=GOX#: OY#(1)=PY#(1): OZ#(1)=GOZ#
  OX#(2)=TX#: OY#(2)=TY#: OZ#(2)=TZ2#
  ANACOL=11: EYEOFS#=0.0: GOSUB DrawSegEye
RETURN

LABEL DrawSegEye
  NP=2
  PX#(1)=OX#(1)-EYEOFS#: PY#(1)=OY#(1): PZ#(1)=OZ#(1)
  PX#(2)=OX#(2)-EYEOFS#: PY#(2)=OY#(2): PZ#(2)=OZ#(2)
  GOSUB ClipPoly
  IF NP>=2 THEN
    FOR K=1 TO NP
      SX(K)=INT(160.0+300.0*PX#(K)/PZ#(K))
      SY(K)=INT(120.0-300.0*PY#(K)/PZ#(K))
      IF SX(K)<0 THEN SX(K)=0
      IF SX(K)>319 THEN SX(K)=319
      IF SY(K)<0 THEN SY(K)=0
      IF SY(K)>239 THEN SY(K)=239
    NEXT
    FOR K=1 TO NP
      K2=K+1
      IF K2>NP THEN K2=1
      LINE SX(K),SY(K),SX(K2),SY(K2),ANACOL
    NEXT
  ENDIF
RETURN





REM Landable roof: original roof only (see LAND0 at startup)
REM Input B, output LANDOK
LABEL CheckLandable
  LANDOK=0
  IF B<=28 AND BALIVE(B) AND LAND0(B) THEN LANDOK=1
RETURN

REM Resting on a landable (green) roof refills 10 rounds, once
REM once only; the roof then returns to its normal colour.
LABEL CheckRoofLand
  ABV=0
  FOR B=1 TO NB-1
    IF BALIVE(B) THEN
      IF eyeX#>=FLOAT#(BX(B))-FLOAT#(BW(B))/2.0 AND eyeX#<=FLOAT#(BX(B))+FLOAT#(BW(B))/2.0 THEN
        IF eyeZ#>=FLOAT#(BZ(B))-FLOAT#(BD(B))/2.0 AND eyeZ#<=FLOAT#(BZ(B))+FLOAT#(BD(B))/2.0 THEN
          IF eyeY#>=BYF#(B)+FLOAT#(BH(B))+1.0 AND eyeY#<=BYF#(B)+FLOAT#(BH(B))+2.2 THEN
            ABV=B
          ENDIF
        ENDIF
      ENDIF
    ENDIF
  NEXT
  IF ABV!=0 AND ABV!=ROOFB THEN
    B=ABV
    GOSUB CheckLandable
    IF LANDOK AND AMMO=0 THEN
      AMMO=10: SOUND LANDSND: LAND0(ABV)=0
    ENDIF
  ENDIF
  ROOFB=ABV
RETURN


REM Best times (tenths of a second), file SHTSCORE.TXT on SD
LABEL LoadScores
  FOR I=1 TO 5: BEST(I)=0: NEXT
  IF LEN(FFIND$("SHTSCORE.TXT"))!=0 THEN
    FOPEN "SHTSCORE.TXT","R"
    FOR I=1 TO 5
      IF FEOF()=0 THEN BEST(I)=VAL(FINPUT$())
    NEXT
    FCLOSE
  ENDIF
RETURN

LABEL RegisterScore
  BTMP=INT(TCLEAR#*10.0)
  BRANK=0
  FOR I=1 TO 5
    IF BRANK=0 THEN
      IF BEST(I)=0 OR BTMP<BEST(I) THEN BRANK=I
    ENDIF
  NEXT
  IF BRANK!=0 THEN
    FOR I=5 TO BRANK+1 STEP -1
      BEST(I)=BEST(I-1)
    NEXT
    BEST(BRANK)=BTMP
    FOPEN "SHTSCORE.TXT","W"
    FOR I=1 TO 5
      FPRINT BEST(I)
    NEXT
    FCLOSE
  ENDIF
RETURN

LABEL ResetGame
  FOR I=1 TO 29
    BALIVE(I)=1: BYF#(I)=FLOAT#(BY(I)): FVEL#(I)=0.0
  NEXT
  FOR I=1 TO 28: LAND0(I)=LAND00(I): NEXT
  FOR I=1 TO 8: BACT(I)=0: NEXT
  FOR I=1 TO 64: PLIFE(I)=0: NEXT
  BHIT=0: AMMO=10: ROOFB=0: TSTATE=0: TTIME#=0.0: WASLAND=1
  eyeX#=-30.0: eyeY#=2.5: eyeZ#=-30.0
  eyeYaw#=-45.0: eyePitch#=0.0
  CURSOR 10,12: PRINT "                  "
  CURSOR 10,13: PRINT "                      "
RETURN

REM ============================================================
REM Falling boxes: a box whose support is destroyed falls
REM under gravity until it rests on the highest remaining box
REM below it (footprints overlapping) or on the ground.
REM ============================================================
LABEL UpdateFalling
  FOR B=1 TO NB-1
    IF BALIVE(B) THEN
      SUP#=0.0
      FOR SB=1 TO NB-1
        IF SB!=B AND BALIVE(SB) THEN
          DXI=BX(B)-BX(SB): IF DXI<0 THEN DXI=-DXI
          DZI=BZ(B)-BZ(SB): IF DZI<0 THEN DZI=-DZI
          OVX#=FLOAT#(BW(B)+BW(SB))/2.0-FLOAT#(DXI)
          OVZ#=FLOAT#(BD(B)+BD(SB))/2.0-FLOAT#(DZI)
          IF OVX#>0.0 AND OVZ#>0.0 THEN
            IF BYF#(SB)+FLOAT#(BH(SB))<=BYF#(B)+0.1 THEN
              IF BYF#(SB)+FLOAT#(BH(SB))>SUP# THEN SUP#=BYF#(SB)+FLOAT#(BH(SB))
            ENDIF
          ENDIF
        ENDIF
      NEXT
      IF BYF#(B)>SUP#+0.01 THEN
        FVEL#(B)=FVEL#(B)+0.03*FLOAT#(DT)
        BYF#(B)=BYF#(B)-FVEL#(B)*FLOAT#(DT)
        IF BYF#(B)<=SUP# THEN
          BYF#(B)=SUP#
          IF FVEL#(B)>0.8 THEN
            HX#=FLOAT#(BX(B)): HY#=SUP#+1.0: HZ#=FLOAT#(BZ(B))
            GOSUB SpawnExp: SOUND EXPSND
          ENDIF
          FVEL#(B)=0.0
        ENDIF
      ELSE
        FVEL#(B)=0.0
      ENDIF
    ENDIF
  NEXT
RETURN

REM ============================================================
REM Bullets: up to 8 small cubes (2x2x2), fired with SPACE
REM along the view direction. They join the same painter
REM pipeline as boxes 30.. so buildings hide them correctly.
REM A hit on a building plays a short explosion sound and
REM counts HIT. Leaving the grid area (-60..120) removes it.
REM ============================================================
LABEL UpdateBullets
  IF BCOOL>0 THEN BCOOL=BCOOL-DT
  IF INKEY(32) AND BCOOL<=0 AND AMMO>0 THEN
    AMMO=AMMO-1
    BCOOL=12
    CPITCH#=COS#(eyePitch#*3.14159265/180.0)
    SPITCH#=SIN#(eyePitch#*3.14159265/180.0)
    FOR BI=1 TO 8
      IF BACT(BI)=0 THEN
        BACT(BI)=1
        BDX#(BI)=-SYAW#*CPITCH#
        BDY#(BI)=SPITCH#
        BDZ#(BI)=CYAW#*CPITCH#
        BPX#(BI)=eyeX#+BDX#(BI)*4.0
        BPY#(BI)=eyeY#+BDY#(BI)*4.0
        BPZ#(BI)=eyeZ#+BDZ#(BI)*4.0
        BI=8
      ENDIF
    NEXT
  ENDIF
  FOR BI=1 TO 8
    IF BACT(BI) THEN
      FOR BSUB=1 TO 4
        IF BACT(BI) THEN
          BPX#(BI)=BPX#(BI)+BDX#(BI)*0.3*FLOAT#(DT)
          BPY#(BI)=BPY#(BI)+BDY#(BI)*0.3*FLOAT#(DT)
          BPZ#(BI)=BPZ#(BI)+BDZ#(BI)*0.3*FLOAT#(DT)
          IF BPX#(BI)<-60.0 OR BPX#(BI)>120.0 THEN BACT(BI)=0
          IF BPZ#(BI)<-60.0 OR BPZ#(BI)>120.0 THEN BACT(BI)=0
          IF BPY#(BI)<0.0 OR BPY#(BI)>120.0 THEN BACT(BI)=0
          IF BACT(BI) THEN
            FOR CB=1 TO NB-1
             IF BALIVE(CB) THEN
              BLX#=FLOAT#(BX(CB))-FLOAT#(BW(CB))/2.0-0.5
              IF BPX#(BI)>=BLX# AND BPX#(BI)<=FLOAT#(BX(CB))+FLOAT#(BW(CB))/2.0+0.5 THEN
                IF BPZ#(BI)>=FLOAT#(BZ(CB))-FLOAT#(BD(CB))/2.0-0.5 AND BPZ#(BI)<=FLOAT#(BZ(CB))+FLOAT#(BD(CB))/2.0+0.5 THEN
                  IF BPY#(BI)>=BYF#(CB)-0.5 AND BPY#(BI)<=BYF#(CB)+FLOAT#(BH(CB))+0.5 THEN
                    BACT(BI)=0: BHIT=BHIT+1: SOUND EXPSND
                    HX#=BPX#(BI): HY#=BPY#(BI): HZ#=BPZ#(BI)
                    BALIVE(CB)=0: GOSUB SpawnExp: CB=NB
                  ENDIF
                ENDIF
              ENDIF
             ENDIF
            NEXT
          ENDIF
        ENDIF
      NEXT
    ENDIF
  NEXT
  NTOT=NB
  FOR BI=1 TO 8
    IF BACT(BI) THEN
      NTOT=NTOT+1
      BX(NTOT)=INT(BPX#(BI)): BY(NTOT)=INT(BPY#(BI))-1: BZ(NTOT)=INT(BPZ#(BI))
      BYF#(NTOT)=FLOAT#(BY(NTOT))
      BW(NTOT)=2: BH(NTOT)=2: BD(NTOT)=2: BC(NTOT)=14
    ENDIF
  NEXT
RETURN


REM Explosion particles: 24 sparks with gravity, ~0.7 sec
LABEL SpawnExp
  FOR PN=1 TO 64
    PLIFE(PN)=45+(RND() AND 31)
    PPX#(PN)=HX#: PPY#(PN)=HY#: PPZ#(PN)=HZ#
    PVX#(PN)=(FLOAT#(RND() AND 255)-128.0)/36.0
    PVY#(PN)=FLOAT#(RND() AND 255)/36.0
    PVZ#(PN)=(FLOAT#(RND() AND 255)-128.0)/36.0
  NEXT
RETURN

LABEL DrawParticles
  IF TSTATE=4 THEN
    ABV=0
    FOR PN=1 TO 64
      IF PLIFE(PN)>0 THEN ABV=1
    NEXT
    IF ABV=0 THEN
      HX#=FLOAT#(RND() AND 127)-20.0
      HY#=35.0+FLOAT#(RND() AND 31)
      HZ#=FLOAT#(RND() AND 127)-20.0
      GOSUB SpawnExp
    ENDIF
  ENDIF
  FOR PN=1 TO 64
    IF PLIFE(PN)>0 THEN
      PLIFE(PN)=PLIFE(PN)-DT
      PPX#(PN)=PPX#(PN)+PVX#(PN)*FLOAT#(DT)
      PPY#(PN)=PPY#(PN)+PVY#(PN)*FLOAT#(DT)
      PPZ#(PN)=PPZ#(PN)+PVZ#(PN)*FLOAT#(DT)
      PVY#(PN)=PVY#(PN)-0.08*FLOAT#(DT)
      X#=PPX#(PN)-eyeX#: Y#=PPY#(PN)-eyeY#: Z#=PPZ#(PN)-eyeZ#
      TX#=X#*CYAW#+Z#*SYAW#
      TZ#=-X#*SYAW#+Z#*CYAW#
      TY#=Y#*CPITCH#-TZ#*SPITCH#
      TZ2#=Y#*SPITCH#+TZ#*CPITCH#
      IF TZ2#>1.0 THEN
        XI=INT(160.0+300.0*TX#/TZ2#)
        SYL=INT(120.0-300.0*TY#/TZ2#)
        IF XI>=0 AND XI<=316 AND SYL>=0 AND SYL<=236 THEN
          FCOL=14
          IF (PN AND 3)=1 THEN FCOL=15
          IF (PN AND 3)=2 THEN FCOL=11
          IF (PN AND 3)=3 THEN FCOL=12
          IF PLIFE(PN)<10 THEN FCOL=8
          BOXFILL XI,SYL,XI+3,SYL+3,FCOL
        ENDIF
      ENDIF
    ENDIF
  NEXT
RETURN

REM Crosshair at screen centre, gap in the middle
LABEL DrawCross
  LINE 146,120,155,120,14
  LINE 165,120,174,120,14
  LINE 160,106,160,115,14
  LINE 160,125,160,134,14
RETURN

LABEL EXPSND
DATA 200704,204800,274432,409600,1
LABEL FANFARE
DATA 0x10600,0x105C0,0x10580,0x10540,0x10500,0x104C0,0x10480,0x10440,0x10400,0x103C0,0x10380,0x10340,0x10300,0x102C0,0x10280,0x10240,0x10200,0x10240,0x10280,0x102C0,0x10300,0x10340,0x10380,0x103C0,0x10400,0x10440,0x10480,0x104C0,0x10500,0x10540,0x10580,0x105C0,3

REM ============================================================
REM Sutherland-Hodgman clipping of polygon PX#/PY#/PZ# (NP pts)
REM against the near plane and the four screen-edge planes,
REM in camera space. Result back in PX#/PY#/PZ#, NP updated.
REM ============================================================
LABEL ClipPoly
  FOR P=1 TO 5
    IF NP>0 THEN
      NQ=0
      FOR K=1 TO NP
        CUR=K
        PRV=K-1
        IF PRV=0 THEN PRV=NP
        DC#=PA#(P)*PX#(CUR)+PB#(P)*PY#(CUR)+PC#(P)*PZ#(CUR)+PD#(P)
        DP#=PA#(P)*PX#(PRV)+PB#(P)*PY#(PRV)+PC#(P)*PZ#(PRV)+PD#(P)
        IF DC#>=0.0 THEN
          IF DP#<0.0 THEN
            T#=DP#/(DP#-DC#)
            GOSUB AddCross
          ENDIF
          NQ=NQ+1
          QX#(NQ)=PX#(CUR): QY#(NQ)=PY#(CUR): QZ#(NQ)=PZ#(CUR)
        ELSE
          IF DP#>=0.0 THEN
            T#=DP#/(DP#-DC#)
            GOSUB AddCross
          ENDIF
        ENDIF
      NEXT
      NP=NQ
      FOR K=1 TO NP
        PX#(K)=QX#(K): PY#(K)=QY#(K): PZ#(K)=QZ#(K)
      NEXT
    ENDIF
  NEXT
RETURN

LABEL AddCross
  NQ=NQ+1
  QX#(NQ)=PX#(PRV)+T#*(PX#(CUR)-PX#(PRV))
  QY#(NQ)=PY#(PRV)+T#*(PY#(CUR)-PY#(PRV))
  QZ#(NQ)=PZ#(PRV)+T#*(PZ#(CUR)-PZ#(PRV))
RETURN

REM ============================================================
REM Project polygon, fill it black scanline by scanline,
REM then draw its outline in LCOL.
REM ============================================================
LABEL DrawPoly
  FOR K=1 TO NP
    SX(K)=INT(160.0+300.0*PX#(K)/PZ#(K))
    SY(K)=INT(120.0-300.0*PY#(K)/PZ#(K))
    IF SX(K)<0 THEN SX(K)=0
    IF SX(K)>319 THEN SX(K)=319
    IF SY(K)<0 THEN SY(K)=0
    IF SY(K)>239 THEN SY(K)=239
  NEXT
  YMIN=SY(1): YMAX=SY(1): PMINX=SX(1): PMAXX=SX(1)
  FOR K=2 TO NP
    IF SY(K)<YMIN THEN YMIN=SY(K)
    IF SY(K)>YMAX THEN YMAX=SY(K)
    IF SX(K)<PMINX THEN PMINX=SX(K)
    IF SX(K)>PMAXX THEN PMAXX=SX(K)
  NEXT
  IF FILLON THEN
    FOR SYL=YMIN TO YMAX
      XMIN=999: XMAX=-999
      FOR K=1 TO NP
        K2=K+1
        IF K2>NP THEN K2=1
        IF SY(K)<=SYL AND SY(K2)>SYL OR SY(K2)<=SYL AND SY(K)>SYL THEN
          XI=SX(K)+(SYL-SY(K))*(SX(K2)-SX(K))/(SY(K2)-SY(K))
          IF XI<XMIN THEN XMIN=XI
          IF XI>XMAX THEN XMAX=XI
        ENDIF
      NEXT
      IF XMAX>=XMIN THEN LINE XMIN,SYL,XMAX,SYL,FCOL
    NEXT
  ENDIF
  FOR K=1 TO NP
    K2=K+1
    IF K2>NP THEN K2=1
    LINE SX(K),SY(K),SX(K2),SY(K2),LCOL
  NEXT
  IF WINON AND B<=29 THEN
    IF FC>=3 THEN
      IF PMAXX-PMINX>=14 AND YMAX-YMIN>=18 THEN GOSUB DrawWindows
    ENDIF
  ENDIF
RETURN

REM ============================================================
REM Lit windows on a side face. OX#/OY#/OZ# hold the original
REM (unclipped) quad in camera space; points are interpolated
REM bilinearly and drawn in painter order with the face, so
REM nearer buildings correctly cover them. Small/distant faces
REM are skipped by the caller to save time. WINON=0 disables.
REM ============================================================
LABEL DrawWindows
  IF FC<=4 THEN WW=BW(B) ELSE WW=BD(B)
  WCOLS=WW*2/3
  IF WCOLS>8 THEN WCOLS=8
  WROWS=BH(B)/2
  IF WROWS>14 THEN WROWS=14
  IF WCOLS>=1 AND WROWS>=1 THEN
    E1X#=OX#(2)-OX#(1): E1Y#=OY#(2)-OY#(1): E1Z#=OZ#(2)-OZ#(1)
    E2X#=OX#(4)-OX#(1): E2Y#=OY#(4)-OY#(1): E2Z#=OZ#(4)-OZ#(1)
    CRX#=OX#(3)-OX#(2)-OX#(4)+OX#(1)
    CRY#=OY#(3)-OY#(2)-OY#(4)+OY#(1)
    CRZ#=OZ#(3)-OZ#(2)-OZ#(4)+OZ#(1)
    FOR WR=1 TO WROWS
      WV#=(FLOAT#(WR)-0.5)/FLOAT#(WROWS)
      STX#=(E1X#+WV#*CRX#)/FLOAT#(WCOLS)
      STY#=(E1Y#+WV#*CRY#)/FLOAT#(WCOLS)
      STZ#=(E1Z#+WV#*CRZ#)/FLOAT#(WCOLS)
      PTX#=OX#(1)+WV#*E2X#+STX#*0.5
      PTY#=OY#(1)+WV#*E2Y#+STY#*0.5
      PTZ#=OZ#(1)+WV#*E2Z#+STZ#*0.5
      FOR WC=1 TO WCOLS
        WH=(B*37+FC*17+WC*13+WR*29)%5
        IF WH<3 THEN
          IF PTZ#>1.0 THEN
            WSX=INT(160.0+300.0*PTX#/PTZ#)
            WSY=INT(120.0-300.0*PTY#/PTZ#)
            IF WSX>=0 AND WSX<=319 AND WSY>=0 AND WSY<=239 THEN
              IF WSX<=317 AND WSY<=238 THEN BOXFILL WSX,WSY,WSX+2,WSY+1,14 ELSE PSET WSX,WSY,14
            ENDIF
          ENDIF
        ENDIF
        PTX#=PTX#+STX#: PTY#=PTY#+STY#: PTZ#=PTZ#+STZ#
      NEXT
    NEXT
  ENDIF
RETURN

REM ============================================================
REM Collision test: COLL=1 if point COLX#/COLY#/COLZ# is inside
REM any building box expanded by a 1.5 margin.
REM ============================================================
LABEL CheckColl
  COLL=0
  FOR CB=1 TO NB
   IF BALIVE(CB) THEN
    IF COLX#>FLOAT#(BX(CB))-FLOAT#(BW(CB))/2.0-1.5 AND COLX#<FLOAT#(BX(CB))+FLOAT#(BW(CB))/2.0+1.5 THEN
      IF COLY#>BYF#(CB)-1.5 AND COLY#<BYF#(CB)+FLOAT#(BH(CB))+1.5 THEN
        IF COLZ#>FLOAT#(BZ(CB))-FLOAT#(BD(CB))/2.0-1.5 AND COLZ#<FLOAT#(BZ(CB))+FLOAT#(BD(CB))/2.0+1.5 THEN COLL=1
      ENDIF
    ENDIF
   ENDIF
  NEXT
RETURN

REM ============================================================
LABEL BDATA
DATA 0,0,0,10,25,10,7
DATA 0,0,20,10,30,10,2
DATA 0,0,40,10,15,10,2
DATA 0,0,60,10,40,10,2
DATA 0,40,60,5,2,5,7
DATA 20,0,0,10,20,10,2
DATA 20,0,20,5,15,5,2
DATA 20,0,40,10,10,10,6
DATA 20,10,40,8,10,8,2
DATA 20,20,40,6,10,6,3
DATA 20,30,40,4,10,4,4
DATA 20,40,40,2,10,2,6
DATA 20,50,40,1,5,1,7
DATA 20,0,60,10,15,10,2
DATA 40,0,0,10,15,10,2
DATA 40,0,20,10,25,10,2
DATA 40,0,40,10,10,10,5
DATA 40,10,40,8,10,8,4
DATA 40,20,40,6,10,6,3
DATA 40,30,40,4,10,4,2
DATA 40,40,40,2,10,2,6
DATA 40,50,40,1,5,1,7
DATA 40,0,60,10,10,10,2
DATA 60,0,0,10,10,10,2
DATA 60,0,20,10,35,10,2
DATA 60,0,40,10,15,10,2
DATA 60,15,40,5,30,5,4
DATA 60,0,60,10,20,10,6
REM heliport pad on the roof of the (40,20) building
DATA -30,0,-30,8,1,8,7

REM faces: bottom, top, front(-z), back(+z), left(-x), right(+x)
LABEL FDATA
DATA 1,2,3,4, 5,6,7,8, 1,2,6,5, 3,4,8,7, 1,4,8,5, 2,3,7,6

REM vertex signs: x, y(0=base,1=top), z
LABEL SDATA
DATA -1,1,1,-1,-1,1,1,-1
DATA 0,0,0,0,1,1,1,1
DATA -1,-1,1,1,-1,-1,1,1

REM clip planes (a,b,c,d): near,left,right,top,bottom
LABEL PDATA
DATA 0,0,1,-1
DATA 15,0,8,0
DATA -100,0,53,0
DATA 0,-5,2,0
DATA 0,300,119,0

REM face shade colors: bottom,top,front,back,left,right
LABEL SHDATA
DATA 13,8,9,10,11,12

REM landing jingle: (length<<16)+freq, last value is repeat count
LABEL LANDSND
DATA 395264,787799,1
