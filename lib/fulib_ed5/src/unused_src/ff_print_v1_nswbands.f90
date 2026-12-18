!=========================================================================================
subroutine print_in_ff

USE FF_INPUT
USE FF_EXTRAS ,only : sh_rh
implicit none
integer i,k,j,mxxx,kk
integer icp,icc
real rh(maxlev)
integer iac(mccx)

character*12 lab12
!!!-----
!call check_inputs_fu

if ( fi%ierror .ne. 0 ) then
 print*,'message from check_inputs_fu INPUT ERROR : fi%ierror =',fi%ierror
! stop ' from print_in_fu'
endif


print*,('=',k=1,120)
print*,'Fu-Liou Model inputs in structure fi%  Begin'
print*,'# of SW Bands          :',sw_misc%nswbands
print*,'# of LW Bands          :',lw_misc%nlwbands
print*,'# of Model LAYERS      :',fi%nv
print*,'Solver Config Modes    :',fi%lscm(1:nscm)
print*,'SW Solver              :',fi%sw_solver
print*,'Solar Constant (wm-2)  :',fi%ss
print*,'Cosine Solar Zenith    :',fi%u0
print*,'Skin Temperture (k)    :',fi%pts


print*,'Option Selection_________________________________________________________________'



print*,'Aerosols__________________________________________________________________________'
print*,'#Aerosol Taus		:',fi%n_atau
print*,'#Aerosol Constituents	:',fi%nac

print'(a25,12f8.3)','Aer.Wavelength(s)(micron):',fi%a_wli(1:fi%n_atau)
do i=1, fi%nac
print*,'-Aerosol Type 		:',fi%itps(i)
print'(a25,12f8.5)','Aer. Optical Depth(s)    :',fi%a_taus(1:fi%n_atau,i)
enddo


print*,'Level.Pres(hPa).Temp(K).H20(g/g).RH(%)..O3(g/g).CO2(ppmv).Ch4(ppmv)..AOT%PROFILES'
do i=1,fi%nv+1
!call ql_rh( rh(i),fi%pt(i),fi%pp(i),fi%ph(i))
rh(i)= sh_rh(fi%pt(i),fi%pp(i),fi%ph(i) )

!print*,'lev=',i,fi%pt(i),fi%pp(i),fi%ph(i)
!print*,'out rh',rh(i)
!pause

print'(i6,2f9.2,es9.2,f6.1,es9.2,2x,2f7.2,3x,7f6.2)',&
 i,fi%pp(i),fi%pt(i),fi%ph(i),rh(i),fi%po(i),fi%pco2(i),fi%pch4(i),fi%aprofs(i,1:fi%nac)

enddo

print'(a25,20f8.5)','Sfc Emissivity         :',fi%ee
do icp = 1,2
if ( icp==1) then
 print*,'Spectral Surface Albedo WITH AEROSOLS::'
 lab12(1:5)='w/AOT'
elseif ( icp==2) then
 print*,'Spectral Surface Albedo WITHOUT Aerosol::'
 lab12(1:5)='NOAOT'
endif
 lab12(6:12)=' CLEAR'
do icc = 0,mccx
if (icc >0)lab12(6:12)=' Cloud'

if ( icc == 0 )&
print'(a25,a12,I2,3x,100f6.3)','Spect Surface Albedo:',lab12,icc,fi%sfcalb(1:sw_misc%nswbands,icp,icc)

if (icc > 0 ) then
if( fi%fc(icc)%cldfrac >0 ) &
print'(a25,a12,I2,3x,100f6.3)','Spect Surface Albedo:',lab12,icc,fi%sfcalb(1:sw_misc%nswbands,icp,icc)
endif

enddo
enddo

!---------------------------------------------------------------
kk=0
do k=1,mccx
if ( fi%fc(k)%cldfrac > 0 ) then
kk=kk+1
iac(kk) = k
endif

enddo
!Standard Cloud Input

print'(a10,I5,30I8)','  CLOUDS::',kk,iac(1:kk)
print'(a15,30f8.3)','Fractions :',(fi%fc(iac(k))%cldfrac,k=1,kk)
!print'(a15,30l8)',  'DPI   mode:',(fi%fc(iac(k))%dpi%ldpi,k=1,kk)
print'(a15,30i8)'  ,'#Overlaps :',(fi%fc(iac(k))%novl,k=1,kk)
mxxx = maxval(fi%fc(1:mccx)%novl)
OVERLAP : do j=1,mxxx
print'(25a1)',('-',k=1,25)
print'(a15,30f8.3)','Opt Depth :',(fi%fc(iac(k))%tau_vis(j),k=1,kk)
!print'(a15,30f8.3)','IWPI      :',(fi%fc(iac(k))%iwpi(j),k=1,kk)
!print'(a15,30I8)  ','Phase     :',(fi%fc(iac(k))%iphase	(j),k=1,kk)
!print'(a15,30f8.1)','Part.Size :',(fi%fc(iac(k))%part_size(j),k=1,kk)

print'(a15,30f8.2)  ','RPhase    :',(fi%fc(iac(k))%rphase(j),k=1,kk)
print'(a15,30f8.2)  ','Re        :',(fi%fc(iac(k))%re(j),k=1,kk)
print'(a15,30f8.2)  ','De        :',(fi%fc(iac(k))%de(j),k=1,kk)

print'(a15,30(I4,i4))  ','Top:Bot Lay#:',(fi%fc(iac(k))%icld_top(j),fi%fc(iac(k))%icld_bot(j),k=1,kk)
print'(a15,30(I4,I4))','Top:Bot Pres:',( nint( fi%pp(fi%fc(iac(k))%icld_top(j) )), &
nint( fi%pp(fi%fc(iac(k))%icld_bot(j)+1)) ,k=1,kk)


!print'(a15,30I7)  ','Bot Layer :',(fi%fc(iac(k))%icld_bot (j),k=1,kk)

!print'(a15,30f8.1)','Nu .......:',(fi%fc(iac(k))%sc(j)%shapef  ,k=1,kk)
!print'(a15,30f8.1)','Mn_lin_tau:',(fi%fc(iac(k))%sc(j)%mn_lin_tau,k=1,kk)
enddo OVERLAP



print'(80a1)',('=',k=1,80)



print*,'Fu-Liou Model inputs in structure fi%  End'
print*,('=',k=1,120)

end subroutine print_in_ff

!============================================================================
subroutine print_out_ff
USE FF_INPUT
USE FF_OUTPUT
USE FF_EXTRAS, only : sh_rh
implicit none
!real pi,enx1,enx0,uu0,uu1,pp0,dd0,dd1
real aa0,aa1
real rh(maxlev)
integer iprtsw,iprtlw,isfc,i,ib,ibseq,is,k
integer icc,icp
character*20 scm_lab(nscm)
data scm_lab /'CLEAR SKY','TOTAL SKY','Pristine Sky','TOTAL_NO_Aerosol'/

isfc=fi%nv+1 !!! Local def of sfc level

SOLVER1: do is = 1,nscm ! SOLVER

if ( fi%lscm(is)  ) then 
print'(a38,i2,a9,a20)','Fu-Liou Model outputs in structure fo(',is,')% Begin ',scm_lab(is)

if( ftoa(is)%exist ) then

print*,'TOAONLY TOASWDN TOASWUP  TOAALB     OLR   '

print'(a7,i1,2f8.2,f8.3,7f8.2)','TOAONLY',is, &
ftoa(is)%swdn, ftoa(is)%swup, ftoa(is)%swalb,ftoa(is)%olr

 print*,'SFCONLY SFCSWDN SFCSWUP  SFCALB  DIRECT DIFFUSE     PAR    LWUP    LWDN'
print'(a7,i1,2f8.2,f8.3,7f8.2)','SFCONLY',is, &
fsfc(is)%swdn, fsfc(is)%swup, fsfc(is)%swalb, &
fsfc(is)%swdir ,fsfc(is)%swdif ,fsfc(is)%swpar, &
fsfc(is)%lwup, fsfc(is)%lwdn
endif 

if( fo(is)%exist ) then
print*,'FPR________Pres____Temp____RH%____SWDN____SWUP__DIRECT_DIFFUSE_SWHEATR____LWDN___LWUP__LWHEATR_WNDN___WNUP.....'

FPR:do i=1,fi%nv+1
rh(i)= sh_rh(fi%pt(i),fi%pp(i),fi%ph(i) )
print '(a3,i1,i3,f8.2,f8.1,f8.1, 5f8.2,1x,5f7.2)',&
'FPR',is,i,&
fi%pp(i),fi%pt(i),rh(i),&
fo(is)%fds(i) ,fo(is)%fus(i) ,fo(is)%fdsdr(i) ,fo(is)%fdsdf(i),&
fo(is)%dts(i),&
fo(is)%fdir(i),fo(is)%fuir(i),&
fo(is)%dtir(i)
!fo(is)%fdwn(i),fo(is)%fuwn(i)

enddo FPR

endif


iprtsw =1
iprtlw =1
!-----------------------------------------------------------------------
if(iprtsw==1 .and. fos(is)%exist ) then !SW Spectral
print*,' '
print*,'SSW  Band  SWDNSFC  SWTOAUP    SFCDIR   SFCDIF  TOADIR'
do ibseq=1,nswbands
aa0=-1E36 ; aa1=-1E36
if (fos(is)%rswfd(isfc  ,ibseq) >1E-4)&
  aa0= fos(is)%rswfu(isfc,ibseq)/fos(is)%rswfd(isfc,ibseq) 
if (fos(is)%rswfd(isfc-1,ibseq) >1E-4) &
  aa1= fos(is)%rswfu(isfc-1,ibseq)/ fos(is)%rswfd(isfc-1,ibseq)
print'(a3,i1,I5,4f9.3,2f9.3)','SSW',is,ibseq,&
fos(is)%rswfd(isfc,ibseq), &
fos(is)%rswfu(1,ibseq),&
fos(is)%rswdir(isfc,ibseq),&
fos(is)%rswdif(isfc,ibseq),&
fos(is)%rswdir(1,ibseq)   
enddo



print'(a3,i1,a3,i2.2,4f9.2,2f9.3)','SSW',is,'1-',nswbands, &
sum( fos(is)%rswfd(isfc,1:nswbands)),&
sum( fos(is)%rswfu(1,1:nswbands)),&
sum(fos(is)%rswdir(isfc,1:nswbands)),&
sum(fos(is)%rswdif(isfc,1:nswbands)),&
sum(fos(is)%rswdir(1,1:nswbands))
endif !iprtsw

!------------------------
if(iprtlw==1 .and. fos(is)%exist ) then       !LW Spectral

print*, ' '
print*, ' '
print*,'SLW  Band  LWsfcDN  LWsfcUP  LWtoaUP  '
do ib=1,nlwbands
print'(a3,i1,I5,4f9.3,8f8.3)','SLW',is,ib,fos(is)%rlwfd(isfc,ib),fos(is)%rlwfu(isfc,ib),fos(is)%rlwfu(1,ib)
enddo


print'(a3,i1,a3,i2,4f9.2,2f7.3)','SLW',is,'1-',nlwbands,&
sum( fos(is)%rlwfd(isfc,1:nlwbands)),&
sum( fos(is)%rlwfu(isfc,1:nlwbands)),&
sum( fos(is)%rlwfu(   1,1:nlwbands))


!---------------------------------------------------------------
print*,' '
print*,'LWSPEC__band..01...02....03....04....05....06....07....08....09....10....11....12....13....14'
print'(a9,i1,20f6.2)','LWSPECTOA',is,fos(is)%rlwfu( 1,1:nlwbands)
print'(a9,i1,20f6.2)','LWSPECSDN',is,fos(is)%rlwfd(isfc,1:nlwbands)
print'(a9,i1,20f6.2)','LWSPECSUP',is,fos(is)%rlwfu(isfc,1:nlwbands)

!----------
endif !iprtlw

print*,'Fu-Liou Model outputs in structure fo(',is,')% END ',scm_lab(is)
print*,('-|',k=1,60)
endif

enddo SOLVER1


!Begin-------------------------CLOUD CONDITION COMPONETS Fu solver only

CLEARORPRIS :do icp =1,2  ! 1= w/Aerosol 2=NO Aerosol
CLOUD_COND: do icc = 0,mccx
if ( focc(icc,icp)%exist ) then
if ( icc == 0  .or. fi%fc(icc)%cldfrac >0  ) then

print*,'FCCXX________Pres____Temp____RH%____SWDN____SWUP__DIRECT_DIFFUSE_SWHEATR____LWDN___LWUP__LWHEATR_'

FCC:do i=1,fi%nv+1
 rh(i)= sh_rh(fi%pt(i),fi%pp(i),fi%ph(i) )
 print '(a3,2i2.2,i3,f8.2,f8.1,f8.1, 5f8.2,1x,5f7.2)','FCC',icc,icp,i,&
 fi%pp(i),fi%pt(i),rh(i),&
 focc(icc,icp)%fds(i) ,focc(icc,icp)%fus(i) ,focc(icc,icp)%fdsdr(i) ,focc(icc,icp)%fdsdf(i),&
 focc(icc,icp)%dts(i),&
 focc(icc,icp)%fdir(i),focc(icc,icp)%fuir(i),&
 focc(icc,icp)%dtir(i) ! focc(icc,icp)%fdwn(i),focc(icc,icp)%fuwn(i)
enddo FCC

endif
endif
enddo CLOUD_COND
enddo CLEARORPRIS
!END-------------------------CLOUD CONDITION COMPONETS Fu solver only

if ( fi%ierror .ne.0 )then
print*,'OUTPUT ERROR : fi%ierror = ',fi%ierror
stop ' from  subroutine print_out_fu '
endif
end subroutine print_out_ff
