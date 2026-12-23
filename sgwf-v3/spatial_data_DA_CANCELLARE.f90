!-----------------------------------------------------------------------------
!
! Spatial data
! 
! The subroutine load spatal data, meteo or parameter
!  
!-----------------------------------------------------------------------------

subroutine spatial_data(headername,path,input_type)

use iso_fortran_env
use sgwf_mod

implicit none          

character(len=32), intent(IN) :: headername, path
character(len=32), intent :: filename

integer(int64) :: i,j,ic
integer (int64) :: input_type



select case(input_type)
   case(:0)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop     
   case(1)  ! Steady uniform
   ! Un solo valore costante nello spazio e nel tempo
      write(6,'(a)') "Constant data"  
   
   case(2)  ! Steady non-uniform
   ! una matrice con i valori che variano nello spazio, nel tempo è sempre la medesima matrice, 
   ! non serve il ciclo do

       call load_mph(headername)

   case(3)  ! Unsteady uniform 
   ! Un file .dat con i valori che variano nel tempo, nello spazio saranno tutto uguali 

   
   
   case(4)  ! Unsteady non-uniform
   ! Una serie di matrici ad un fissato passo orario che permettono di definire la variazione
   ! nel tempo e nello spazio

      call load_mph(headername)

      do k=1,k_max
         write (filename, "(A14,A1,I0,A4)") trim(path),'_',k,".dat"

         ! CASO STANDARD, POI BISOGNA DEIFNIRE LA CONDIZIONE
         call load_data(filename)
         
         ! CASO GEOGRAFIC COORDINATES, POI BISOGNA DEIFNIRE LA CONDIZIONE
         call load_data_gc(filename)            
      end do 

end select
   


do k=1,k_max   ! nel caso in cui il parametro vari nel tempo

!!!!!!!!!!!!!!!!!!!    
! meglio .dat o .asc? .asc sarebbero più generici e pronti anche ad altri usi...

    if (k_max > 1) then    
       write (filename, "(A14,I0,A4)") trim(path),k,".dat"
    else
       write (filename, "(A14,I0,A4)") trim(path),k,".dat"
    end if

    open(203,file=filename,status='old')
    rewind 203
    allocate(dtm_in(N_metpar,M_metpar))
    do i_metpar=1,N_metpar
        read(203,*,iostat=ic) (dtm_in(i_metpar,j_metpar),j_metpar=1,M_metpar)
        select case(ic)
        case(:-1)
            write(6,*) "error when reading the file ",filename
            stop
        case(0)

        case(1:)
            write(6,*) "insufficient data in the file ",filename
            stop
        end select
    end do

    close(203)

    do cnt_el=1,n_pt
        x_curr=xllcorner+real(tw_pt(cnt_el)%j)*delta_x-(delta_x/2)
        y_curr=yllcorner+real((N-tw_pt(cnt_el)%i))*delta_y+((delta_y/2))
        i_metpar=ceiling((yllcorner_metpar+N_metpar*delta_y_metpar-y_curr)/delta_y_metpar)
        j_metpar=ceiling((x_curr-xllcorner_metpar)/delta_x_metpar)
        tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
    end do

    deallocate(dtm_in)

end do

end subroutine spatial_data

