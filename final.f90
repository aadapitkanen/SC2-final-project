

! Printing out the grid
module printing
contains
	subroutine printgrid(N, grid)
	implicit none
	integer :: i, N
	integer, intent(in) :: grid(:,:)

	do i = 1, N
		print *, grid(i,:)
	enddo
	print *
	end subroutine printgrid
end module printing
	
	
	

module walking
	use mtmod
contains
	subroutine walk(walkers, M, pc, ph, grid, N)
	implicit none
	integer :: i, k, status, M, x, y, grid(:,:), walkers(:,:), N 
	real :: r, pc, ph
	
		
	do i = 1, M
		! Getting the saved values for x, y and health status
		x = walkers(i,2)
		y = walkers(i,3)
		status = walkers(i,4)
		! Chance of becoming immune 
		if (status == 2) then
			r = grnd()
			if (r <= ph) then
				status = 3
			endif
		endif
		! Emptying the grid for where the walker was
		grid(x,y) = 0
		! Making sure no one else is there
			do k = 1, M
				if (walkers(k,2) == x .AND. k /=  i) then
					if (walkers(k,3) == y .AND. k /= i) then
					! Now there is someone else there. If either one is sick, a chance to infect the other 
						if ((walkers(k,4) == 2 .AND. walkers(i,4) /= 3) .OR. (walkers(i,4) == 2 .AND. walkers(k,4) /= 3)) then
							r = grnd()
							if (r <= pc) then
								status = 2
								walkers(k,4) = 2
								grid(x,y) = 2
							endif	
						else
							! If neither is sick, the other person remains on the grid with their status
							grid(x,y) = walkers(k,4)
						endif
					endif
				endif
			enddo
		r = grnd()

		! Moving the walker
		if (r<0.2) then
			x = x+1
		else if (0.2<= r .AND. 0.4>r) then
			x = x-1
		else if (0.4 <= r .AND. 0.6>r) then
			y = y+1
		else if (0.6 <= r .AND. 0.8>r) then
			y = y-1
		else
			x = x
			y = y
		endif

		! Making sure the walker stays on the grid
		if (x > N) then
			x = x-N
		else if (x < 1) then
			x = x+N
		endif
		if (y>N) then
			y = y-N
		else if (y<1) then
			y= y+N
		endif

		! Updating the walkers position on the walkers and the grid
		walkers(i,2) = x
		walkers(i,3) = y
		walkers(i,4) = status
		grid(x,y) = status
	enddo
	end subroutine walk
end module walking





program final
	use mtmod
	use printing
	use walking
	implicit none
	
	integer :: N, i, M, x, y, z, status, a, j, t, k, s, v, h
	integer, allocatable :: grid(:,:), walkers(:,:)
	real :: r, r2, pc, ph
	
! Creating the grid

	print *, "Give length of grid N: "
	read *, N

	allocate(grid(N,N))

! Creating the walkers
	
	print *, "Amount of walkers: "
	read *, M

	allocate(walkers(M,4))

!Amount of sick and immune people
	print *, "Amount of sick people: "
	read *, s
	print *, "Amount of vaccinated people: "
	read *, v

! Probabilities
	print *, "Probability to get sick: "
	read *, pc
	print *, "Probability to become immune: "
	read *, ph


! Creating starting positions x and y as well as health status for walkers 
! And adding the walkers into the grid

	do i = 1, M
		r = grnd()
		x = nint(r*N)
		if (x == 0) then
			x = N
		endif
		r2 = grnd()
		y = nint(r2*N)
		if (y == 0) then
			y = N
		endif
		
		if (i<=s) then
			status = 2
		else if (i>s .AND. i<= (s+v)) then
			status = 3
		else
			status = 1
		endif		
		walkers(i,2)=x
		walkers(i,3)=y
		walkers(i,4)=status
		grid(x,y) = status
	enddo

! Print grid
!!!
	call printgrid(N, grid)
	
! Walking the walkers t times
	print *, "Amount of time steps t: "
	read *, t
	do j = 1, t
		call walk(walkers, M, pc, ph, grid, N)		

! Printing out the grid
!!!
		print *, "Amount of walkers:", M
!!!
		print *, "#Step", j
!!!
		call printgrid(N, grid)

		! Optionally one can remove the following !-marks on the section below and get the amount of
		! sick and immune people per iteration round printed out
		! This also requires the adding of !-mark to the four rows after !!! -marking above


!		s = 0
!		v = 0
!		do i = 1,M
!			if (walkers(i,4) == 2) then
!				s = s+1
!			else if (walkers(i,4) == 3) then
!				v = v+1
!			endif
!		enddo
!		print *, j, s, v


	enddo


end program final
