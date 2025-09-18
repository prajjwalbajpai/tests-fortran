program dppequ_example
    implicit none
    integer :: n, info
    double precision, allocatable :: ap(:), s(:)
    double precision :: scond, amax

    n = 3
    scond = 0
    amax = 0

    allocate(ap(n * (n + 1) / 2))
    allocate(s(n))

    ap = (/ 1,0,-1,0,0,1 /)

    call dppequ('L', n, ap, s, scond, amax, info)

    if (info == 0) then
        print *, "DPPEQU executed successfully."
        print *, "Scaling factors (S): ", s
        print *, "Scond: ", scond
        print *, "Amax: ", amax
    else if (info > 0) then
        print *, "The matrix is not positive definite. Info: ", info
        print *, "Scaling factors (S): ", s
        print *, "Scond: ", scond
        print *, "Amax: ", amax
    else
        print *, "An error occurred. Info: ", info
    end if

    ! Deallocate arrays
    deallocate(ap, s)
end program dppequ_example