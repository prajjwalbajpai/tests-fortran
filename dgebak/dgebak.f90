program dgebak_both_example
    implicit none
    character(len=1) :: job, side
    integer :: n, ilo, ihi, m, info
    double precision, allocatable :: scale(:), v(:,:)

    n = 4
    m = 2
    allocate(scale(n), v(n,m))

    job = 'B'
    side = 'L'
    ilo = 2
    ihi = 3

    scale = [4.0d0, 10.0d0, 0.1d0, 1.0d0]


    v(:,1) = [7.0d0, 3.0d0, 0.5d0, 1.0d0]
    v(:,2) = [8.0d0, 4.0d0, 0.6d0, 2.0d0]

    print *, "Before DGEBAK (scaled + permuted right eigenvectors):"
    call print_matrix(v, n, m)

    call dgebak(job, side, n, ilo, ihi, scale, m, v, n, info)

    if (info == 0) then
        print *, "After DGEBAK (restored eigenvectors):"
        call print_matrix(v, n, m)
    else
        print *, "Error in DGEBAK. Info:", info
    end if

    deallocate(scale, v)

contains

    subroutine print_matrix(mat, rows, cols)
        integer, intent(in) :: rows, cols
        double precision, intent(in) :: mat(rows, cols)
        integer :: i
        do i = 1, rows
            print "(3f15.4)", mat(i, :)
        end do
    end subroutine print_matrix

end program dgebak_both_example
