! Guild cache fed by the gateway (thread 0) and read by workers: roles and
! channel overwrites for the Connect/Speak check, voice states for "which
! channel is this user in". Every access goes through cache_lock.
module cache
  use iso_fortran_env, only: int64
  use omp_lib
  use strs
  use json
  implicit none
  private

  integer, parameter, public :: SF = 24          ! snowflake storage length
  integer(int64), parameter, public :: P_ADMIN = 8_int64, P_VIEW = 1024_int64, &
    P_CONNECT = 1048576_int64, P_SPEAK = 2097152_int64, P_ALL = -1_int64

  type :: overwrite_t
    character(SF) :: id = ''
    integer :: otype = 0               ! 0 role, 1 member
    integer(int64) :: allow = 0, deny = 0
  end type

  type :: channel_t
    character(SF) :: id = ''
    integer :: ctype = 0
    type(overwrite_t), allocatable :: ow(:)
  end type

  type :: role_t
    character(SF) :: id = ''
    integer(int64) :: perms = 0
  end type

  type :: vstate_t
    character(SF) :: user_id = '', channel_id = ''
  end type

  type :: guild_t
    logical :: used = .false.
    character(SF) :: id = '', owner_id = ''
    character(:), allocatable :: name
    type(role_t), allocatable :: roles(:)
    type(channel_t), allocatable :: ch(:)
    type(vstate_t), allocatable :: vs(:)
    integer :: nroles = 0, nch = 0, nvs = 0
  end type

  type(guild_t), allocatable, target :: guilds(:)
  integer :: nguilds = 0
  integer(omp_lock_kind) :: cache_lock

  public :: cache_init, cache_guild_create, cache_guild_update, cache_guild_remove, cache_guild_count
  public :: cache_channel_upsert, cache_channel_delete, cache_role_upsert, cache_role_delete
  public :: cache_voice_state, cache_user_channel, cache_guild_name, cache_permissions

contains

  subroutine cache_init()
    call omp_init_lock(cache_lock)
    allocate(guilds(16))
  end subroutine

  integer function find_guild(gid)
    character(*), intent(in) :: gid
    integer :: i
    find_guild = 0
    do i = 1, nguilds
      if (guilds(i)%used .and. guilds(i)%id == gid) then
        find_guild = i
        return
      end if
    end do
  end function

  integer function alloc_guild(gid)
    character(*), intent(in) :: gid
    type(guild_t), allocatable :: tmp(:)
    integer :: i
    alloc_guild = find_guild(gid)
    if (alloc_guild > 0) return
    do i = 1, nguilds
      if (.not. guilds(i)%used) then
        alloc_guild = i
        exit
      end if
    end do
    if (alloc_guild == 0) then
      if (nguilds >= size(guilds)) then
        allocate(tmp(2 * size(guilds)))
        tmp(1:nguilds) = guilds(1:nguilds)
        call move_alloc(tmp, guilds)
      end if
      nguilds = nguilds + 1
      alloc_guild = nguilds
    end if
    guilds(alloc_guild) = guild_t()
    guilds(alloc_guild)%used = .true.
    guilds(alloc_guild)%id = gid
    guilds(alloc_guild)%name = ''
    allocate(guilds(alloc_guild)%roles(8), guilds(alloc_guild)%ch(8), guilds(alloc_guild)%vs(8))
  end function

  integer function cache_guild_count()
    integer :: i
    call omp_set_lock(cache_lock)
    cache_guild_count = 0
    do i = 1, nguilds
      if (guilds(i)%used) cache_guild_count = cache_guild_count + 1
    end do
    call omp_unset_lock(cache_lock)
  end function

  subroutine read_overwrites(d, node, c)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: node
    type(channel_t), intent(inout) :: c
    integer :: o, k
    k = jlen(d, node)
    if (allocated(c%ow)) deallocate(c%ow)
    allocate(c%ow(k))
    o = jfirst(d, node)
    k = 0
    do while (o > 0)
      k = k + 1
      c%ow(k)%id = jstr(d, jget(d, o, 'id'))
      c%ow(k)%otype = int(jint(d, jget(d, o, 'type')))
      c%ow(k)%allow = jint(d, jget(d, o, 'allow'))
      c%ow(k)%deny = jint(d, jget(d, o, 'deny'))
      o = jnext(d, o)
    end do
  end subroutine

  subroutine put_channel(g, d, cnode)
    type(guild_t), intent(inout) :: g
    type(jdoc), intent(in) :: d
    integer, intent(in) :: cnode
    type(channel_t), allocatable :: tmp(:)
    character(SF) :: cid
    integer :: i, k
    cid = jstr(d, jget(d, cnode, 'id'))
    k = 0
    do i = 1, g%nch
      if (g%ch(i)%id == cid) then
        k = i
        exit
      end if
    end do
    if (k == 0) then
      if (g%nch >= size(g%ch)) then
        allocate(tmp(2 * size(g%ch)))
        tmp(1:g%nch) = g%ch(1:g%nch)
        call move_alloc(tmp, g%ch)
      end if
      g%nch = g%nch + 1
      k = g%nch
    end if
    g%ch(k)%id = cid
    g%ch(k)%ctype = int(jint(d, jget(d, cnode, 'type')))
    call read_overwrites(d, jget(d, cnode, 'permission_overwrites'), g%ch(k))
  end subroutine

  subroutine put_role(g, d, rnode)
    type(guild_t), intent(inout) :: g
    type(jdoc), intent(in) :: d
    integer, intent(in) :: rnode
    type(role_t), allocatable :: tmp(:)
    character(SF) :: rid
    integer :: i, k
    rid = jstr(d, jget(d, rnode, 'id'))
    k = 0
    do i = 1, g%nroles
      if (g%roles(i)%id == rid) then
        k = i
        exit
      end if
    end do
    if (k == 0) then
      if (g%nroles >= size(g%roles)) then
        allocate(tmp(2 * size(g%roles)))
        tmp(1:g%nroles) = g%roles(1:g%nroles)
        call move_alloc(tmp, g%roles)
      end if
      g%nroles = g%nroles + 1
      k = g%nroles
    end if
    g%roles(k)%id = rid
    g%roles(k)%perms = jint(d, jget(d, rnode, 'permissions'))
  end subroutine

  subroutine set_vs(g, uid, cid)
    type(guild_t), intent(inout) :: g
    character(*), intent(in) :: uid, cid
    type(vstate_t), allocatable :: tmp(:)
    integer :: i
    do i = 1, g%nvs
      if (g%vs(i)%user_id == uid) then
        if (len_trim(cid) == 0) then
          g%vs(i) = g%vs(g%nvs)
          g%nvs = g%nvs - 1
        else
          g%vs(i)%channel_id = cid
        end if
        return
      end if
    end do
    if (len_trim(cid) == 0) return
    if (g%nvs >= size(g%vs)) then
      allocate(tmp(2 * size(g%vs)))
      tmp(1:g%nvs) = g%vs(1:g%nvs)
      call move_alloc(tmp, g%vs)
    end if
    g%nvs = g%nvs + 1
    g%vs(g%nvs)%user_id = uid
    g%vs(g%nvs)%channel_id = cid
  end subroutine

  ! GUILD_CREATE payload node `gnode` (the "d" object).
  subroutine cache_guild_create(d, gnode)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: gnode
    integer :: gi, c
    character(SF) :: gid
    gid = jstr(d, jget(d, gnode, 'id'))
    call omp_set_lock(cache_lock)
    gi = find_guild(gid)
    if (gi > 0) guilds(gi)%used = .false.
    gi = alloc_guild(gid)
    associate (g => guilds(gi))
      g%name = jstr(d, jget(d, gnode, 'name'))
      g%owner_id = jstr(d, jget(d, gnode, 'owner_id'))
      c = jfirst(d, jget(d, gnode, 'roles'))
      do while (c > 0)
        call put_role(g, d, c)
        c = jnext(d, c)
      end do
      c = jfirst(d, jget(d, gnode, 'channels'))
      do while (c > 0)
        call put_channel(g, d, c)
        c = jnext(d, c)
      end do
      c = jfirst(d, jget(d, gnode, 'voice_states'))
      do while (c > 0)
        call set_vs(g, jstr(d, jget(d, c, 'user_id')), jstr(d, jget(d, c, 'channel_id')))
        c = jnext(d, c)
      end do
    end associate
    call omp_unset_lock(cache_lock)
  end subroutine

  subroutine cache_guild_update(d, gnode)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: gnode
    integer :: gi, c
    call omp_set_lock(cache_lock)
    gi = find_guild(jstr(d, jget(d, gnode, 'id')))
    if (gi > 0) then
      guilds(gi)%name = jstr(d, jget(d, gnode, 'name'), guilds(gi)%name)
      guilds(gi)%owner_id = jstr(d, jget(d, gnode, 'owner_id'), guilds(gi)%owner_id)
      c = jfirst(d, jget(d, gnode, 'roles'))
      do while (c > 0)
        call put_role(guilds(gi), d, c)
        c = jnext(d, c)
      end do
    end if
    call omp_unset_lock(cache_lock)
  end subroutine

  subroutine cache_guild_remove(gid)
    character(*), intent(in) :: gid
    integer :: gi
    call omp_set_lock(cache_lock)
    gi = find_guild(gid)
    if (gi > 0) guilds(gi)%used = .false.
    call omp_unset_lock(cache_lock)
  end subroutine

  subroutine cache_channel_upsert(d, cnode)
    type(jdoc), intent(in) :: d
    integer, intent(in) :: cnode
    integer :: gi
    call omp_set_lock(cache_lock)
    gi = find_guild(jstr(d, jget(d, cnode, 'guild_id')))
    if (gi > 0) call put_channel(guilds(gi), d, cnode)
    call omp_unset_lock(cache_lock)
  end subroutine

  subroutine cache_channel_delete(gid, cid)
    character(*), intent(in) :: gid, cid
    integer :: gi, i
    call omp_set_lock(cache_lock)
    gi = find_guild(gid)
    if (gi > 0) then
      do i = 1, guilds(gi)%nch
        if (guilds(gi)%ch(i)%id == cid) then
          guilds(gi)%ch(i) = guilds(gi)%ch(guilds(gi)%nch)
          guilds(gi)%nch = guilds(gi)%nch - 1
          exit
        end if
      end do
    end if
    call omp_unset_lock(cache_lock)
  end subroutine

  subroutine cache_role_upsert(gid, d, rnode)
    character(*), intent(in) :: gid
    type(jdoc), intent(in) :: d
    integer, intent(in) :: rnode
    integer :: gi
    call omp_set_lock(cache_lock)
    gi = find_guild(gid)
    if (gi > 0) call put_role(guilds(gi), d, rnode)
    call omp_unset_lock(cache_lock)
  end subroutine

  subroutine cache_role_delete(gid, rid)
    character(*), intent(in) :: gid, rid
    integer :: gi, i
    call omp_set_lock(cache_lock)
    gi = find_guild(gid)
    if (gi > 0) then
      do i = 1, guilds(gi)%nroles
        if (guilds(gi)%roles(i)%id == rid) then
          guilds(gi)%roles(i) = guilds(gi)%roles(guilds(gi)%nroles)
          guilds(gi)%nroles = guilds(gi)%nroles - 1
          exit
        end if
      end do
    end if
    call omp_unset_lock(cache_lock)
  end subroutine

  subroutine cache_voice_state(gid, uid, cid)
    character(*), intent(in) :: gid, uid, cid
    integer :: gi
    call omp_set_lock(cache_lock)
    gi = find_guild(gid)
    if (gi > 0) call set_vs(guilds(gi), uid, cid)
    call omp_unset_lock(cache_lock)
  end subroutine

  function cache_user_channel(gid, uid) result(cid)
    character(*), intent(in) :: gid, uid
    character(:), allocatable :: cid
    integer :: gi, i
    cid = ''
    call omp_set_lock(cache_lock)
    gi = find_guild(gid)
    if (gi > 0) then
      do i = 1, guilds(gi)%nvs
        if (guilds(gi)%vs(i)%user_id == uid) then
          cid = trim(guilds(gi)%vs(i)%channel_id)
          exit
        end if
      end do
    end if
    call omp_unset_lock(cache_lock)
  end function

  function cache_guild_name(gid) result(nm)
    character(*), intent(in) :: gid
    character(:), allocatable :: nm
    integer :: gi
    nm = ''
    call omp_set_lock(cache_lock)
    gi = find_guild(gid)
    if (gi > 0) nm = guilds(gi)%name
    call omp_unset_lock(cache_lock)
  end function

  ! Discord's permission algorithm for member `uid` with `member_roles` in
  ! channel `cid`. known=.false. when the guild/channel is not cached.
  subroutine cache_permissions(gid, cid, uid, member_roles, nroles, perms, known)
    character(*), intent(in) :: gid, cid, uid
    character(SF), intent(in) :: member_roles(:)
    integer, intent(in) :: nroles
    integer(int64), intent(out) :: perms
    logical, intent(out) :: known
    integer :: gi, ci, i, j
    integer(int64) :: allow, deny
    perms = 0
    known = .false.
    call omp_set_lock(cache_lock)
    gi = find_guild(gid)
    if (gi == 0) goto 99
    associate (g => guilds(gi))
      ci = 0
      do i = 1, g%nch
        if (g%ch(i)%id == cid) ci = i
      end do
      if (ci == 0) goto 99
      known = .true.
      if (g%owner_id == uid) then
        perms = P_ALL
        goto 99
      end if
      do i = 1, g%nroles
        if (g%roles(i)%id == gid) perms = ior(perms, g%roles(i)%perms)
        do j = 1, nroles
          if (g%roles(i)%id == member_roles(j)) perms = ior(perms, g%roles(i)%perms)
        end do
      end do
      if (iand(perms, P_ADMIN) /= 0) then
        perms = P_ALL
        goto 99
      end if
      associate (c => g%ch(ci))
        do i = 1, size(c%ow)
          if (c%ow(i)%id == gid) perms = ior(iand(perms, not(c%ow(i)%deny)), c%ow(i)%allow)
        end do
        allow = 0
        deny = 0
        do i = 1, size(c%ow)
          if (c%ow(i)%otype /= 0) cycle
          do j = 1, nroles
            if (c%ow(i)%id == member_roles(j)) then
              allow = ior(allow, c%ow(i)%allow)
              deny = ior(deny, c%ow(i)%deny)
            end if
          end do
        end do
        perms = ior(iand(perms, not(deny)), allow)
        do i = 1, size(c%ow)
          if (c%ow(i)%otype == 1 .and. c%ow(i)%id == uid) &
            perms = ior(iand(perms, not(c%ow(i)%deny)), c%ow(i)%allow)
        end do
      end associate
    end associate
99  call omp_unset_lock(cache_lock)
  end subroutine

end module cache
