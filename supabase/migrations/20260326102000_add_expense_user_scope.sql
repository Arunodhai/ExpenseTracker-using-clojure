alter table public.expenses
add column if not exists user_id uuid references auth.users (id) on delete cascade;

create index if not exists expenses_user_id_idx on public.expenses (user_id);
create index if not exists expenses_user_date_idx on public.expenses (user_id, date desc);
