create table if not exists public.expenses (
  id bigint primary key,
  user_id uuid not null references auth.users (id) on delete cascade,
  title text not null,
  amount numeric(12, 2) not null check (amount > 0),
  category text not null,
  date date not null
);

create index if not exists expenses_user_id_idx on public.expenses (user_id);
create index if not exists expenses_date_idx on public.expenses (date desc);
create index if not exists expenses_category_idx on public.expenses (category);
create index if not exists expenses_user_date_idx on public.expenses (user_id, date desc);
