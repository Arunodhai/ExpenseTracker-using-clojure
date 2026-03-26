create table if not exists public.expenses (
  id bigint primary key,
  title text not null,
  amount numeric(12, 2) not null check (amount > 0),
  category text not null,
  date date not null
);

create index if not exists expenses_date_idx on public.expenses (date desc);
create index if not exists expenses_category_idx on public.expenses (category);
