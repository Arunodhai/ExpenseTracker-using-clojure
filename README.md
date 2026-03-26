# ExpenseTracker-using-clojure

A server-rendered expense tracker built with Clojure, Ring, Compojure, and Hiccup.

It supports:

- email/password authentication
- create, edit, and delete expense entries
- category and month filtering
- category summary analytics
- Chart.js visualizations
- Supabase-backed persistence
- local EDN fallback for development

## Stack

- Clojure
- Ring
- Compojure
- Hiccup
- Supabase
- Chart.js

## Project Structure

```text
.
├── data/
│   ├── expenses.edn
│   └── users.edn
├── resources/
│   └── public/
│       └── styles.css
├── src/
│   └── expense_tracker/
│       └── core.clj
├── supabase/
│   ├── migrations/
│   ├── config.toml
│   ├── schema.sql
│   └── seed.sql
├── deps.edn
└── README.md
```

## Requirements

- Clojure CLI
- Optional: Supabase project for hosted auth and storage

## Run Locally

```bash
clj -M:run
```

The app runs at:

```text
http://localhost:3000
```

## Supabase Setup

Set these environment variables if you want to use Supabase:

```bash
export SUPABASE_URL="https://<project-ref>.supabase.co"
export SUPABASE_SERVICE_ROLE_KEY="<service-role-key>"
```

Optional:

```bash
export SUPABASE_EXPENSES_TABLE="expenses"
```

If Supabase is not configured, the app falls back to:

- `data/expenses.edn`
- `data/users.edn`

## Database Notes

Use the schema in:

```text
supabase/schema.sql
```

If your Supabase project already had an older `expenses` table, also apply:

```text
supabase/migrations/20260326102000_add_expense_user_scope.sql
```

## Features

### Authentication

- sign up
- sign in
- sign out
- session-backed access control

### Expenses

- add expenses
- edit expenses
- delete expenses
- user-scoped data access

### Dashboard

- filtered expense table
- monthly budget tracking
- category summary
- spending trend chart
- category distribution chart

## Example Expense Shape

```clojure
{:id 1
 :user-id "9a2db706-40c1-4b11-9a5f-cfe91d331b65"
 :title "Groceries"
 :amount 1250.50
 :category "Food"
 :date "2026-03-26"}
```

## Notes

- the app uses server-side rendering with Hiccup
- local development accounts are stored in `data/users.edn`
- expense validation rejects empty fields, invalid dates, and non-positive amounts
- the default monthly budget is `10000`
