"""
Personal Finance Tracker - Python Implementation
CSC 453: Advanced Programming Language - Term Project
Paradigm: Object-Oriented + Imperative
"""

import json
import os
from datetime import datetime

DATA_FILE = "transactions.json"
CATEGORIES = ["Food", "Transportation", "Shopping", "Health", "Education", "Entertainment", "Other"]


# ─────────────────────────────────────────────
#  Data Persistence
# ─────────────────────────────────────────────

def load_data():
    """Load transactions and income from JSON file."""
    if os.path.exists(DATA_FILE):
        with open(DATA_FILE, "r") as f:
            return json.load(f)
    return {"monthly_income": 0.0, "transactions": []}


def save_data(data):
    """Save transactions and income to JSON file."""
    with open(DATA_FILE, "w") as f:
        json.dump(data, f, indent=2)


# ─────────────────────────────────────────────
#  Transaction Functions
# ─────────────────────────────────────────────

def add_transaction(data):
    """Add a new expense transaction."""
    print("\n--- Add New Transaction ---")
    while True:
        try:
            amount = float(input("Enter amount (SAR): "))
            if amount <= 0:
                print("Amount must be positive.")
                continue
            break
        except ValueError:
            print("Invalid amount. Please enter a number.")

    while True:
        date_str = input("Enter date (YYYY-MM-DD) or press Enter for today: ").strip()
        if date_str == "":
            date_str = datetime.today().strftime("%Y-%m-%d")
        try:
            datetime.strptime(date_str, "%Y-%m-%d")
            break
        except ValueError:
            print("Invalid date format. Use YYYY-MM-DD.")

    print("Categories:")
    for i, cat in enumerate(CATEGORIES, 1):
        print(f"  {i}. {cat}")
    while True:
        try:
            choice = int(input("Select category number: "))
            if 1 <= choice <= len(CATEGORIES):
                category = CATEGORIES[choice - 1]
                break
            print(f"Enter a number between 1 and {len(CATEGORIES)}.")
        except ValueError:
            print("Invalid input.")

    description = input("Enter description (optional): ").strip()

    transaction = {
        "id": len(data["transactions"]) + 1,
        "amount": amount,
        "date": date_str,
        "category": category,
        "description": description
    }
    data["transactions"].append(transaction)
    save_data(data)
    print(f"\n✓ Transaction added: {category} - SAR {amount:.2f} on {date_str}")


def view_transactions(data):
    """Display all recorded transactions."""
    print("\n--- All Transactions ---")
    if not data["transactions"]:
        print("No transactions recorded yet.")
        return
    print(f"{'ID':<5} {'Date':<12} {'Category':<15} {'Amount (SAR)':<14} {'Description'}")
    print("-" * 65)
    for t in data["transactions"]:
        print(f"{t['id']:<5} {t['date']:<12} {t['category']:<15} {t['amount']:<14.2f} {t['description']}")


def edit_transaction(data):
    """Edit an existing transaction by ID."""
    view_transactions(data)
    if not data["transactions"]:
        return
    try:
        tid = int(input("\nEnter transaction ID to edit: "))
    except ValueError:
        print("Invalid ID.")
        return

    trans = next((t for t in data["transactions"] if t["id"] == tid), None)
    if not trans:
        print("Transaction not found.")
        return

    print(f"Editing: {trans['category']} - SAR {trans['amount']:.2f} on {trans['date']}")
    print("Press Enter to keep current value.\n")

    new_amount = input(f"New amount [{trans['amount']}]: ").strip()
    if new_amount:
        try:
            trans["amount"] = float(new_amount)
        except ValueError:
            print("Invalid amount; keeping original.")

    new_date = input(f"New date [{trans['date']}]: ").strip()
    if new_date:
        try:
            datetime.strptime(new_date, "%Y-%m-%d")
            trans["date"] = new_date
        except ValueError:
            print("Invalid date; keeping original.")

    print("Categories:")
    for i, cat in enumerate(CATEGORIES, 1):
        print(f"  {i}. {cat}")
    new_cat = input(f"New category number [{trans['category']}]: ").strip()
    if new_cat:
        try:
            idx = int(new_cat)
            if 1 <= idx <= len(CATEGORIES):
                trans["category"] = CATEGORIES[idx - 1]
        except ValueError:
            print("Invalid; keeping original.")

    new_desc = input(f"New description [{trans['description']}]: ").strip()
    if new_desc:
        trans["description"] = new_desc

    save_data(data)
    print("✓ Transaction updated successfully.")


def delete_transaction(data):
    """Delete a transaction by ID."""
    view_transactions(data)
    if not data["transactions"]:
        return
    try:
        tid = int(input("\nEnter transaction ID to delete: "))
    except ValueError:
        print("Invalid ID.")
        return

    original_len = len(data["transactions"])
    data["transactions"] = [t for t in data["transactions"] if t["id"] != tid]

    if len(data["transactions"]) < original_len:
        save_data(data)
        print("✓ Transaction deleted.")
    else:
        print("Transaction not found.")


# ─────────────────────────────────────────────
#  Summary / Reports
# ─────────────────────────────────────────────

def daily_summary(data):
    """Show spending summary for a specific day."""
    date_str = input("Enter date for daily summary (YYYY-MM-DD): ").strip()
    try:
        datetime.strptime(date_str, "%Y-%m-%d")
    except ValueError:
        print("Invalid date format.")
        return

    day_transactions = [t for t in data["transactions"] if t["date"] == date_str]
    total = sum(t["amount"] for t in day_transactions)

    print(f"\n--- Daily Summary: {date_str} ---")
    if not day_transactions:
        print("No transactions on this date.")
        return

    for t in day_transactions:
        print(f"  {t['category']:<15} SAR {t['amount']:.2f}  {t['description']}")
    print(f"\n  Total Spent : SAR {total:.2f}")


def monthly_summary(data):
    """Show spending summary for a specific month."""
    month_str = input("Enter month (YYYY-MM): ").strip()
    if len(month_str) != 7 or month_str[4] != "-":
        print("Invalid format. Use YYYY-MM.")
        return

    month_transactions = [t for t in data["transactions"] if t["date"].startswith(month_str)]
    total_spent = sum(t["amount"] for t in month_transactions)
    income = data["monthly_income"]
    remaining = income - total_spent
    savings_pct = (remaining / income * 100) if income > 0 else 0

    print(f"\n--- Monthly Summary: {month_str} ---")
    print(f"  Monthly Income   : SAR {income:.2f}")
    print(f"  Total Spent      : SAR {total_spent:.2f}")
    print(f"  Remaining Balance: SAR {remaining:.2f}")
    print(f"  Estimated Savings: {savings_pct:.1f}%")

    # Breakdown by category
    categories_totals = {}
    for t in month_transactions:
        categories_totals[t["category"]] = categories_totals.get(t["category"], 0) + t["amount"]

    if categories_totals:
        print("\n  Spending by Category:")
        for cat, amt in sorted(categories_totals.items(), key=lambda x: -x[1]):
            pct = (amt / total_spent * 100) if total_spent > 0 else 0
            print(f"    {cat:<15} SAR {amt:.2f}  ({pct:.1f}%)")


# ─────────────────────────────────────────────
#  Main Menu
# ─────────────────────────────────────────────

def set_income(data):
    """Set or update monthly income."""
    while True:
        try:
            income = float(input("Enter your monthly income (SAR): "))
            if income < 0:
                print("Income cannot be negative.")
                continue
            data["monthly_income"] = income
            save_data(data)
            print(f"✓ Monthly income set to SAR {income:.2f}")
            break
        except ValueError:
            print("Invalid input. Please enter a number.")


def main():
    data = load_data()
    print("=" * 50)
    print("   Personal Finance Tracker")
    print("=" * 50)

    if data["monthly_income"] == 0:
        print("\nWelcome! Let's start by setting your monthly income.")
        set_income(data)

    while True:
        print("\n--- Main Menu ---")
        print("1. Add Transaction")
        print("2. View All Transactions")
        print("3. Edit Transaction")
        print("4. Delete Transaction")
        print("5. Daily Summary")
        print("6. Monthly Summary")
        print("7. Update Monthly Income")
        print("8. Exit")

        choice = input("Select an option (1-8): ").strip()

        if choice == "1":
            add_transaction(data)
        elif choice == "2":
            view_transactions(data)
        elif choice == "3":
            edit_transaction(data)
        elif choice == "4":
            delete_transaction(data)
        elif choice == "5":
            daily_summary(data)
        elif choice == "6":
            monthly_summary(data)
        elif choice == "7":
            set_income(data)
        elif choice == "8":
            print("Goodbye! Stay on budget!")
            break
        else:
            print("Invalid option. Please enter 1-8.")


if __name__ == "__main__":
    main()
