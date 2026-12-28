// Worked Python lessons, one per level. They use a small cafe on purpose, so the idea carries over but the answer is not given away.
// data builds the example tables, which the R and SQL lessons share. steps: [what to notice, code]. trap: [what goes wrong, code that shows it or null].
// tools/make-lessons.py runs every step in all three languages and saves the real results in results.js.
const MENU = `menu = pd.DataFrame({"item": ["latte", "tea", "bagel", "salad"], "kind": ["drink", "drink", "food", "food"], "price": [4.5, 3, 3.5, 9]})`;
export const PY = {
load1: { idea: 'Square brackets pull columns out of a table. What you put inside decides what you get back.', data: MENU, show: ['menu'], steps: [
  ['One name in brackets gives you that column by itself. It is a list of values, not a table.', 'menu["item"]'],
  ['To get several columns, you hand over a list of names. In Python a list has its own brackets, like ["item", "price"]. Put that list inside the first pair and you get a table.', 'menu[["item", "price"]]'],
  ['The columns come back in the order you list them.', 'menu[["price", "item"]]'] ],
  trap: ['With only one pair of brackets, pandas looks for a single column called "item, price" and cannot find it.', 'menu["item", "price"]'] },
load2: { idea: 'Filtering happens in two moves: ask a yes or no question about every row, then keep the rows that said yes.', data: MENU, show: ['menu'], steps: [
  ['Ask the question. You get one True or False per row.', 'menu["price"] > 4'],
  ['Put that question inside the table\'s brackets. Only the True rows stay.', 'menu[menu["price"] > 4]'],
  ['For two questions, join them with & (and) or | (or). Each question gets its own parentheses. Use == to ask "is it equal".', 'menu[(menu["price"] > 4) & (menu["kind"] == "drink")]'] ],
  trap: ['Leave out the parentheses and Python does the & first, which makes no sense here, so it stops.', 'menu[menu["price"] > 4 & menu["kind"] == "drink"]'] },
load3: { idea: 'Each step hands a new table to the next one. Read a chain from left to right, like a pipe.', data: MENU, show: ['menu'], steps: [
  ['Sort by a column. Smallest comes first unless you say otherwise.', 'menu.sort_values("price")'],
  ['Now take the top rows of that sorted table. Together they mean "the two cheapest".', 'menu.sort_values("price").head(2)'],
  ['Flip the direction for the most expensive, then keep the columns you want at the end.', 'menu.sort_values("price", ascending=False).head(2)[["item", "price"]]'] ],
  trap: ['Order matters. If head comes first, you sort whichever two rows happened to be on top, and the bagel never gets a chance.', 'menu.head(2).sort_values("price")'] },
load4: { idea: 'groupby sorts rows into piles. On its own it shows nothing. You have to say what to do with each pile.', data: `orders = pd.DataFrame({"order_id": [1, 2, 3, 4, 5], "item": ["latte", "tea", "latte", "Latte", "tea"]})`, show: ['orders'], steps: [
  ['Make a pile per item, then measure each pile with size(). Notice that "Latte" and "latte" are two different piles.', 'orders.groupby("item").size()'],
  ['In that result, item has become the row label (shown in italics), not a normal column, and the counts have no name. reset_index fixes both.', 'orders.groupby("item").size().reset_index(name="orders")'],
  ['Now it is an ordinary table, so you can keep going. Here is the most common item on top.', 'orders.groupby("item").size().reset_index(name="orders").sort_values("orders", ascending=False)'] ],
  trap: ['count() looks similar, but it counts filled-in cells in every other column. For "how many rows", use size().', 'orders.groupby("item").count()'] },
clean1: { idea: 'To fix text, take the column out, clean it, then put it back into the table.', data: `guests = pd.DataFrame({"guest": ["Ana", "Ben", "Cy"], "city": [" durham", "DURHAM ", "Raleigh"]})`, show: ['guests'], steps: [
  ['.str means "do this to the text in every row". strip() removes spaces at both ends.', 'guests["city"].str.strip()'],
  ['Chain a second fix. You write .str again because each step returns a new column. title() makes Durham. Its siblings are lower() and upper().', 'guests["city"].str.strip().str.title()'],
  ['So far the table has not changed. assign() gives you the table with that column replaced.', 'guests.assign(city=guests["city"].str.strip().str.title())'] ],
  trap: ['Forget .str and pandas thinks you want to strip the column itself.', 'guests["city"].strip()'] },
clean2: { idea: 'A number stored as text looks fine until you do math with it. Convert it first and decide what happens to the bad values.', data: `menu = pd.DataFrame({"item": ["latte", "tea", "special", "salad"], "price": ["4.5", "3", "ask", ""]})`, show: ['menu'], steps: [
  ['Here is the problem. Doubling text just repeats it.', 'menu["price"] * 2'],
  ['to_numeric converts the column. errors="coerce" means "if you cannot read it, make it missing". Both "ask" and the blank become NaN.', 'pd.to_numeric(menu["price"], errors="coerce")'],
  ['Now math works. The average uses the two real prices and skips the missing ones.', 'pd.to_numeric(menu["price"], errors="coerce").mean()'] ],
  trap: ['Without errors="coerce", one bad value stops everything.', 'pd.to_numeric(menu["price"])'] },
clean3: { idea: 'A repeat is a row that matches an earlier row in every column. Look at what is repeated before you remove it.', data: `orders = pd.DataFrame({"guest": ["Ana", "Ben", "Ana", "Ana"], "item": ["latte", "tea", "latte", "tea"]})`, show: ['orders'], steps: [
  ['duplicated() marks each row that has already appeared. The first copy is False.', 'orders.duplicated()'],
  ['drop_duplicates() removes those marked rows and keeps the first copy.', 'orders.drop_duplicates()'],
  ['Add subset to compare only some columns. This keeps one row per guest, so Ana loses her tea. Use it only when you mean it.', 'orders.drop_duplicates(subset=["guest"])'] ],
  trap: ['Only exact copies count. A stray space or capital makes two rows different, and both stay.', 'pd.DataFrame({"item": ["tea", "tea "]}).drop_duplicates()'] },
clean4: { idea: 'A date stored as text is only characters. Turn it into a real date and pandas can sort it, compare it and write it any way you like.', data: `orders = pd.DataFrame({"item": ["latte", "tea", "bagel"], "day": ["2025-01-09", "02/11/2025", "2025-02-03"]})`, show: ['orders'], steps: [
  ['to_datetime reads the text. format="mixed" says "work out the style row by row". Both styles come out the same.', 'pd.to_datetime(orders["day"], format="mixed")'],
  ['Real dates know their parts, through .dt. The tea is month 2, so 02/11 was read as February 11.', 'pd.to_datetime(orders["day"], format="mixed").dt.month'],
  ['Use assign to put the fixed dates back in the table. Now sorting puts them in true date order.', 'orders.assign(day=pd.to_datetime(orders["day"], format="mixed")).sort_values("day")'] ],
  trap: ['If your file writes the day first, say so with dayfirst=True. The same text then means November 2.', 'pd.to_datetime(pd.Series(["02/11/2025"]), dayfirst=True)'] },
clean5: { idea: 'Big cleanups are easier in small saved steps. Give the table a name, fix one thing per line, and look at it at the end.', data: `raw = pd.DataFrame({"item": [" Latte", "tea", "tea", "BAGEL "], "price": ["4.5", "3", "3", "ask"]})`, show: ['raw'], steps: [
  ['Drop repeats and save the result under a new name. copy() makes it a separate table, so raw stays untouched. The last line, df, is there only to show it.', 'df = raw.drop_duplicates().copy()\ndf'],
  ['df["item"] = ... replaces one column. The right side is worked out first, then stored.', 'df["item"] = df["item"].str.strip().str.lower()\ndf'],
  ['Same shape for the next column. Fixing one thing per line makes it easy to see which line broke.', 'df["price"] = pd.to_numeric(df["price"], errors="coerce")\ndf'] ],
  trap: ['Saving shows nothing. If your last line is an assignment, there is no table to check, so end with the name on its own line.', null] },
shape1: { idea: 'In a wide table, some of the data is hiding in the column names. melt moves those names into a column of their own.', data: `sales = pd.DataFrame({"shop": ["North", "South"], "mon": [12, 7], "tue": [15, 9]})`, show: ['sales'], steps: [
  ['Say which column identifies a row. It stays put. Every other column is stacked: its name goes into variable and its number into value.', 'sales.melt(id_vars="shop")'],
  ['Give those two new columns real names.', 'sales.melt(id_vars="shop", var_name="day", value_name="cups")'],
  ['Why bother? Now day is data, so you can group by it.', 'sales.melt(id_vars="shop", var_name="day", value_name="cups").groupby("day", as_index=False).agg(cups=("cups", "sum"))'] ],
  trap: ['Leave out id_vars and the shop names get stacked in with the numbers.', 'sales.melt()'] },
shape2: { idea: 'To go wide, you choose one column for the rows, one for the new column headings, and something to put in the cells.', data: `orders = pd.DataFrame({"shop": ["North", "North", "North", "South"], "item": ["latte", "latte", "tea", "tea"]})`, show: ['orders'], steps: [
  ['Counting pairs gives a long table. South never sold a latte, so that pair is simply absent.', 'orders.groupby(["shop", "item"]).size().reset_index(name="n")'],
  ['crosstab counts the same pairs but spreads them out: first column down the side, second across the top. The absent pair becomes 0.', 'pd.crosstab(orders["shop"], orders["item"])'],
  ['shop is a row label there (in italics). reset_index turns it back into a column.', 'pd.crosstab(orders["shop"], orders["item"]).reset_index()'] ],
  trap: ['pivot also goes wide, but it leaves gaps as missing, and you would still have to fill them.', 'orders.groupby(["shop", "item"]).size().reset_index(name="n").pivot(index="shop", columns="item", values="n")'] },
shape3: { idea: 'pd.cut drops each number into a range. The part to get right is which range an edge value lands in.', data: `menu = pd.DataFrame({"item": ["cookie", "tea", "latte", "salad"], "price": [2, 3, 4.5, 9]})`, show: ['menu'], steps: [
  ['Three ranges need four edges. By default the right edge is included, shown by ]. So tea, at exactly 3, falls in the lowest range.', 'pd.cut(menu["price"], bins=[0, 3, 5, 100])'],
  ['right=False includes the left edge instead, shown by [. Now 3 starts the middle range. This is what you want for "under 3" and "3 and up".', 'pd.cut(menu["price"], bins=[0, 3, 5, 100], right=False)'],
  ['Add one label per range and store it as a new column.', 'menu.assign(level=pd.cut(menu["price"], bins=[0, 3, 5, 100], right=False, labels=["low", "mid", "high"]))'] ],
  trap: ['A value outside your edges becomes missing without any warning. Make the last edge big enough.', 'pd.cut(menu["price"], bins=[0, 3, 5], right=False)'] },
group1: { idea: 'Split the rows into piles, squash each pile into one number, and line the numbers up in a new table.', data: `menu = pd.DataFrame({"item": ["latte", "tea", "bagel", "salad"], "kind": ["drink", "drink", "food", "food"], "price": [4.5, 3, None, 9]})`, show: ['menu'], steps: [
  ['Pile by kind, pick the column to measure, then say how. The food average is 9 because the missing price is skipped.', 'menu.groupby("kind")["price"].mean()'],
  ['agg does the same but lets you name the result. Read avg_price=("price", "mean") as "make avg_price from price, using mean".', 'menu.groupby("kind").agg(avg_price=("price", "mean"))'],
  ['as_index=False keeps kind as a normal column and saves you a reset_index.', 'menu.groupby("kind", as_index=False).agg(avg_price=("price", "mean"))'] ],
  trap: ['The skipped value is easy to miss. Ask for a count next to the mean to see how many numbers are behind it.', 'menu.groupby("kind", as_index=False).agg(avg_price=("price", "mean"), used=("price", "count"))'] },
group2: { idea: 'You cannot filter on a total until the total exists. Summarise first, then filter the summary.', data: `orders = pd.DataFrame({"order_id": [1, 2, 3, 4], "shop": ["North", "North", "South", "North"], "tip": [2, None, 1, 3]})`, show: ['orders'], steps: [
  ['Ask for two summaries at once, separated by a comma. "size" counts rows. "mean" skips the missing tip.', 'orders.groupby("shop", as_index=False).agg(orders=("order_id", "size"), avg_tip=("tip", "mean"))'],
  ['query keeps rows of that summary. Inside the quotes you write column names plainly, as in filter().', 'orders.groupby("shop", as_index=False).agg(orders=("order_id", "size"), avg_tip=("tip", "mean")).query("orders >= 2")'],
  ['The same thing spread over lines. Wrap a long chain in parentheses and you can start each line with a dot.', '(\n  orders\n  .groupby("shop", as_index=False)\n  .agg(orders=("order_id", "size"),\n       avg_tip=("tip", "mean"))\n  .query("orders >= 2")\n)'] ],
  trap: ['The table does not have an orders column until agg makes it, so filtering too early fails.', 'orders.query("orders >= 2")'] },
group3: { idea: 'A share is one row\'s number divided by the total of the column.', data: `counts = pd.DataFrame({"item": ["latte", "tea", "bagel"], "sold": [10, 6, 4]})`, show: ['counts'], steps: [
  ['Get the total. This is a single number.', 'counts["sold"].sum()'],
  ['Divide the whole column by it. pandas repeats the one number for every row.', '100 * counts["sold"] / counts["sold"].sum()'],
  ['Store it with assign. In a chain the table has no name yet, so lambda d: means "call the table so far d, and use it like this".', 'counts.assign(pct=lambda d: 100 * d["sold"] / d["sold"].sum())'] ],
  trap: ['Check your work: shares of everything should add up to 100.', 'counts.assign(pct=lambda d: 100 * d["sold"] / d["sold"].sum())["pct"].sum()'] },
join1: { idea: 'merge matches rows from two tables on a shared column. how decides what happens to rows with no match.', data: `shops = pd.DataFrame({"shop": ["North", "South", "East"], "city": ["Durham", "Durham", "Cary"]})\nsales = pd.DataFrame({"sale_id": [1, 2, 3], "shop": ["North", "North", "South"]})`, show: ['shops', 'sales'], steps: [
  ['On its own, merge keeps only matches. East sold nothing, so it disappears.', 'shops.merge(sales, on="shop")'],
  ['how="left" keeps every row of the table on the left. East stays, with a missing sale_id.', 'shops.merge(sales, on="shop", how="left")'],
  ['Now count two ways. "size" counts rows, so East gets 1. "count" counts filled-in values, so East gets the 0 you want.', 'shops.merge(sales, on="shop", how="left").groupby("shop", as_index=False).agg(rows=("shop", "size"), sales=("sale_id", "count"))'] ],
  trap: ['Swap the tables and "left" protects the wrong one. East is gone again.', 'sales.merge(shops, on="shop", how="left")'] },
join2: { idea: 'To find rows with no partner, ask "is this value in the other table?" and keep the ones that say no.', data: `sales = pd.DataFrame({"sale_id": [1, 2, 3], "shop": ["North", "West", "South"]})\nshops = pd.DataFrame({"shop": ["North", "South"]})`, show: ['sales', 'shops'], steps: [
  ['isin checks each value against the other column.', 'sales["shop"].isin(shops["shop"])'],
  ['~ flips every answer. Read it as "not".', '~sales["shop"].isin(shops["shop"])'],
  ['Use the flipped answers as a filter. West is not a shop we know.', 'sales[~sales["shop"].isin(shops["shop"])]'] ],
  trap: ['Give isin the column, not the whole table. With the table, it compares against column names and calls everything an orphan.', 'sales[~sales["shop"].isin(shops)]'] },
join3: { idea: 'When the number is in one table and the label is in another, join first, then group by the label.', data: `sales = pd.DataFrame({"shop": ["North", "North", "South", "East"], "amount": [5, 7, 4, 10]})\nshops = pd.DataFrame({"shop": ["North", "South", "East"], "city": ["Durham", "Durham", "Cary"]})`, show: ['sales', 'shops'], steps: [
  ['sales does not know about cities. After the merge, each sale carries its city.', 'sales.merge(shops, on="shop")'],
  ['Now city is an ordinary column, so group by it. North and South land in the same pile.', 'sales.merge(shops, on="shop").groupby("city", as_index=False).agg(sales=("shop", "size"), avg_amount=("amount", "mean"))'] ],
  trap: ['If the label table lists a shop twice, every sale there is doubled. Count rows after a merge: here 4 sales turned into 6.', 'len(sales.merge(pd.concat([shops, shops.head(1)]), on="shop"))'] },
an1: { idea: 'rank gives each row its place. Add groupby and the places start again inside every group.', data: `shops = pd.DataFrame({"city": ["Durham", "Durham", "Durham", "Cary", "Cary"], "shop": ["North", "South", "Main", "East", "West"], "sold": [9, 12, 9, 5, 8]})`, show: ['shops'], steps: [
  ['Rank everything together. ascending=False makes the biggest number 1. The two 9s tie, and by default they share the average of their places.', 'shops["sold"].rank(ascending=False)'],
  ['method="min" gives ties the better place, the way sports do it.', 'shops["sold"].rank(ascending=False, method="min")'],
  ['Group by city first and each city gets its own number 1. The result has one value per row, so it can go straight in as a column.', 'shops.assign(place=shops.groupby("city")["sold"].rank(ascending=False, method="min"))'] ],
  trap: ['Without ascending=False, the smallest number comes first, so the slowest shop looks like the winner.', 'shops.assign(place=shops.groupby("city")["sold"].rank(method="min"))'] },
an2: { idea: 'To compare a row with the one before it, slide the column down by one so the two values sit side by side.', data: `sales = pd.DataFrame({"day": ["2025-01-05", "2025-01-20", "2025-02-02", "2025-03-01", "2025-03-09", "2025-03-30"], "cups": [3, 4, 2, 5, 1, 6]})`, show: ['sales'], steps: [
  ['Slice text with [:4] to keep the first 4 characters, here the year. A longer slice keeps the month too.', 'sales["day"].str[:4]'],
  ['Say the monthly totals are 7, 2 and 12. shift() slides them down one row, so each month sits beside the month before.', 'm = pd.DataFrame({"month": ["Jan", "Feb", "Mar"], "cups": [7, 2, 12]})\nm.assign(before=m["cups"].shift())'],
  ['diff() does the slide and the subtraction together. The first row has nothing before it, so it is missing.', 'm.assign(change=m["cups"].diff())'] ],
  trap: ['diff trusts the order of the rows. Sort by date first, or you compare the wrong months.', 'm.sort_values("cups").assign(change=lambda d: d["cups"].diff())'] },
an3: { idea: 'A running total adds each row to everything above it.', data: `sales = pd.DataFrame({"shop": ["North", "North", "South", "South"], "week": [1, 2, 1, 2], "cups": [5, 8, 3, 4]})`, show: ['sales'], steps: [
  ['cumsum walks down the column: 5, then 5 + 8, then 13 + 3, and so on.', 'sales["cups"].cumsum()'],
  ['Save it with square brackets on the left. This adds a new column to the table.', 'sales["so_far"] = sales["cups"].cumsum()\nsales'],
  ['Group first and the total starts again for each shop.', 'sales["shop_so_far"] = sales.groupby("shop")["cups"].cumsum()\nsales'] ],
  trap: ['The last running total should equal the plain sum. If it does not, rows were missing or out of place.', 'sales["cups"].sum()'] },
an4: { idea: 'To judge a row against its group, the group\'s number has to sit on the same row. transform puts it there.', data: `waits = pd.DataFrame({"item": ["tea", "tea", "tea", "salad", "salad", "salad"], "minutes": [2, 3, 10, 12, 14, 13]})`, show: ['waits'], steps: [
  ['A normal grouped mean gives one row per item. That is too short to compare with six rows.', 'waits.groupby("item")["minutes"].mean()'],
  ['transform works out the same means, then repeats each one on every row of its group.', 'waits.assign(usual=waits.groupby("item")["minutes"].transform("mean"))'],
  ['Now compare row by row. A 10 minute tea is slow for tea, though it would be quick for a salad.', 'usual = waits.groupby("item")["minutes"].transform("mean")\nspread = waits.groupby("item")["minutes"].transform("std")\nwaits[waits["minutes"] > usual + spread]'] ],
  trap: ['One overall average misses the point: it flags every salad and lets the slow tea through.', 'waits[waits["minutes"] > waits["minutes"].mean() + 1]'] },
an5: { idea: 'A line needs two numbers: slope (how much y moves when x goes up by 1) and intercept (y when x is 0). Least squares finds the pair that fits best.', data: `days = pd.DataFrame({"temp": [10, 20, 30, 40], "iced": [2, 6, 9, None]})`, show: ['days'], steps: [
  ['A line cannot use a day with a missing value, so drop those rows first.', 'd = days.dropna(subset=["temp", "iced"])\nd'],
  ['polyfit takes x, then y, then 1 for a straight line. It gives back two numbers, which you can catch in two names.', 'slope, intercept = np.polyfit(d["temp"], d["iced"], 1)\nround(slope, 3)'],
  ['Read it: each extra degree sells about 0.35 more iced drinks. Use the line to guess for 25 degrees.', 'round(slope * 25 + intercept, 1)'],
  ['To make a one-row table, give DataFrame a name and a one-item list for each column.', 'pd.DataFrame({"per_degree": [slope], "at_zero": [intercept]})'] ],
  trap: ['Leave the missing value in and nothing warns you. Both numbers just come back as nan.', 'np.polyfit(days["temp"], days["iced"], 1)'] },
final1: { idea: 'You know every piece already. The skill here is the order: clean the rows, squash them to one row per shop, then attach that to the list of shops.', data: `shops = pd.DataFrame({"shop": ["North", "South", "East"], "am": [2, 1, 1], "pm": [3, 2, 1]})\nsales = pd.DataFrame({"shop": ["North", "North", "North", "South"], "stars": [5, 1, None, 4]})`, show: ['shops', 'sales'], steps: [
  ['Turn a rating into yes or no. Look at the third row: a missing rating says False, as if the guest were happy.', 'sales["stars"] <= 2'],
  ['where() keeps an answer only if the test inside is true. Rows with no rating go back to missing, so they will not be counted.', 'sales["bad"] = (sales["stars"] <= 2).where(sales["stars"].notna()).astype(float)\nsales'],
  ['One row per shop. The mean of 1s and 0s is a share: North has 1 bad rating out of 2, so 0.5.', 'per = sales.groupby("shop", as_index=False).agg(sales=("shop", "size"), bad=("bad", "mean"))\nper'],
  ['Attach it to the full list with a left join, so East stays. Then fill only the count with 0. Its share stays missing, because there is nothing to average.', 'df = shops.merge(per, on="shop", how="left")\ndf["sales"] = df["sales"].fillna(0)\ndf'],
  ['Last piece: add across columns instead of down. axis=1 means "go along the row".', 'df["staff"] = df[["am", "pm"]].sum(axis=1)\ndf'] ],
  trap: ['Do not fill every gap with 0. That would claim East had 0% bad ratings, when it had no ratings at all.', 'df.fillna(0)'] }
};
