// Worked SQL lessons (SQLite). Same cafe tables and same order as the Python lessons in py.js. Every step is a complete query.
const M = "WITH m(month, cups) AS (\n  VALUES ('2025-01', 7), ('2025-02', 2), ('2025-03', 12)\n)\n";
export const SQL = {
load1: { idea: 'A query is a request written like a sentence: SELECT these columns FROM this table.', steps: [
  ['The star means every column. It is a good way to look at a table first.', 'SELECT *\nFROM menu;'],
  ['Replace the star with the columns you want, separated by commas.', 'SELECT item, price\nFROM menu;'],
  ['The columns come back in the order you list them.', 'SELECT price, item\nFROM menu;'] ],
  trap: ['No comma after the last column. With one there, SQL waits for another name and meets FROM.', 'SELECT item, price,\nFROM menu;'] },
load2: { idea: 'Filtering happens in two moves: ask a yes or no question about every row, then keep the rows that said yes.', steps: [
  ['Ask the question as if it were a column. SQLite answers 1 for yes and 0 for no.', 'SELECT item, price > 4 AS over_four\nFROM menu;'],
  ['Move the question to WHERE and only the yes rows stay.', 'SELECT *\nFROM menu\nWHERE price > 4;'],
  ['Join two questions with AND or OR. Text goes in single quotes, and one = asks "is it equal".', 'SELECT *\nFROM menu\nWHERE price > 4\n  AND kind = \'drink\';'] ],
  trap: ['Without quotes, SQL thinks drink is a column.', 'SELECT *\nFROM menu\nWHERE kind = drink;'] },
load3: { idea: 'SQL always writes its parts in the same order: SELECT, FROM, WHERE, ORDER BY, LIMIT. Sorting happens before the cut.', steps: [
  ['Sort by a column. Smallest comes first unless you say otherwise.', 'SELECT *\nFROM menu\nORDER BY price;'],
  ['LIMIT keeps the top rows of that sorted result. Together they mean "the two cheapest".', 'SELECT *\nFROM menu\nORDER BY price\nLIMIT 2;'],
  ['DESC flips the direction for the most expensive.', 'SELECT item, price\nFROM menu\nORDER BY price DESC\nLIMIT 2;'] ],
  trap: ['The order of the parts is fixed. LIMIT before ORDER BY is an error.', 'SELECT *\nFROM menu\nLIMIT 2\nORDER BY price;'] },
load4: { idea: 'GROUP BY sorts rows into piles. SELECT then says what to report about each pile.', steps: [
  ['With no groups, COUNT(*) counts every row in the table.', 'SELECT COUNT(*) AS orders\nFROM orders;'],
  ['Make a pile per item and you get one count for each. "Latte" and "latte" are two different piles.', 'SELECT item, COUNT(*) AS orders\nFROM orders\nGROUP BY item;'],
  ['AS gave the count a name, so you can sort by it. Here is the most common item on top.', 'SELECT item, COUNT(*) AS n\nFROM orders\nGROUP BY item\nORDER BY n DESC;'] ],
  trap: ['Forget GROUP BY and SQLite gives one row, with an item picked for you. Other databases refuse. Group by every plain column you select.', 'SELECT item, COUNT(*) AS n\nFROM orders;'] },
clean1: { idea: 'To fix text, wrap the column in a function inside SELECT and give the result a name.', steps: [
  ['TRIM removes spaces at both ends. AS names the new column. The table itself does not change.', 'SELECT guest, TRIM(city) AS city\nFROM guests;'],
  ['Wrap a second function around it. Read it from the inside out: trim, then capitals. Its sibling is LOWER.', 'SELECT guest, UPPER(TRIM(city)) AS city\nFROM guests;'],
  ['Now both spellings of Durham match, so they land in one pile.', 'SELECT UPPER(TRIM(city)) AS city, COUNT(*) AS guests\nFROM guests\nGROUP BY UPPER(TRIM(city));'] ],
  trap: ['Without AS, the column is named after the formula, which is awkward to use later.', 'SELECT guest, UPPER(TRIM(city))\nFROM guests;'] },
clean2: { idea: 'A number stored as text looks fine until you do math with it. Convert it first and decide what happens to the bad values.', steps: [
  ['CAST turns text into a number. But "ask" and the blank become 0, which looks like a real price.', 'SELECT item, CAST(price AS REAL) AS price\nFROM menu;'],
  ['So mark the bad values first. NULLIF(price, \'ask\') means "if it is ask, make it missing". Nest a second one for the blank.', 'SELECT item, NULLIF(NULLIF(price, \'ask\'), \'\') AS price\nFROM menu;'],
  ['Then convert. Missing stays missing.', 'SELECT item,\n  CAST(NULLIF(NULLIF(price, \'ask\'), \'\') AS REAL) AS price\nFROM menu;'] ],
  trap: ['See the damage from skipping that step. The two false zeros cut the average in half, from 3.75.', 'SELECT AVG(CAST(price AS REAL)) AS avg_price\nFROM menu;'] },
clean3: { idea: 'A repeat is a row that matches an earlier row in every column. Look at what is repeated before you remove it.', steps: [
  ['Group by every column and count. Anything above 1 is a repeat.', 'SELECT guest, item, COUNT(*) AS copies\nFROM orders\nGROUP BY guest, item;'],
  ['DISTINCT keeps one copy of each row.', 'SELECT DISTINCT *\nFROM orders;'],
  ['It looks at the columns you select. Ask for guest alone and you get one row per guest.', 'SELECT DISTINCT guest\nFROM orders;'] ],
  trap: ['DISTINCT is not a function for one column. The parentheses change nothing here, and Ana still appears twice.', 'SELECT DISTINCT (guest), item\nFROM orders;'] },
clean4: { idea: 'SQLite keeps dates as text. If they are all written year-month-day, sorting and comparing work. So cut the odd ones up and rebuild them.', steps: [
  ['substr takes a piece: start here, take this many. In 02/11/2025, the year starts at character 7 and is 4 long.', 'SELECT day, substr(day, 7, 4) AS year\nFROM orders\nWHERE day LIKE \'%/%\';'],
  ['|| glues text together. Put year, month and day back in order with dashes between.', 'SELECT day,\n  substr(day, 7, 4) || \'-\' ||\n  substr(day, 1, 2) || \'-\' ||\n  substr(day, 4, 2) AS fixed\nFROM orders\nWHERE day LIKE \'%/%\';'],
  ['CASE does this only for rows with a slash. ELSE leaves the others alone. Now sorting gives true date order.', 'SELECT item,\n  CASE WHEN day LIKE \'%/%\'\n    THEN substr(day, 7, 4) || \'-\' ||\n         substr(day, 1, 2) || \'-\' ||\n         substr(day, 4, 2)\n    ELSE day\n  END AS day\nFROM orders\nORDER BY day;'] ],
  trap: ['Without CASE, the good dates get cut up too, and come out as nonsense.', 'SELECT day,\n  substr(day, 7, 4) || \'-\' ||\n  substr(day, 1, 2) || \'-\' ||\n  substr(day, 4, 2) AS fixed\nFROM orders;'] },
clean5: { idea: 'Big cleanups are easier in named steps. WITH gives a query a name, so the next one can read from it like a table.', steps: [
  ['Start with one step: drop the repeats and call the result a. The last SELECT is there to look at it.', 'WITH a AS (\n  SELECT DISTINCT * FROM raw\n)\nSELECT * FROM a;'],
  ['Add a second step that reads from a. A comma separates steps, and WITH appears only once.', 'WITH a AS (\n  SELECT DISTINCT * FROM raw\n), b AS (\n  SELECT LOWER(TRIM(item)) AS item, price\n  FROM a\n)\nSELECT * FROM b;'],
  ['Once you trust each part, you can fold them into one SELECT.', 'SELECT DISTINCT\n  LOWER(TRIM(item)) AS item,\n  CAST(NULLIF(price, \'ask\') AS REAL) AS price\nFROM raw;'] ],
  trap: ['List every column you want to keep. A column left out of SELECT is gone from the result.', 'SELECT DISTINCT LOWER(TRIM(item)) AS item\nFROM raw;'] },
shape1: { idea: 'In a wide table, some of the data is hiding in the column names. Pull out one column at a time and stack the pieces.', steps: [
  ['Take one day. Write its name yourself as text, since it exists only as a heading.', 'SELECT shop, \'mon\' AS day, mon AS cups\nFROM sales;'],
  ['Do the same for the other day, and stack the two with UNION ALL.', 'SELECT shop, \'mon\' AS day, mon AS cups FROM sales\nUNION ALL\nSELECT shop, \'tue\', tue FROM sales;'],
  ['Why bother? Now day is data, so you can group by it.', 'WITH long AS (\n  SELECT shop, \'mon\' AS day, mon AS cups FROM sales\n  UNION ALL\n  SELECT shop, \'tue\', tue FROM sales\n)\nSELECT day, SUM(cups) AS cups\nFROM long\nGROUP BY day;'] ],
  trap: ['Pieces are stacked by position, not by name. Swap two columns in one piece and the values land in the wrong place.', 'SELECT shop, \'mon\' AS day, mon AS cups FROM sales\nUNION ALL\nSELECT \'tue\', shop, tue FROM sales;'] },
shape2: { idea: 'To go wide, you write each new column yourself: count only the rows that belong in it.', steps: [
  ['Counting pairs gives a long table. South never sold a latte, so that pair is simply absent.', 'SELECT shop, item, COUNT(*) AS n\nFROM orders\nGROUP BY shop, item;'],
  ['Ask a question about each row. SQLite answers 1 or 0.', 'SELECT shop, item, item = \'latte\' AS is_latte\nFROM orders;'],
  ['Add up those 1s per shop and you have counted the lattes. One line per item gives one column each, and the absent pair is already 0.', 'SELECT shop,\n  SUM(item = \'latte\') AS latte,\n  SUM(item = \'tea\') AS tea\nFROM orders\nGROUP BY shop;'] ],
  trap: ['COUNT would count the 0s too, because 0 is still a value. Use SUM.', 'SELECT shop, COUNT(item = \'latte\') AS latte\nFROM orders\nGROUP BY shop;'] },
shape3: { idea: 'CASE tries your tests from top to bottom and stops at the first one that is true.', steps: [
  ['Start with one test. Rows that match nothing get NULL.', 'SELECT item, price,\n  CASE WHEN price < 3 THEN \'low\' END AS level\nFROM menu;'],
  ['Add the next range. Tea is exactly 3, so it fails "under 3" and lands in mid. You do not need to repeat "3 or more", because lower prices are already taken.', 'SELECT item, price,\n  CASE WHEN price < 3 THEN \'low\'\n       WHEN price < 5 THEN \'mid\' END AS level\nFROM menu;'],
  ['ELSE catches everything left over. END closes the CASE.', 'SELECT item, price,\n  CASE WHEN price < 3 THEN \'low\'\n       WHEN price < 5 THEN \'mid\'\n       ELSE \'high\' END AS level\nFROM menu;'] ],
  trap: ['Put the wide test first and it grabs the cookie too, so "low" is never used.', 'SELECT item, price,\n  CASE WHEN price < 5 THEN \'mid\'\n       WHEN price < 3 THEN \'low\'\n       ELSE \'high\' END AS level\nFROM menu;'] },
group1: { idea: 'Split the rows into piles, squash each pile into one number, and line the numbers up in a new table.', steps: [
  ['Without groups, AVG squashes the whole table into one row.', 'SELECT AVG(price) AS avg_price\nFROM menu;'],
  ['Add GROUP BY and you get one row per kind. The food average is 9 because the missing price is skipped.', 'SELECT kind, AVG(price) AS avg_price\nFROM menu\nGROUP BY kind;'],
  ['The skipped value is easy to miss. COUNT(price) counts only the real numbers.', 'SELECT kind,\n  AVG(price) AS avg_price,\n  COUNT(price) AS used\nFROM menu\nGROUP BY kind;'] ],
  trap: ['Dividing by COUNT(*) counts the missing row as well, so the food average drops to 4.5.', 'SELECT kind, 1.0 * SUM(price) / COUNT(*) AS avg_price\nFROM menu\nGROUP BY kind;'] },
group2: { idea: 'You cannot filter on a total until the total exists. WHERE filters rows before grouping. HAVING filters groups after.', steps: [
  ['Ask for two summaries at once. COUNT(*) counts rows, and AVG skips the missing tip.', 'SELECT shop,\n  COUNT(*) AS orders,\n  AVG(tip) AS avg_tip\nFROM orders\nGROUP BY shop;'],
  ['HAVING goes after GROUP BY and keeps only the groups that pass.', 'SELECT shop,\n  COUNT(*) AS orders,\n  AVG(tip) AS avg_tip\nFROM orders\nGROUP BY shop\nHAVING COUNT(*) >= 2;'] ],
  trap: ['WHERE runs too early to know the count, so it is an error.', 'SELECT shop, COUNT(*) AS orders\nFROM orders\nWHERE COUNT(*) >= 2\nGROUP BY shop;'] },
group3: { idea: 'A share is one row\'s number divided by the total of the column.', steps: [
  ['Get the total. This query gives a single number.', 'SELECT SUM(sold) AS total\nFROM counts;'],
  ['Put that query in parentheses and you can use its answer as a number, on every row.', 'SELECT item, sold,\n  (SELECT SUM(sold) FROM counts) AS total\nFROM counts;'],
  ['Now divide. Start with 100.0 to keep the decimals.', 'SELECT item, sold,\n  100.0 * sold / (SELECT SUM(sold) FROM counts) AS pct\nFROM counts;'] ],
  trap: ['Divide two whole numbers and SQLite throws away the decimals, so every share becomes 0.', 'SELECT item,\n  sold / (SELECT SUM(sold) FROM counts) AS share\nFROM counts;'] },
join1: { idea: 'A join matches rows from two tables on a shared column. The kind of join decides what happens to rows with no match.', steps: [
  ['JOIN keeps only matches, and ON says what must be equal. East sold nothing, so it disappears.', 'SELECT shops.shop, sales.sale_id\nFROM shops\nJOIN sales ON sales.shop = shops.shop;'],
  ['LEFT JOIN keeps every row of the first table. East stays, with a missing sale_id.', 'SELECT shops.shop, sales.sale_id\nFROM shops\nLEFT JOIN sales ON sales.shop = shops.shop;'],
  ['Now count two ways. COUNT(*) counts rows, so East gets 1. COUNT(sales.sale_id) counts filled-in values, so East gets the 0 you want.', 'SELECT shops.shop,\n  COUNT(*) AS n_rows,\n  COUNT(sales.sale_id) AS n_sales\nFROM shops\nLEFT JOIN sales ON sales.shop = shops.shop\nGROUP BY shops.shop;'] ],
  trap: ['Both tables have a shop column, so say which one you mean. Plain shop is ambiguous.', 'SELECT shop, sale_id\nFROM shops\nLEFT JOIN sales ON sales.shop = shops.shop;'] },
join2: { idea: 'To find rows with no partner, join anyway, then keep the rows where the other side came back empty.', steps: [
  ['Keep every sale and put the matching shop beside it. West finds nothing, so its match is NULL.', 'SELECT sales.sale_id, sales.shop, shops.shop AS found\nFROM sales\nLEFT JOIN shops ON shops.shop = sales.shop;'],
  ['Now keep only the empty ones. West is not a shop we know.', 'SELECT sales.sale_id, sales.shop\nFROM sales\nLEFT JOIN shops ON shops.shop = sales.shop\nWHERE shops.shop IS NULL;'],
  ['NOT IN asks the same question more directly.', 'SELECT *\nFROM sales\nWHERE shop NOT IN (SELECT shop FROM shops);'] ],
  trap: ['Nothing is ever equal to NULL, not even NULL. = NULL quietly returns no rows, so always write IS NULL.', 'SELECT sales.sale_id, sales.shop\nFROM sales\nLEFT JOIN shops ON shops.shop = sales.shop\nWHERE shops.shop = NULL;'] },
join3: { idea: 'When the number is in one table and the label is in another, join first, then group by the label.', steps: [
  ['sales does not know about cities. After the join, each sale carries its city. The short names s and p save typing.', 'SELECT s.shop, s.amount, p.city\nFROM sales s\nJOIN shops p ON p.shop = s.shop;'],
  ['Now group by city. North and South land in the same pile.', 'SELECT p.city,\n  COUNT(*) AS sales,\n  AVG(s.amount) AS avg_amount\nFROM sales s\nJOIN shops p ON p.shop = s.shop\nGROUP BY p.city;'] ],
  trap: ['Forget ON and every sale is paired with every shop. Here 4 sales and 3 shops make 12 rows.', 'SELECT COUNT(*) AS n_rows\nFROM sales s\nJOIN shops p;'] },
an1: { idea: 'A window function looks at other rows but keeps every row. OVER says which rows to look at.', steps: [
  ['Rank everything together. ORDER BY sold DESC makes the biggest number 1. The two 9s tie and share the better place.', 'SELECT city, shop, sold,\n  RANK() OVER (ORDER BY sold DESC) AS place\nFROM shops;'],
  ['PARTITION BY city starts the places again in each city, like group_by before mutate.', 'SELECT city, shop, sold,\n  RANK() OVER (\n    PARTITION BY city\n    ORDER BY sold DESC\n  ) AS place\nFROM shops;'] ],
  trap: ['Without DESC, the smallest number comes first, so the slowest shop looks like the winner.', 'SELECT city, shop, sold,\n  RANK() OVER (PARTITION BY city ORDER BY sold) AS place\nFROM shops;'] },
an2: { idea: 'To compare a row with the one before it, slide the column down by one so the two values sit side by side.', steps: [
  ['substr keeps part of the text, here 4 characters from the first, the year. A longer slice keeps the month too.', 'SELECT day, substr(day, 1, 4) AS year\nFROM sales;'],
  ['Say the monthly totals are 7, 2 and 12, written here as a named step m. LAG fetches the value from the row before.', M + 'SELECT month, cups,\n  LAG(cups) OVER (ORDER BY month) AS before\nFROM m;'],
  ['Subtract to get the change. The first row has nothing before it, so it is missing.', M + 'SELECT month, cups,\n  cups - LAG(cups) OVER (ORDER BY month) AS change\nFROM m;'] ],
  trap: ['The ORDER BY inside OVER decides what "before" means. Order by the wrong column and you compare the wrong months.', M + 'SELECT month, cups,\n  cups - LAG(cups) OVER (ORDER BY cups) AS change\nFROM m;'] },
an3: { idea: 'A running total adds each row to everything above it. SUM can do that when OVER gives it an order.', steps: [
  ['An empty OVER () puts the full total on every row.', 'SELECT shop, week, cups,\n  SUM(cups) OVER () AS total\nFROM sales;'],
  ['Add an order and the sum grows as it goes: 5, then 5 + 8, then 13 + 3, and so on.', 'SELECT shop, week, cups,\n  SUM(cups) OVER (ORDER BY shop, week) AS so_far\nFROM sales;'],
  ['PARTITION BY starts the total again for each shop.', 'SELECT shop, week, cups,\n  SUM(cups) OVER (\n    PARTITION BY shop ORDER BY week\n  ) AS shop_so_far\nFROM sales;'] ],
  trap: ['Rows that tie in the order are added together. Order by week alone and both shops in week 1 show 8.', 'SELECT shop, week, cups,\n  SUM(cups) OVER (ORDER BY week) AS so_far\nFROM sales;'] },
an4: { idea: 'To judge a row against its group, the group\'s number has to sit on the same row. Work it out in a named step, then join it back.', steps: [
  ['One row per item gives the usual wait. That is too short to compare with six rows.', 'SELECT item, AVG(minutes) AS usual\nFROM waits\nGROUP BY item;'],
  ['Name that step u and join it to the waits. Now every row carries its own group\'s average.', 'WITH u AS (\n  SELECT item, AVG(minutes) AS usual\n  FROM waits\n  GROUP BY item\n)\nSELECT w.item, w.minutes, u.usual\nFROM waits w\nJOIN u ON u.item = w.item;'],
  ['SQLite has no standard deviation, but variance is only sums and averages, and it is the standard deviation squared.', 'SELECT item,\n  (SUM(minutes * minutes)\n   - COUNT(*) * AVG(minutes) * AVG(minutes))\n  / (COUNT(*) - 1) AS variance\nFROM waits\nGROUP BY item;'],
  ['So square the distance too, and compare. More than 1 deviation is > 1 * variance. More than 3 would be > 9 * variance. The slow tea stands out.', 'WITH u AS (\n  SELECT item, AVG(minutes) AS usual,\n    (SUM(minutes * minutes)\n     - COUNT(*) * AVG(minutes) * AVG(minutes))\n    / (COUNT(*) - 1) AS variance\n  FROM waits\n  GROUP BY item\n)\nSELECT w.item, w.minutes\nFROM waits w\nJOIN u ON u.item = w.item\nWHERE w.minutes > u.usual\n  AND (w.minutes - u.usual) * (w.minutes - u.usual)\n      > 1 * u.variance;'] ],
  trap: ['One overall average misses the point: it flags every salad and lets the slow tea through.', 'SELECT *\nFROM waits\nWHERE minutes > (SELECT AVG(minutes) + 1 FROM waits);'] },
an5: { idea: 'A line needs two numbers: slope (how much y moves when x goes up by 1) and intercept (y when x is 0). Both can be built from averages.', steps: [
  ['Use only days that have both values, and rename them x and y to keep the math readable.', 'SELECT temp AS x, iced AS y\nFROM days\nWHERE temp IS NOT NULL\n  AND iced IS NOT NULL;'],
  ['Slope is how x and y move together, divided by how much x moves. Each extra degree sells about 0.35 more iced drinks.', 'WITH d AS (\n  SELECT temp AS x, iced AS y FROM days\n  WHERE iced IS NOT NULL\n)\nSELECT (AVG(x*y) - AVG(x)*AVG(y))\n     / (AVG(x*x) - AVG(x)*AVG(x)) AS slope\nFROM d;'],
  ['The line always passes through the two averages. So the intercept is average y minus slope times average x.', 'WITH d AS (\n  SELECT temp AS x, iced AS y FROM days\n  WHERE iced IS NOT NULL\n), s AS (\n  SELECT AVG(x) AS mx, AVG(y) AS my,\n    (AVG(x*y) - AVG(x)*AVG(y))\n    / (AVG(x*x) - AVG(x)*AVG(x)) AS slope\n  FROM d\n)\nSELECT slope AS per_degree,\n  my - slope * mx AS at_zero\nFROM s;'] ],
  trap: ['Skip the filter and the averages use different days: x uses 4 and y uses 3. The slope comes out wrong with no warning.', 'SELECT (AVG(temp*iced) - AVG(temp)*AVG(iced))\n     / (AVG(temp*temp) - AVG(temp)*AVG(temp)) AS slope\nFROM days;'] },
final1: { idea: 'You know every piece already. The skill here is the order: clean the rows, squash them to one row per shop, then attach that to the list of shops.', steps: [
  ['Turn a rating into yes or no. A missing rating stays NULL, which is what you want: it is neither good nor bad.', 'SELECT shop, stars, stars <= 2 AS bad\nFROM sales;'],
  ['The average of 1s and 0s is a share, and AVG skips the NULL. North has 1 bad rating out of 2, so 0.5.', 'SELECT shop, COUNT(*) AS sales, AVG(stars <= 2) AS bad\nFROM sales\nGROUP BY shop;'],
  ['Name that step per and attach it to the full list with LEFT JOIN, so East stays. COALESCE turns its missing count into 0. Its share stays missing, because there is nothing to average.', 'WITH per AS (\n  SELECT shop, COUNT(*) AS sales, AVG(stars <= 2) AS bad\n  FROM sales\n  GROUP BY shop\n)\nSELECT p.shop, COALESCE(per.sales, 0) AS sales, per.bad\nFROM shops p\nLEFT JOIN per ON per.shop = p.shop;'],
  ['Last piece: add across columns by simply adding them in SELECT.', 'SELECT shop, am + pm AS staff\nFROM shops;'] ],
  trap: ['Do not join the raw sales to shops and then add up staff. North has 3 sales, so its 5 staff would be counted 3 times.', 'SELECT p.shop, SUM(p.am + p.pm) AS staff\nFROM shops p\nLEFT JOIN sales s ON s.shop = p.shop\nGROUP BY p.shop;'] }
};
