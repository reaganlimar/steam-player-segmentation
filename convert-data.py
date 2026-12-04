import ast, csv, os

source = "steam-data/steam_new.json"
target = "steam-data/reviews_small.csv"

if not os.path.exists(target):
    with open(source, encoding="utf-8") as fin, \
         open(target + ".tmp", "w", encoding="utf-8", errors="replace", newline="") as fout:
        out = csv.writer(fout)
        out.writerow(["username", "hours", "products", "product_id",
                      "date", "early_access", "text_length"])
        for line in fin:
            r = ast.literal_eval(line)
            out.writerow([r.get("username"), r.get("hours"), r.get("products"),
                          r.get("product_id"), r.get("date"),
                          int(r.get("early_access", False)),
                          len(r.get("text", ""))])
    os.replace(target + ".tmp", target)
