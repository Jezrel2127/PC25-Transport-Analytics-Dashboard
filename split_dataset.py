import csv
import os

source = "data/US_Accidents_March23.csv"
max_size = 1800 * 1024 * 1024

with open(source, "r", encoding="utf-8-sig", newline="") as infile:
    reader = csv.reader(infile)
    header = next(reader)

    part = 1
    output = None
    writer = None
    current_size = 0

    def open_part(number):
        path = f"data/US_Accidents_part{number}.csv"
        file = open(path, "w", encoding="utf-8", newline="")
        w = csv.writer(file)
        w.writerow(header)
        return file, w, os.path.getsize(path)

    output, writer, current_size = open_part(part)

    for row in reader:
        import io
        buffer = io.StringIO()
        csv.writer(buffer).writerow(row)
        line = buffer.getvalue()
        line_size = len(line.encode("utf-8"))

        if current_size + line_size > max_size:
            output.close()
            part += 1
            output, writer, current_size = open_part(part)

        writer.writerow(row)
        current_size += line_size

    output.close()

print(f"Completed. Created {part} CSV parts.")
