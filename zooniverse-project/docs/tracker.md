[← All documentation](README.md)

# Tracking Spreadsheet (`tracker.xlsx`)

| Sheet | Purpose |
|---|---|
| **Subject Set Tracker** | One row per transect — subject set name & ID, image counts, upload/export dates, script versions, status |
| **Script Version Log** | Every script version with Git commit/tag reference |
| **Export Log** | Every classification export download |
| **Summary Dashboard** | Auto-calculated totals and status breakdown |

## Finding your Subject Set ID

After a subject set is created, the ID appears in the Zooniverse URL:

```
https://www.zooniverse.org/lab/24397/subject-sets/135054
                                                   ^^^^^^
                                             Subject Set ID
```

## Status values

| Status | Meaning |
|---|---|
| `Not Uploaded` | Images exist locally, not yet sent to Zooniverse |
| `Uploaded` | Images uploaded, subject set active |
| `In Progress` | Being classified by volunteers |
| `Awaiting Export` | Classification complete, export not yet downloaded |
| `Complete` | Exported and saved |
| `On Hold` | Paused |
