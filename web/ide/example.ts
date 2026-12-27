/** The script that the page starts with, and the data that it reads. */

export const SCRIPT = `# %% Read
# Made-up patients of a trial, in a file that this page wrote.
labs = read_table("labs.csv")
labs

# %% Summarize
labs |>
  filter(age >= 40) |>
  summarize(
    {
      n: n(),
      mean_crp: mean(crp, skip_missing = true),
    },
    by = [site, arm],
  ) |>
  sort(by = [site, arm])

# %% Draw
labs |>
  draw_scatter(age, crp, group = arm)
`;

/** `labs.csv`: 400 made-up patients, the same at each start. */
export function labs(): string {
  let seed = 7;
  const part = () => (seed = (seed * 48271) % 2147483647) / 2147483647;
  const normal = () => Math.sqrt(-2 * Math.log(part())) * Math.cos(2 * Math.PI * part());
  const sites = ["Athens", "Lyon", "Osaka"];
  const rows = Array.from({ length: 400 }, (_, i) => {
    const age = Math.round(Math.min(90, Math.max(18, 54 + 14 * normal())));
    const arm = part() < 0.5 ? "placebo" : "treated";
    const crp = Math.exp(0.6 + 0.018 * age - (arm === "treated" ? 0.5 : 0) + 0.45 * normal());
    const site = sites[Math.floor(part() * sites.length)];
    const id = `p${String(i + 1).padStart(3, "0")}`;
    return [id, site, arm, age, part() < 0.04 ? "" : crp.toFixed(1)].join(",");
  });
  return `id,site,arm,age,crp\n${rows.join("\n")}\n`;
}
