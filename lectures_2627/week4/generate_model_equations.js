const fs = require('node:fs');
const path = require('node:path');
const { Canvas, loadImage } = require('skia-canvas');
const { latexToSvgDataUri } = require('../week1/pptxgenjs_helpers/latex');

const assets = path.join(__dirname, 'assets');
const output = path.join(assets, 'model_equations');
const tex = String.raw;
const formulas = {
  alcohol_score: tex`\mathrm{Score}_{ij}=\alpha_0+\alpha_1 I(\mathrm{age}_{ij}=15)+\alpha_2 I(\mathrm{age}_{ij}=16)+b_{0i}+\varepsilon_{ij}`,
  random_intercept: tex`b_{0i}\overset{\mathrm{iid}}{\sim}N(0,\sigma_b^2)`,
  random_intercept_slope: tex`\begin{pmatrix} b_{0i} \\ b_{1i} \end{pmatrix}\overset{\mathrm{iid}}{\sim} N_2\!\left(\begin{pmatrix}0\\0\end{pmatrix},\begin{pmatrix}\sigma_0^2 & \sigma_{01}\\\sigma_{01} & \sigma_1^2\end{pmatrix}\right)`,
  random_quadratic_growth_model: tex`\mathrm{Height}_{ij}=\beta_0+\beta_1t_{ij}+\beta_2t_{ij}^2+b_{0i}+b_{1i}t_{ij}+b_{2i}t_{ij}^2+\varepsilon_{ij}`,
  random_intercept_slope_curvature: tex`\begin{pmatrix}b_{0i}\\b_{1i}\\b_{2i}\end{pmatrix}\overset{\mathrm{iid}}{\sim}N_3\!\left(\begin{pmatrix}0\\0\\0\end{pmatrix},\begin{pmatrix}\sigma_0^2 & \sigma_{01} & \sigma_{02}\\\sigma_{01} & \sigma_1^2 & \sigma_{12}\\\sigma_{02} & \sigma_{12} & \sigma_2^2\end{pmatrix}\right)`,
  visit_error: tex`\varepsilon_{ij}\overset{\mathrm{iid}}{\sim}N(0,\sigma^2)`,
};

// The existing TeX assets group the height equation and its distributions in two rows.
for (const name of ['linear_growth_model', 'quadratic_growth_model', 'random_slope_growth_model', 'birth_weight_growth_model']) {
  const source = fs.readFileSync(path.join(assets, name + '.tex'), 'utf8');
  const rows = source.split(tex`\begin{gathered}`)[1];
  formulas[name] = rows.split(tex`\\[4pt]`)[0].trim();
}

async function main() {
  fs.mkdirSync(output, { recursive: true });
  for (const [name, formula] of Object.entries(formulas)) {
    const svg = Buffer.from(latexToSvgDataUri(formula).split(',')[1], 'base64').toString();
    const [, , width, height] = svg.match(/viewBox="([^"]+)"/)[1].split(/\s+/).map(Number);
    const w = Math.ceil(width / 8), h = Math.ceil(height / 8);
    const image = await loadImage(Buffer.from(svg.replace(/width="[^"]+"/, `width="${w}"`).replace(/height="[^"]+"/, `height="${h}"`)));
    const canvas = new Canvas(w + 6, h + 6);
    canvas.gpu = false;
    canvas.getContext('2d').drawImage(image, 3, 3, w, h);
    await canvas.toFile(path.join(output, name + '.png'));
  }
}
main().catch(error => { console.error(error); process.exitCode = 1; });
