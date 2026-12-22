import { expect, test } from '@jupyterlab/galata';
import type { IJupyterLabPageFixture } from '@jupyterlab/galata';
import * as path from 'path';

/**
 * The widgets notebook, run as a user would, cell by cell, in JupyterLab:
 * widgets that R and the page both change.
 */

const NOTEBOOK = 'widgets.ipynb';

/** The index of the first cell whose source starts with this text. */
async function cellIndex(page: IJupyterLabPageFixture, start: string) {
  const sources = await page.evaluate(() => {
    const panel = (window as any).jupyterapp.shell.currentWidget;
    return panel.content.widgets.map((cell: any) =>
      cell.model.sharedModel.getSource()
    );
  });
  const index = sources.findIndex((source: string) =>
    source.startsWith(start)
  );
  if (index < 0) {
    throw new Error(`No cell starts with ${start}`);
  }
  return index;
}

const cell = (page: IJupyterLabPageFixture, index: number) =>
  page.locator('.jp-NotebookPanel:not(.lm-mod-hidden) .jp-Cell').nth(index);

/** Runs the cell that starts with this text, waits for it, and returns it. */
async function run(page: IJupyterLabPageFixture, start: string) {
  const index = await cellIndex(page, start);
  await page.notebook.selectCells(index);
  await page.keyboard.press('Control+Enter');
  await expect(cell(page, index).locator('.jp-InputPrompt')).toHaveText(
    /^\[\d+\]:$/,
    { timeout: 60000 }
  );
  return cell(page, index);
}

test.use({ autoGoto: false });

test('the widgets notebook', async ({ page, tmpPath }) => {
  await page.goto();
  await page.contents.uploadFile(
    path.resolve(__dirname, '..', '..', 'preview', NOTEBOOK),
    `${tmpPath}/${NOTEBOOK}`
  );
  await page.notebook.openByPath(`${tmpPath}/${NOTEBOOK}`);
  await page.notebook.activate(NOTEBOOK);
  await page.locator('#jp-main-statusbar').getByText('Idle').waitFor();

  await run(page, 'library(jupyter.widgets)');

  // A slider, which R reads and sets.
  const slider = await run(page, 'slider <- IntSlider(');
  const readout = slider.locator('.widget-readout');
  await expect(readout).toHaveText('5');
  await run(page, 'slider$value <- 8');
  await expect(readout).toHaveText('8');

  // A button, whose clicks R handles.
  const clicks = await run(page, 'button <- Button(');
  await clicks.getByRole('button', { name: 'Click me' }).click();
  await clicks.getByRole('button', { name: 'Click me' }).click();
  await expect(clicks.locator('.widget-output')).toContainText(
    'Clicked 2 times'
  );

  // What a callback prints and raises: under its widget, not under the last
  // cell that ran.
  const fails = await run(page, 'fails <- Button(');
  const last = await run(page, 'slider$value <- 8');
  await fails.getByRole('button', { name: 'Fail' }).click();
  await expect(fails.locator('.jp-OutputArea').first()).toContainText(
    'About to fail'
  );
  await expect(fails.locator('.jp-OutputArea').first()).toContainText(
    'failed on purpose'
  );
  await expect(last.locator('.jp-OutputArea-output')).toHaveCount(0);

  // Output$capture(): the page routes the outputs to the widget.
  const output = (await run(page, 'out <- Output()')).locator('.widget-output');
  const capturing = await run(page, 'cat("before');
  await expect(output).toContainText('one');
  await expect(output.locator('img')).toHaveCount(2);
  await expect(output).toContainText('Warning: careful');
  await expect(output).not.toContainText('before');
  await expect(output).not.toContainText('after');
  await expect(capturing.locator('.jp-OutputArea-output')).toHaveText(
    /^\s*before\s+after\s*$/
  );

  // interact(): a plot, drawn again by R when a control changes.
  const interact = await run(page, 'interact(');
  const plot = interact.locator('.widget-output img');
  await expect(plot).toBeVisible();
  const before = await plot.getAttribute('src');
  await interact
    .locator('.widget-dropdown select')
    .selectOption({ label: 'tomato' });
  await expect(plot).not.toHaveAttribute('src', before ?? '');

  // interact_manual(): nothing until its button is clicked.
  const manual = await run(page, 'interact_manual(');
  await expect(manual.locator('.widget-output')).toHaveText('');
  await manual.getByRole('button', { name: 'Run' }).click();
  await expect(manual.locator('.widget-output')).toContainText('[1] 42');

  // interactive_output()
  const sum = await run(page, 'x <- FloatSlider(');
  await expect(sum.locator('.widget-output')).toContainText('x + y = 3');

  // dlink(), through R.
  const temperatures = await run(page, 'celsius <- FloatSlider(');
  await expect(temperatures.locator('.widget-text input')).toHaveValue('68');

  // Boxes and tabs.
  const tabs = await run(page, 'Tab(');
  await expect(tabs.getByRole('tab', { name: 'Person' })).toBeVisible();
  await expect(tabs.locator('.widget-text input')).toHaveValue('Ada');

  // Layout templates: CSS grids, which follow their areas.
  const app = await run(page, 'app <- AppLayout(');
  const grid = app.locator('.widget-gridbox');
  await expect(grid.getByRole('button', { name: 'Header' })).toBeVisible();
  await expect(grid).toHaveCSS('grid-template-rows', /^40px .* 40px$/);
  await run(page, 'app$left_sidebar <- Button(');
  await expect(grid.getByRole('button', { name: 'Sidebar' })).toBeVisible();

  const gridspec = await run(page, 'grid <- GridspecLayout(');
  const top = gridspec.getByRole('button', { name: 'Top' });
  const left = gridspec.getByRole('button', { name: 'Left' });
  await expect(top).toBeVisible();
  // The top button spans the 3 columns, the left one the 2 rows below
  const topBox = await top.boundingBox();
  const leftBox = await left.boundingBox();
  expect(topBox!.width).toBeGreaterThan(2 * leftBox!.width);
  expect(leftBox!.height).toBeGreaterThan(1.5 * topBox!.height);

  // Image(): the browser shows an SVG file only with its format.
  const picture = (await run(page, 'circle <- tempfile(')).locator('img');
  await expect(picture).toHaveJSProperty('naturalWidth', 80);

  const name = await run(page, 'name <- Text(');
  await run(page, 'name$focus()');
  await expect(name.locator('.widget-text input')).toBeFocused();

  // anywidget(): a JavaScript module of the notebook, its style, and a
  // command that R answers.
  const counter = await run(page, 'counter <- anywidget(');
  const count = counter.locator('.r-counter');
  await expect(count).toHaveText('count is 0');
  await expect(count).toHaveCSS('background-color', 'rgb(39, 109, 195)');
  await count.click();
  await expect(count).toHaveText('count is 1');
  await expect(counter.locator('.jp-OutputArea').first()).toContainText(
    'R sees 1'
  );
  await run(page, 'counter$count <- 10');
  await expect(count).toHaveText('count is 10');
  await counter.getByRole('button', { name: 'Double it' }).click();
  await expect(
    counter.getByRole('button', { name: 'R says 20' })
  ).toBeVisible();
});
