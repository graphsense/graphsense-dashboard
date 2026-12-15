import { test, expect, waitForPathfinder, ADDRESS, addressNode } from './fixtures'

/**
 * Opening the annotation hovercard puts the cursor in its label box. The
 * hovercard stays hidden until it has measured itself, and a browser ignores
 * focus() on a hidden element without reporting it, so this is a matter of
 * browser timing that elm-test cannot see.
 */

const openAddress = async (page: import('@playwright/test').Page) => {
  await page.goto(`/pathfinder/btc/address/${ADDRESS}`)
  await waitForPathfinder(page)
  await expect(addressNode(page, ADDRESS)).toBeVisible()
}

const expectLabelFocused = async (page: import('@playwright/test').Page) => {
  const label = page.locator('#annotation-label-textbox')
  await expect(label).toBeFocused()
  await page.keyboard.type('suspect')
  await expect(label).toHaveValue('suspect')
}

test('the toolbar Annotate button puts the cursor in the label box', async ({ app }) => {
  await openAddress(app)
  await app.getByTestId('gs-toolbar-annotate').click()
  await expectLabelFocused(app)
})

test('"Annotate address" in the context menu puts the cursor in the label box', async ({ app }) => {
  await openAddress(app)
  await addressNode(app, ADDRESS).click({ button: 'right' })
  await app.getByText('Annotate address').click()
  await expectLabelFocused(app)
})
