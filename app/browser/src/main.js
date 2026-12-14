import { mount } from 'svelte'
// self-hosted fonts (README, Look and Voice): the UI face and the serif for
// plan text; each loads only the subsets a page uses
import '@fontsource-variable/lexend/wght.css'
import '@fontsource-variable/literata/wght.css'
import './app.css'
import App from './App.svelte'

const app = mount(App, {
  target: document.getElementById('app'),
})

export default app
