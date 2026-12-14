"""One sizing controller respects figure policy and natural container flow."""

import json
from pathlib import Path
import shutil
import subprocess
import sys
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst/python"))
import callbacks.layout_interactions as interactions
from callbacks.view_state import register_view_state_callbacks
from utils.helpers import get_default_container_style, create_empty_figure_with_style


class CompositeResizeTests(unittest.TestCase):
    def test_empty_and_populated_containers_use_natural_height_without_chrome_allowance(self):
        short = get_default_container_style(400)
        tall = get_default_container_style(1800)
        self.assertEqual(short, tall)
        self.assertEqual(short["height"], "auto")
        self.assertEqual(short["minHeight"], "0")
        self.assertEqual(short["overflowX"], "auto")
        figure, style = create_empty_figure_with_style("Empty", 400)
        self.assertEqual(style, short)
        self.assertIsNone(figure.layout.height)

    def test_tab_return_and_figure_changes_share_one_clientside_controller(self):
        calls = []
        class CallbackApp:
            def callback(self, *args, **kwargs):
                return lambda function: function
        with patch.object(interactions, "clientside_callback", side_effect=lambda *args, **kwargs: calls.append(args)):
            interactions.register_layout_interaction_callbacks(CallbackApp())
        resize = [args for args in calls if "__ccvCompositeSizing" in args[0]]
        self.assertEqual(len(resize), 1)
        self.assertEqual({value.component_id for value in resize[0][2]}, {"main-tabs", "composite-plot"})
        self.assertIn("ResizeObserver", resize[0][0])
        class App:
            def __init__(self): self.outputs = []
            def callback(self, *args, **kwargs):
                self.outputs.extend(args[0] if isinstance(args[0], list) else [args[0]])
                return lambda function: function
        app = App()
        register_view_state_callbacks(app)
        self.assertFalse(any(value.component_id == "composite-plot-container" and value.component_property == "style"
                             for value in app.outputs))

    def test_controller_restores_inner_plot_policy_shrinks_and_observes_wrapper_width(self):
        node = shutil.which("node")
        if not node:
            self.skipTest("Node is unavailable for the client controller check")
        script = r"""
const assert = require('node:assert/strict');
const resize = __CALLBACK__;
let tasks = new Map(), next = 1, listeners = [];
global.setTimeout = (fn, delay) => {const id = next++; tasks.set(id, {fn, delay}); return id;};
global.clearTimeout = id => tasks.delete(id);
global.requestAnimationFrame = fn => setTimeout(fn, 0);
let width = 900, calls = [];
let graph = {_fullLayout:{width:10,height:450,autosize:true},layout:{},isConnected:true};
function outer() {return {style:{width:'100%'},classList:{contains:()=>false},
  getBoundingClientRect:()=>({width}),getClientRects:()=>width>0?[{}]:[],
  querySelector:()=>graph};}
let wrapper = outer();
const container = {style:{height:'auto',minHeight:'0'}};
global.ResizeObserver = class {constructor(callback){this.callback=callback;} observe(){} disconnect(){}};
global.window = {ResizeObserver, dash_clientside:{no_update:'no-update'},
  addEventListener:(name,fn)=>listeners.push([name,fn]), Plotly:{
    relayout:(target,layout)=>{assert.equal(target,graph); calls.push(['relayout',layout]);
      Object.assign(graph.layout,layout);Object.assign(graph._fullLayout,layout);return Promise.resolve();},
    redraw:target=>{assert.equal(target,graph);calls.push(['redraw']);return Promise.resolve();},
    Plots:{resize:target=>{assert.equal(target,graph);calls.push(['resize']);return Promise.resolve();}}
  }};
global.document = {getElementById:id=>id==='composite-plot'?wrapper:id==='composite-plot-container'?container:null};
async function flush(){for(let limit=0;limit<100;limit++){
  if(tasks.size){const [id,task]=[...tasks].sort((a,b)=>a[1].delay-b[1].delay)[0];tasks.delete(id);task.fn();}
  for(let turn=0;turn<8;turn++)await Promise.resolve();
  if(!tasks.size)return;
}throw new Error('Resize controller did not settle');}
(async()=>{
 const fixed={data:[{x:[1]}],layout:{width:1840,height:1500,autosize:false,
  meta:{composite_dimensions:{width:1840,height:1500,autosize:false}}}};
 const original=JSON.stringify(fixed);
 graph.layout=fixed.layout; // Plotly and Dash can initially share this object.
 resize('dashboard',fixed);await flush();
 assert.equal(graph._fullLayout.width,1840);assert.equal(graph._fullLayout.height,1500);
 assert.equal(wrapper.style.height,'1500px');assert.equal(JSON.stringify(fixed),original);
 width=760;window.__ccvCompositeSizing.observer.callback();await flush();
 assert.equal(graph._fullLayout.width,1840);
 const few={data:[{x:[1]}],layout:{height:410,autosize:true,
  meta:{composite_dimensions:{width:null,height:410,autosize:true}}}};
 resize('dashboard',few);await flush();
 assert.equal(graph._fullLayout.width,760);assert.equal(graph._fullLayout.height,410);
 assert.equal(wrapper.style.height,'410px');assert.deepEqual(container.style,{height:'auto',minHeight:'0'});
 width=0;const before=calls.length;window.__ccvCompositeSizing.observer.callback();await flush();
 resize('dashboard',few);await flush();assert.equal(calls.length,before);
 width=1030;window.__ccvCompositeSizing.observer.callback();await flush();
 assert.equal(graph._fullLayout.width,1030);
 resize('overlap',few);await flush();
 delete few.layout.height; // Dash can remove this while its tab is unmounted.
 graph={_fullLayout:{width:10,height:450,autosize:true},layout:{},isConnected:true};wrapper=outer();
 resize('dashboard',few);await flush();
 assert.equal(graph._fullLayout.width,1030);assert.equal(graph._fullLayout.height,410);
 resize('dashboard',{data:[],layout:{}});await flush();assert.equal(graph._fullLayout.height,450);
 assert.equal(listeners.filter(value=>value[0]==='resize').length,1);
 console.log('passed');
})().catch(error=>{console.error(error);process.exit(1);});
""".replace("__CALLBACK__", "(" + interactions._COMPOSITE_RESIZE_JS + ")")
        completed = subprocess.run([node, "-e", script], capture_output=True, text=True, timeout=15)
        self.assertEqual(completed.returncode, 0, completed.stdout + completed.stderr)
        self.assertIn("passed", completed.stdout)


if __name__ == "__main__":
    unittest.main()
