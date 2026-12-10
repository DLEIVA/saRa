"""Minimal synchronous Chrome DevTools Protocol client."""

import base64
import json
import urllib.parse
import urllib.request

import websocket


class CDP:
    def __init__(self, port):
        origin = f"http://127.0.0.1:{port}"
        http = urllib.request.build_opener(urllib.request.ProxyHandler({}))
        with http.open(origin + "/json/version", timeout=4) as response:
            metadata = json.load(response)
        endpoint = urllib.parse.urlsplit(metadata["webSocketDebuggerUrl"])
        if endpoint.scheme != "ws" or endpoint.hostname != "127.0.0.1" or endpoint.port != port:
            raise RuntimeError("Unexpected CDP address")
        self.socket = websocket.create_connection(endpoint.geturl(),
                                                   suppress_origin=True, timeout=15)
        self.sequence = 0
        self.on_event = None

    def request(self, method, params=None, session=None):
        self.sequence += 1
        ident = self.sequence
        payload = {"id": ident, "method": method, "params": params or {}}
        if session:
            payload["sessionId"] = session
        self.socket.send(json.dumps(payload))
        while True:
            result = json.loads(self.socket.recv())
            if result.get("id") != ident:
                if self.on_event is not None and "method" in result:
                    self.on_event(result)
                continue
            if "error" in result:
                raise RuntimeError(result["error"])
            return result["result"]

    def targets(self):
        return self.request("Target.getTargets")["targetInfos"]

    def attach(self, target):
        return self.request("Target.attachToTarget", {"targetId": target["targetId"],
                            "flatten": True})["sessionId"]

    def js(self, session, expression, context=None):
        args = {"expression": expression, "returnByValue": True, "awaitPromise": True}
        if context:
            args["contextId"] = context
        result = self.request("Runtime.evaluate", args, session)
        if "exceptionDetails" in result:
            raise RuntimeError(result["exceptionDetails"].get("exception", {}).get("description"))
        return result["result"].get("value")

    def screenshot(self, session, path):
        result = self.request("Page.captureScreenshot", {"format": "png",
                              "captureBeyondViewport": False}, session)
        path.write_bytes(base64.b64decode(result["data"]))

    def frames(self, session):
        def walk(tree):
            return [tree["frame"]] + [frame for child in tree.get("childFrames", [])
                                     for frame in walk(child)]
        return walk(self.request("Page.getFrameTree", session=session)["frameTree"])

    def world(self, session, frame):
        return self.request("Page.createIsolatedWorld", {"frameId":frame["id"],
                            "worldName":"gui-validation"}, session)["executionContextId"]

    def click(self, session, expression, offset=(0, 0), count=1, context=None):
        center = self.js(session, f"""(() => {{
            const node = ({expression});
            if (!node) throw new Error("Element not found");
            node.scrollIntoView({{block:"nearest", inline:"nearest"}});
            const b = node.getBoundingClientRect();
            if (!b.width || !b.height) throw new Error("Element not visible");
            return [b.x+b.width/2,b.y+b.height/2];
        }})()""", context)
        x, y = (center[0]+offset[0], center[1]+offset[1])
        self.request("Input.dispatchMouseEvent", {"type":"mouseMoved", "x":x, "y":y}, session)
        for event in ("mousePressed", "mouseReleased"):
            self.request("Input.dispatchMouseEvent", {"type":event, "x":x, "y":y,
                         "button":"left", "clickCount":count}, session)
