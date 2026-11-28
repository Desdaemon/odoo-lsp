class Gauge(Model):
    _name = "gauge"

    def action_read(self):
        self.env["ghost"]
        #         ^diag `ghost` is not a valid model name
