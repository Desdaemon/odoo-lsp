class Gauge(Model):
    _name = "gauge"

    def action_read(self):
        self.mapped("id")
        #    ^diag Use `.ids` instead of `.mapped('id')`
        self.mapped("id")  # noqa: mapped-ids
        self.env.ref("gauge.nowhere")
        #             ^diag No XML record with ID `gauge.nowhere` found
