class Gauge(Model):
    _name = "gauge"

    parent_id = fields.Many2one("gauge", related=None)

    def action_read(self):
        self.mapped("id")
        self.env.ref("gauge.nowhere")
        #             ^diag No XML record with ID `gauge.nowhere` found
        self.env.ref("gauge.elsewhere")  # noqa: missing-xml-id
        self.env["no.model"]  # noqa: unknown-model
        #         ^diag `no.model` is not a valid model name
