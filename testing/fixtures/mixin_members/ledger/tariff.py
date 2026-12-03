from odoo import fields, models
#                              ^imports_end


class Tariff(models.Model):
    _name = 'tariff'
    _inherit = ['stamp.mixin']

    CEILING: int = 1
    FLOOR: int
    stamped = fields.Boolean()
    stamp_note = fields.Char()
    rate = None

    class Inner:
        DEPTH = 1

    def close(self):
        self.stamp()
        self.env['tariff'].LIMITS
        #                        ^limits_end
        self.CEILING
       #^ceiling
        self.FLOOR
        #    ^diag Model `tariff` has no property `FLOOR`
        self.DEPTH
        #    ^diag Model `tariff` has no property `DEPTH`
        self.NOT_DECLARED
        #    ^diag Model `tariff` has no property `NOT_DECLARED`
        self.LIMITS
        #    ^def ledger/models.py:7:5
        self.rate
        #    ^type int
        self.
        #   ^complete CEILING LIMITS _note _where_calc browse close create ensure_one exists filtered flush_model grouped ids mapped rate read search stamp stamp_note stamped sudo unlink write
