from odoo import fields, models


class StampMixin(models.AbstractModel):
    _name = 'stamp.mixin'

    LIMITS = [1, 2]
    rate = fields.Integer()

    def stamp(self):
        self.stamped = True
        self.LIMITS
        self._note()
        self.env['ledger'].bogus
        #                  ^diag Model `ledger` has no property `bogus`

    def _note(self):
        for record in self:
            record.stamp_note = 'sealed'
            if 'stamp_owner' in record:
                record.stamp_owner = False


class SealedMixin(models.AbstractModel):
    _name = 'sealed.mixin'
    _inherit = ['stamp.mixin']

    def seal(self):
        self.stamp()


class Ledger(models.Model):
    _name = 'ledger'
    _inherit = ['stamp.mixin']

    stamped = fields.Boolean()
    stamp_note = fields.Char()

    def close(self):
        self.stamp()


class Draft(models.Model):
    _name = 'draft'
    _inherit = ['stamp.mixin']

    stamp_note = fields.Char()

    def close(self):
        self.stamp()
        #    ^diag `stamp.mixin.stamp` uses `stamped`, which model `draft` lacks
        self.env['ledger'].stamp()


class Envelope(models.Model):
    _name = 'envelope'
    _inherit = 'sealed.mixin'

    stamped = fields.Boolean()

    def close(self):
        self.seal()
        #    ^diag `stamp.mixin._note` uses `stamp_note`, which model `envelope` lacks
