from odoo import fields, models


class StampMixin(models.AbstractModel):
    _name = 'stamp.mixin'

    LIMITS = [1, 2]
    rate = fields.Integer()

    def stamp(self):
        self.stamped = True
        #                  ^stamped_end
        self.LIMITS
        self._note()
        self.env['ledger'].bogus
        #                  ^diag Model `ledger` has no property `bogus`
        #                  ^bogus
        #                       ^bogus_end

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
    #                         ^ledger_note_end

    def close(self):
        self.stamp()
        notes = self.stamp_note
        #    ^hover None
        #     ^hover None
        notes += ''
        #     ^hover None
        if not notes:
        #^hover None
        # ^hover None
        #  ^hover bool
        #           ^hover None
            return

    def merge(self, partners):
        users = partners.sudo().user_ids
        #^hover (variable) users: Unknown
        return users
        #       ^hover (variable) users: Unknown


class Draft(models.Model):
    _name = 'draft'
    _inherit = ['stamp.mixin']

    stamp_note = fields.Char()

    def close(self):
        self.stamp()
        #    ^diag `stamp.mixin.stamp` uses `stamped`, which model `draft` lacks
       #^draft_stamp
        self.env['ledger'].stamp()
       #^draft_ledger_stamp


class Envelope(models.Model):
    _name = 'envelope'
    _inherit = 'sealed.mixin'
    #                        ^envelope_inherit_end

    stamped = fields.Boolean()

    def close(self):
        self.seal()
        #    ^diag `stamp.mixin._note` uses `stamp_note`, which model `envelope` lacks
