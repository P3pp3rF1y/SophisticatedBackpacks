package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import net.minecraft.client.Minecraft;
import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedbackpacks.network.RequestBackpackInventoryContentsMessage;
import net.p3pp3rf1y.sophisticatedbackpacks.network.SBPPacketHandler;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ClientLinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageStackData;
import net.p3pp3rf1y.sophisticatedcore.network.PacketHandler;
import net.p3pp3rf1y.sophisticatedcore.network.RequestLinkedStorageContentsMessage;

import java.util.UUID;

public class BackpackItemClient {
	private BackpackItemClient() {
	}

	public static void sendContentsRequest(ItemStack backpack, UUID uuid) {
		if (Minecraft.getInstance().player != null) {
			if (LinkedStorageStackData.getEndpoint(backpack) != null) {
				PacketHandler.INSTANCE.sendToServer(new RequestLinkedStorageContentsMessage(uuid, ClientLinkedStorageContents.getRevision(uuid).orElse(-1L)));
			} else {
				SBPPacketHandler.INSTANCE.sendToServer(new RequestBackpackInventoryContentsMessage(uuid));
			}
		}
	}
}
